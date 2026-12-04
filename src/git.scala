import zio.*
import zio.Console.*
import io.AnsiColor._

object git {

  import table.*
  import domain.*
  import mainargs.*
  import better.files.*
  import sys.process.*
  import java.text.Normalizer
  import scala.util.{Try, Success, Failure}

  @main("git options")
  case class GitOptions(
    @arg(doc = "show project status for each module")
    status: Flag,

    @arg
    full: Flag,

    @arg(doc = "fetch origin and fast forward master and develop where possible, without checking out branches")
    ff: Flag,

    @arg(doc = "alias to --exec fetch")
    fetch: Flag,

    @arg
    debug: Flag,

    @arg(doc = "run 'git CMD' for each module")
    exec: Option[String]
  )

  case class GitLogEntry(commit: String, author: String, date: String, message: String) {

    val re = """([\w\s]+) <(.+)>""".r

    def authorName = {
      author match
        case re(name, _) => name
        case _        => author
    }
  }
  case class GitRepo(name: String, file: File, branch: String, commit: String, tag: String, last: Option[GitLogEntry], status: String)

  case class GitCommand(options: GitOptions) extends Command {

    def run = runCommand(options.debug.value)

    override def execute(local: LocalConfig): Task[String] = {
      
      /** Runs fn on every repo and keeps every outcome: one failing repo must not hide what happened to the others */
      def forall[T](fn: File => Task[T]): Task[Seq[(File, Either[Throwable, T])]] = {

        def isGitRepo(dir: File): Boolean = (dir / ".git").exists

        for
          roots      <- local.roots
          candidates <- ZIO.attempt(roots.filter(isGitRepo))
          results    <- ZIO.foreachPar(candidates)(dir => fn(dir).either.map(dir -> _))
        yield results.sortBy(_._1.name)
      }

      def failuresOf[T](results: Seq[(File, Either[Throwable, T])]): Seq[(File, Throwable)] = {
        results.collect { case (dir, Left(error)) => dir -> error }
      }

      def fastForward: Task[String] = {

        /** The row for this repo and every error behind it */
        def ff(dir: File): Task[(String, Seq[Throwable])] = {

          def succeeds(cmd: String): UIO[Boolean] = run(dir, cmd).as(true).orElseSucceed(false)

          def rev(ref: String): Task[String] = run(dir, s"git rev-parse --verify --quiet $ref").map(_.trim())

          /**
           * The checked out branch is merged (--ff-only, so it never creates a merge commit). Any other branch only has
           * its ref moved, so the working tree, and any uncommitted change in it, is never touched.
           */
          def ffBranch(name: String, current: String): UIO[(String, Option[Throwable])] = {
            val result = for
              local    <- succeeds(s"git show-ref --verify --quiet refs/heads/$name")
              remote   <- succeeds(s"git show-ref --verify --quiet refs/remotes/origin/$name")
              status   <- if(!local || !remote) ZIO.succeed("x")
                          else
                            for
                              head     <- rev(name)
                              upstream <- rev(s"origin/$name")
                              behind   <- succeeds(s"git merge-base --is-ancestor $name origin/$name")
                              ahead    <- succeeds(s"git merge-base --is-ancestor origin/$name $name")
                              status   <- (head == upstream, behind, ahead) match
                                            case (true, _, _)                    => ZIO.succeed("_")
                                            case (_, true, _) if name == current => run(dir, s"git merge --ff-only origin/$name").as("ff")
                                            case (_, true, _)                    => run(dir, s"git update-ref refs/heads/$name $upstream $head").as("ff")
                                            case (_, _, true)                    => ZIO.succeed("ahead")
                                            case _                               => ZIO.succeed("diverged")
                            yield status
            yield status

            result.fold(error => (s"$name:error", Some(error)), status => (s"$name:$status", None))
          }

          for
            fetch    <- run(dir, "git fetch origin").either
            current  <- run(dir, "git rev-parse --abbrev-ref HEAD").map(_.trim())
            branches <- ZIO.foreach(Seq("master", "develop"))(ffBranch(_, current))
            fetched   = if(fetch.isLeft) Seq("fetch:error") else Seq.empty
          yield ((fetched ++ branches.map(_._1)).mkString(", "), fetch.left.toSeq ++ branches.flatMap(_._2))
        }

        def render(row: Int, col: Column, value: String): Cell = {
          val failed = value == "FAILED" || value.contains(":error")
          if     (row == 0)                                Cell(value).colored(BOLD)
          else if(col.name == "FAST FORWARDED" && failed) Cell(value).colored(RED)
          else                                             Cell(value)
        }

        for
          results  <- forall(ff)
          rows      = results.map {
                        case (dir, Right((value, _))) => Row(Seq(dir.canonicalPath, value))
                        case (dir, Left(_))           => Row(Seq(dir.canonicalPath, "FAILED"))
                      }
          failures  = results.flatMap {
                        case (dir, Right((_, errors))) => errors.map(dir -> _)
                        case (dir, Left(error))        => Seq(dir -> error)
                      }
          table     = Table(Seq(Column("DIRECTORY"), Column("FAST FORWARDED")), rows, render).render() +
                      s"\n\n${BLUE}ff: fast forwarded, _: up to date, x: no local or remote branch${RESET}"
          output   <- Failures.finish(table, failures, results.size)
        yield output
      }

      def status: Task[String] = {

        def toString(repositories: Seq[GitRepo]): String = {

          def toRow(repo: GitRepo) = {
            if(options.full.value) 
                Row(
                  Seq(
                    repo.commit, 
                    repo.status, 
                    repo.branch, 
                    repo.tag,
                    repo.name, 
                    repo.last.map(_.date)      .getOrElse(""), 
                    repo.last.map(_.authorName).getOrElse(""), 
                    repo.last.map(_.message)   .getOrElse("")
                  )
                )
            else 
              Row(
                Seq(
                  repo.commit, 
                  repo.status, 
                  repo.branch,
                  repo.tag, 
                  repo.name
                )
              )
          }
          def byName(r1: GitRepo, r2: GitRepo): Boolean = (r1.name compareTo r2.name) < 0
          def byBranch(r1: GitRepo, r2: GitRepo): Boolean = {
            
            def indexOf(name: String): Int = {
              name match
                case "master"  => 1
                case "develop" => 2
                case name if name.startsWith("feature") => 3
                case name if name.startsWith("hotfix")  => 4
                case name if name.startsWith("release") => 5
                case _ => 0
            }
            
            indexOf(r1.branch) < indexOf(r2.branch)
          }          

          val rows = repositories.sortWith((r1, r2) => {
            if(r1.branch == r2.branch) byName(r1, r2) else byBranch(r1, r2)
          }).map(toRow)
                    
          def render(row: Int, col: Column, value: String): Cell = {
            
            def branchColor(name: String): String = {
              name match {
                case "master"                            => CYAN
                case "develop"                           => BLUE
                case name if name.startsWith("feature/") => GREEN
                case name if name.startsWith("hotfix/")  => YELLOW
                case name if name.startsWith("release/") => YELLOW
                case name                                => MAGENTA
              }
            }

            def statusColor(name: String): String = if(name != "clean") RED else WHITE

            if(row == 0) {
              Cell(value).colored(BOLD)
            } else {
              col.name match {
                case "BRANCH" => Cell(value).colored(branchColor(value))
                case "STATUS" => Cell(value).colored(statusColor(value))
                case _        => Cell(value)
              }
            }
          }

          val base  = Seq(Column("COMMIT"), Column("STATUS"), Column("BRANCH"), Column("TAG"), Column("NAME"))
          val extra = Seq(Column("DATE"), Column("AUTHOR"), Column("MESSAGE"))
          Table(
            cols       = if(options.full.value) base ++ extra else base,
            rows       = rows.toSeq,
            renderCell = render
          ).render()
        }

        def gitInfo(dir: File): Task[GitRepo] = {
          def parseLog(str: String): Task[Option[GitLogEntry]] = ZIO.attempt {
            
            def clean(value: String) = {
              Normalizer
                .normalize(value.drop(1).trim(), Normalizer.Form.NFD)
                .replaceAll("\\p{InCombiningDiacriticalMarks}+", ""); 
            }

            if(options.full.value) {
              Some {
                str.split("\n").foldLeft(GitLogEntry("", "", "", "")) {
                  case (entry, line) => 
                    line.splitAt(line.indexOf(":")) match
                      case ("author" , value)  => entry.copy(author  = clean(value))
                      case ("date"   , value)  => entry.copy(date    = clean(value))
                      case ("message", value)  => entry.copy(message = clean(value))
                      case _ if(line.nonEmpty) => entry.copy(message = entry.message + "\n" + line.trim())
                      case _                   => entry
                }
              }
            } else None
          }

          for {
            branch  <- run(dir, "git rev-parse --abbrev-ref HEAD").map(_.trim())
            commit  <- run(dir, "git rev-parse --short HEAD").map(_.trim())
            changes <- run(dir, "git status --porcelain").map(_.trim())
            tag     <- run(dir, "git describe --tags --abbrev=0").map(_.trim()).orElse(ZIO.succeed(""))
            log     <- run(dir, "git log --format=format:author:%an%ndate:%ar%nmessage:%B%n -1").map(_.trim())
            last    <- parseLog(log)
          } yield GitRepo(dir.name, dir, branch, commit, tag, last, if(changes.isEmpty()) "clean" else "dirty")
        }

        for
          results <- forall(gitInfo)
          repos    = results.map {
                       case (_  , Right(repo)) => repo
                       case (dir, Left(_))     => GitRepo(dir.name, dir, "", "", "", None, "error")
                     }
          output  <- Failures.finish(toString(repos), failuresOf(results), results.size)
        yield output
      }

      def exec(cmd: String): Task[String] = {

        def render(row: Int, col: Column, value: String): Cell = {
          if     (row == 0)                                  Cell(value).colored(BOLD)
          else if(col.name == "RESULT" && value == "FAILED") Cell(value).colored(RED)
          else                                               Cell(value)
        }

        for
          results <- forall(dir => run(dir, s"git $cmd").map(_.trim()))
          rows     = results.map {
                       case (dir, Right(output)) => Row(Seq(dir.canonicalPath, if(output.isEmpty) "done" else output))
                       case (dir, Left(_))       => Row(Seq(dir.canonicalPath, "FAILED"))
                     }
          table    = s"Results for 'git $cmd'\n" + Table(Seq(Column("DIRECTORY"), Column("RESULT")), rows, render).render()
          output  <- Failures.finish(table, failuresOf(results), results.size)
        yield output
      }

      if      ( options.status.value ) status
      else if ( options.ff.value     ) fastForward
      else if ( options.fetch.value  ) exec("fetch")
      else    options.exec match {        
        case Some(cmd) => exec(cmd)
        case _         => ZIO.fail(new Exception("Please specify an action"))
      }
    }
  }

  /** The summary printed after a multi-repo table: which repos failed, the command, its exit code and git's own output */
  object Failures {

    private def detail(error: Throwable): Seq[String] = error match
      case CommandFailed(_, command, code, output) =>
        Seq(s"${BOLD}$$ $command${RESET}${code.fold("")(c => s" ${RED}(exit code $c)${RESET}")}") ++
          output.linesIterator.map(_.stripTrailing()).filter(_.nonEmpty).map(line => s"  $line")
      case other =>
        Option(other.getMessage).getOrElse(other.toString).linesIterator.toSeq

    def summary(failures: Seq[(File, Throwable)], total: Int): String = {
      val byRepo = failures.groupBy(_._1).toSeq.sortBy(_._1.name)
      val header = s"${RED}${BOLD}${byRepo.size} of $total repositories failed${RESET}"
      val blocks = byRepo.map { case (dir, errors) =>
        val title = s"${RED}✗${RESET} ${BOLD}${dir.name}${RESET} ${BLUE}${dir.pathAsString}${RESET}"
        (title +: errors.flatMap { case (_, error) => detail(error).map(line => s"    $line") }).mkString("\n")
      }
      (header +: blocks).mkString("\n\n")
    }

    /** The table alone when everything worked, otherwise a failure carrying the table and the summary (exit code 1) */
    def finish(table: String, failures: Seq[(File, Throwable)], total: Int): Task[String] = {
      if(failures.isEmpty) ZIO.succeed(table)
      else                 ZIO.fail(PartialFailure(s"$table\n\n${summary(failures, total)}"))
    }
  }

  /** Splits a command line the way a shell does for quotes and backslashes, without any expansion */
  object Args {

    def split(cmd: String): Either[String, Seq[String]] = {
      val tokens  = Seq.newBuilder[String]
      val current = new StringBuilder
      var inToken = false
      var quote   = Option.empty[Char]
      var i       = 0

      while(i < cmd.length) {
        val c = cmd(i)
        quote match
          case Some(q) if c == q                                                             => quote = None
          case Some('"') if c == '\\' && i + 1 < cmd.length && "\"\\$`".contains(cmd(i + 1)) => i += 1; current += cmd(i)
          case Some(_)                                                                       => current += c
          case None if c == '\'' || c == '"'                                                 => quote = Some(c); inToken = true
          case None if c == '\\' && i + 1 < cmd.length                                       => i += 1; current += cmd(i); inToken = true
          case None if c.isWhitespace                                                        =>
            if(inToken) { tokens += current.result(); current.clear(); inToken = false }
          case None                                                                          => current += c; inToken = true
        i += 1
      }

      if(quote.isDefined) Left(s"Unterminated ${quote.get} in: $cmd")
      else                Right((if(inToken) tokens += current.result() else tokens).result())
    }
  }

  def runCommand(debug: Boolean = false)(dir: File, cmd: String): Task[String] = {
    ZIO.fromEither(Args.split(cmd)).mapError(new Exception(_)).flatMap(runArgs(debug)(dir, _))
  }

  def runArgs(debug: Boolean)(dir: File, args: Seq[String]): Task[String] = {

    val cmd = args.mkString(" ")
    if(debug) println(s"[$dir] Executing $cmd")
    val sb = new StringBuffer
    val logger = new ProcessLogger {
      def append(value: String, color: String) = {
        if(debug) println(s"[$dir] > ${color}$value${RESET}")
        if(value.nonEmpty) sb.append(value).append("\n")
      }
      override def out(s: => String): Unit = append(s, GREEN)
      override def err(s: => String): Unit = append(s, RED)
      override def buffer[T](f: => T) = f
    }

    Try(Process(args, dir.toJava) !< logger) match
      case Success(0)     => ZIO.succeed(sb.toString())
      case Success(code)  => ZIO.fail(CommandFailed(dir.pathAsString, cmd, Some(code), sb.toString()))
      case Failure(error) => ZIO.fail(CommandFailed(dir.pathAsString, cmd, None, Option(error.getMessage).getOrElse(error.toString)))
  }
}
