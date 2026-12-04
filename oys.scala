//> using scala "3.3.3"
//> using dep "com.github.pathikrit::better-files:3.9.2"
//> using dep "dev.zio::zio:2.1.27"
//> using dep "com.lihaoyi::mainargs:0.5.0"
//> using dep "dev.zio::zio-config:4.0.8"
//> using dep "dev.zio::zio-config-typesafe:4.0.8"
//> using dep "dev.zio::zio-config-magnolia:4.0.8"
//> using dep "org.eclipse.jgit:org.eclipse.jgit:6.5.0.202303070854-r"
//> using options "-Wconf:msg=match may not be exhaustive:e"

import zio.*
import zio.Console.*
import io.AnsiColor._

object domain {

  import better.files.*
  import File.*

  case class GlobalConfig(quiet: Boolean)

  case class BuildConfig (
    image    : Option[String] = None,
    registry : Option[String] = None
  )

  case class Modules(inclusions: Seq[String] = Seq.empty, exclusions: Seq[String] = Seq.empty)

  case class ShellConfig (
    java   : Option[String]              = None,
    gcloud : Option[String]              = None,
    env    : Option[Map[String, String]] = None
  )

  case class LocalConfig (
    name    : String              = "",
    root    : String              = "",
    modules : Modules             = Modules(),
    build   : Option[BuildConfig] = None,
    shell   : Option[ShellConfig] = None
  ) {
    def roots: Task[Seq[File]] = {
      ZIO.attempt {
        val exclusions = modules.exclusions.map(resolve)
        val inclusions = modules.inclusions.map(resolve) 
        File(root)
          .list
          .filter(_.isDirectory)
          .filterNot(_.name.startsWith("."))
          .filterNot(exclusions.contains)
          .toSeq ++ inclusions
      }
    }

    def resolve(path: String): File = {
      if      (path.startsWith("/")) File(path)
      else if (path.startsWith("~")) home / path.substring(2)
      else                           File(root) / path
    }
  }

  sealed trait Command {
    def execute(global: GlobalConfig, local: LocalConfig): Task[String]
  }
}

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

    @arg(doc = "fast forward each repo by merging the master and develop branches if they can be fast forwarded")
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

    override def execute(global: GlobalConfig, local: LocalConfig): Task[String] = {
      
      def forall[T](fn: File => Task[T]) = {

        def isGitRepo(dir: File): Boolean = (dir / ".git").exists

        for {
          roots      <- local.roots
          candidates <- ZIO.attempt(roots.filter(isGitRepo))
          repos      <- ZIO.foreachPar(candidates)(fn)
        } yield repos
      }

      def fastForward: Task[String] = {
        
        def ff(dir: File): Task[(File, String)] = {
          
          def ffBranch(name: String): Task[String] = {

            def read(result: String): String = {
              if(result.startsWith("Already up to date")) "_"
              else                                        "ff"
            }

            for {
              hasBranch <- run(dir, s"git checkout $name").map(_ => true).orElseSucceed(false)
              done      <- ZIO.when(hasBranch) { run(dir, s"git merge origin/$name --ff-only").map(read) }
            } yield s"$name:${done.getOrElse("x")}"
          }
          
          for {
            branch  <- run(dir, "git rev-parse --abbrev-ref HEAD").map(_.trim())
            master  <- ffBranch("master") .orElse(ZIO.succeed("master:error"))
            develop <- ffBranch("develop").orElse(ZIO.succeed("develop:error"))
            _       <- run(dir, s"git checkout $branch")
          } yield (dir, s"$master, $develop")
        }
        
        def toString(results: Seq[(File, String)]): String = {
          def toRow(item: (File, String)): Row = {
            Row(Seq(item._1.canonicalPath, item._2))
          }
          
          Table(
            cols       = Seq(Column("DIRECTORY"), Column("FAST FORWARDED")),
            rows       = results.map(toRow),
            renderCell = DefaultRender
          ).render()
        }

        for {
          results <- forall(ff)
        } yield toString(results)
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

        for {
          repos <- forall(gitInfo)
        } yield toString(repos)
      }

      def exec(cmd: String): Task[String] = {
        
        def execFrom(dir: File): Task[(File, String)] = {
          for {
            result <- run(dir, s"git $cmd").map(_.trim())
          } yield (dir, result)
        }

        def toString(results: Seq[(File, String)]): String = {

          def toRow(item: (File, String)): Row = Row(Seq(item._1.canonicalPath, if(item._2.isEmpty) "done" else item._2))
          
          s"Results for 'git $cmd'\n" + Table(
            cols       = Seq(Column("DIRECTORY"), Column("RESULT")),
            rows       = results.map(toRow),
            renderCell = DefaultRender
          ).render()
        }
        
        for {
          results <- forall(execFrom)
        } yield toString(results)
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

  def runCommand(debug: Boolean = false)(dir: File, cmd: String): Task[String] = {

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

    Try(Process(cmd, dir.toJava) !< logger) match
      case Success(0)     => ZIO.succeed(sb.toString())
      case Success(code)  => ZIO.fail(new Exception(s"Error running command '$cmd' at '$dir' ($code): ${sb.toString()}"))
      case Failure(error) => ZIO.fail(new Exception(s"Error running command '$cmd' at '$dir'", error))
  }
}

object project {

  import better.files.*
  import File.*
  import domain.*
  import mainargs.*
  import shell.{Resolve, State, Trust}

  @main(name = "project options")
  case class ProjectOptions(
    @arg(doc = "describe the project: modules, docker, java, gcloud, env and shell hook status")
    describe: Flag
  )

  case class ProjectCommand(options: ProjectOptions) extends Command {

    private def ok   (str: String) = s"${GREEN}$str${RESET}"
    private def bad  (str: String) = s"${RED}$str${RESET}"
    private def faint(str: String) = s"${BLUE}$str${RESET}"
    private def title(str: String) = s"${BOLD}$str${RESET}"

    /** Aligned 'key : value' lines, the value already formatted */
    private def section(name: String, rows: Seq[(String, String)]): String = {
      val width = rows.map(_._1.length).maxOption.getOrElse(0)
      (title(name) +: rows.map { case (key, value) => s"  ${key.padTo(width, ' ')} : $value" }).mkString("\n")
    }

    private def modules(local: LocalConfig): String = {
      def files(paths: Seq[String]): String = {
        if(paths.isEmpty) faint("none")
        else paths.map(local.resolve).map { f =>
          s"\n    - ${f.canonicalPath} ${if(f.exists) ok("FOUND") else bad("MISSING")}"
        }.mkString
      }
      section("Modules", Seq(
        "inclusions" -> files(local.modules.inclusions),
        "exclusions" -> files(local.modules.exclusions)
      ))
    }

    private def docker(local: LocalConfig): String = {
      val build = local.build
      section("Docker", Seq(
        "image"    -> build.flatMap(_.image)   .getOrElse(faint("not set, uses the module directory name")),
        "registry" -> build.flatMap(_.registry).getOrElse(bad("not set, 'oys docker tag/push' need --registry"))
      ))
    }

    private def shellSettings(local: LocalConfig, oys: File, env: Map[String, String]): String = {
      val config = local.shell.getOrElse(ShellConfig())

      val java = config.java match
        case None          => faint("not set, sdkman/jenv decide")
        case Some(version) => Resolve.javaHome(version, env).fold(bad, home => s"$version ${faint(s"-> $home")}")

      val gcloud = config.gcloud match
        case None       => faint("not set, uses the global active configuration")
        case Some(name) => Resolve.gcloudConfig(name, env).fold(bad, _ => {
          val details = Resolve.gcloudDetails(name, env).map { case (key, value) => s"$key=$value" }
          s"$name ${faint(details.mkString("(", ", ", ")"))}"
        })

      val vars = config.env.getOrElse(Map.empty).toSeq.sortBy(_._1)
      val envs =
        if(vars.isEmpty) faint("none")
        else vars.map { case (key, value) => s"\n    $key = $value" }.mkString

      val hash    = Trust.hashOf(oys)
      val allowed = Trust.entries.get(oys.pathAsString).contains(hash)
      val trust   =
        if(local.shell.isEmpty) faint("nothing to trust")
        else if(allowed)        ok("allowed")
        else                    bad("not allowed, run 'oys shell --allow'")

      val state = env.get(State.Var).flatMap(State.decode)
      val hook  = state match
        case None if !env.contains(State.Var)                     => faint("not active in this shell, see 'oys shell --init'")
        case Some(s) if s.target.file != oys.pathAsString         => faint("not applied in this shell")
        case Some(s) if s.target.hash != hash || s.target.allowed != allowed
                                                                  => faint("outdated in this shell, re-applied on the next prompt")
        case Some(_) if local.shell.isEmpty                       => faint("nothing to apply")
        case Some(_) if allowed                                   => ok("applied in this shell")
        case _                                                    => faint("not applied in this shell")

      section("Shell", Seq(
        "java"   -> java,
        "gcloud" -> gcloud,
        "env"    -> envs,
        "trust"  -> trust,
        "hook"   -> hook
      ))
    }

    override def execute(global: GlobalConfig, local: LocalConfig): Task[String] = {
      def describe = {
        for
          env <- ZIO.attempt(sys.env)
          oys  = File(local.root) / ".oys"
          out <- ZIO.attempt {
                   val header = s"${title(if(local.name.nonEmpty) local.name else File(local.root).name)} ${faint(s"(${oys.pathAsString})")}"
                   Seq(header, modules(local), docker(local), shellSettings(local, oys, env)).mkString("\n\n")
                 }
        yield out
      }

      if(options.describe.value) describe
      else ZIO.fail(new Exception("Please specify an action"))
    }
  }
}

object docker {

  import domain.*
  import mainargs.*
  import better.files.*
  import File.*
  import sys.process.*
  import scala.util.{Try, Success, Failure}

  enum DockerAction {
    case Build, Tag, Push
  }

  object DockerAction {
    def parse(name: String): Option[DockerAction] = values.find(_.toString.equalsIgnoreCase(name))
  }

  @main("docker options")
  case class DockerOptions (
    @arg(doc = "build docker image from build/Dockerfile (same as 'oys docker build')")
    build     : Flag,

    @arg(doc = "print debug information")
    debug     : Flag,

    @arg(doc = "print the docker commands instead of running them")
    `dry-run` : Flag,

    @arg(doc = "registry to tag/push to, overriding build.registry from .oys")
    registry  : Option[String],

    @arg(doc = "tag to use with this module's image (e.g. v0.0.1) instead of the one derived from branch and build.sbt")
    tag       : Option[String],

    @arg(doc = "image to tag/push (e.g. presto-api:v1.2.0), also accepted right after the action. Defaults to the image 'oys docker build' produces")
    ref       : Option[String]
  )

  /** Pure naming rules, kept apart from the effects so they can be tested */
  object Naming {

    def tagFor(branch: String, version: => Option[String], hash: => String): Either[String, String] = {
      branch match
        case b if b.startsWith("release/") => Right(b.stripPrefix("release/"))
        case b if b.startsWith("hotfix/")  => Right(b.stripPrefix("hotfix/"))
        case b                             => version.toRight("Could not parse version from build.sbt").map(v => s"$v-$b-$hash")
    }

    def versionFrom(buildSbt: String): Option[String] = {
      """version\s*:=\s*"([^"]+)"""".r.findFirstMatchIn(buildSbt).map(_.group(1))
    }

    /** The build.sbt closest to dir, without leaving the project root (sbt multi-module builds keep it at the root) */
    def buildSbt(dir: File, root: File): Option[File] = {
      val sbt = dir / "build.sbt"
      if      (sbt.isRegularFile)                   Some(sbt)
      else if (dir == root || !dir.isChildOf(root)) None
      else                                          dir.parentOption.flatMap(buildSbt(_, root))
    }

    /** 'presto-api:v1' + 'us.gcr.io/oystr-cloud-test' -> 'us.gcr.io/oystr-cloud-test/presto-api:v1' */
    def remote(ref: String, registry: String): String = s"${registry.stripSuffix("/")}/$ref"
  }

  case class DockerCommand(action: DockerAction, options: DockerOptions) extends Command {

    private val dir   = File(".")
    private val debug = options.debug.value
    private val dry   = options.`dry-run`.value

    private def run(cmd: String): Task[String] = git.runCommand(debug)(dir, cmd).map(_.trim())

    /** Runs docker with the terminal attached, so long pushes show their progress */
    private def docker(args: String*): Task[Unit] = {
      val cmd = ("docker" +: args).mkString(" ")
      if(dry) printLine(cmd)
      else
        for
          _    <- ZIO.when(debug)(printLine(s"Running: $cmd"))
          code <- ZIO.attemptBlocking(Process("docker" +: args, dir.toJava).!)
          _    <- ZIO.when(code != 0)(ZIO.fail(new Exception(s"'$cmd' failed with exit code $code")))
        yield ()
    }

    private def imageName(local: LocalConfig): String = local.build.flatMap(_.image).getOrElse(dir.name)

    private def resolveTag(local: LocalConfig): Task[String] = {
      for
        branch  <- run("git rev-parse --abbrev-ref HEAD")
        hash    <- run("git rev-parse --short HEAD")
        version  = Naming.buildSbt(dir, File(local.root)).flatMap(sbt => Naming.versionFrom(sbt.contentAsString))
        tag     <- ZIO.fromEither(Naming.tagFor(branch, version, hash)).mapError(new Exception(_))
      yield tag
    }

    /** The image given on the command line, or this module's image with --tag or the tag 'oys docker build' would use */
    private def localRef(local: LocalConfig): Task[String] = {
      (options.ref, options.tag) match
        case (Some(_)  , Some(_))   => ZIO.fail(new Exception("Use either an image (e.g. presto-api:v1) or --tag, not both"))
        case (Some(ref), None)      => ZIO.succeed(ref)
        case (None     , Some(tag)) => ZIO.succeed(s"${imageName(local)}:$tag")
        case (None     , None)      => resolveTag(local).map(tag => s"${imageName(local)}:$tag")
    }

    private def registry(local: LocalConfig): Task[String] = {
      ZIO.fromOption(options.registry.orElse(local.build.flatMap(_.registry))).orElseFail {
        new Exception(s"No registry configured. Add 'build { registry = \"...\" }' to ${local.root}/.oys or use --registry")
      }
    }

    private def build(local: LocalConfig): Task[String] = {
      val dockerfile = dir / "build" / "Dockerfile"
      if(!dockerfile.exists) ZIO.succeed(s"No build/Dockerfile found in ${dir.canonicalPath}. Skipping.")
      else
        for
          ref <- localRef(local)
          _   <- printLine(s"Building ${BOLD}$ref${RESET} from ${dir.canonicalPath}/build/Dockerfile")
          _   <- docker("build", "-t", ref, (dir / "build").pathAsString)
        yield if(dry) "" else s"Successfully built ${BOLD}$ref${RESET}"
    }

    private def tag(local: LocalConfig): Task[(String, String)] = {
      for
        ref    <- localRef(local)
        target <- registry(local).map(Naming.remote(ref, _))
        _      <- docker("tag", ref, target)
      yield (ref, target)
    }

    /** Tags before pushing, so 'oys docker push' alone is enough after a build */
    private def push(local: LocalConfig): Task[String] = {
      for
        tagged      <- tag(local)
        (_, target)  = tagged
        _           <- printLine(s"Pushing ${BOLD}$target${RESET}")
        _           <- docker("push", target)
      yield if(dry) "" else s"Pushed ${BOLD}$target${RESET}"
    }

    override def execute(global: GlobalConfig, local: LocalConfig): Task[String] = {
      action match
        case DockerAction.Build => build(local)
        case DockerAction.Tag   => tag(local).map { case (ref, target) => if(dry) "" else s"Tagged ${BOLD}$ref${RESET} as ${BOLD}$target${RESET}" }
        case DockerAction.Push  => push(local)
    }
  }
}

object shell {

  import domain.*
  import cfg.*
  import mainargs.*
  import better.files.*
  import File.*
  import java.util.Base64
  import java.security.MessageDigest
  import java.nio.charset.StandardCharsets.UTF_8
  import scala.util.Try

  @main("shell options")
  case class ShellOptions (
    @arg(doc = "print the prompt hook for 'zsh' or 'bash'. Add 'eval \"$(oys shell --init zsh)\"' to ~/.zshrc")
    init     : Option[String],

    @arg(doc = "print the export/unset statements for the current directory (called by the hook)")
    `export` : Option[String],

    @arg(doc = "trust the nearest .oys so its shell settings are applied")
    allow    : Flag,

    @arg(doc = "stop trusting the nearest .oys")
    deny     : Flag,

    @arg(doc = "show the nearest .oys and the settings currently applied")
    status   : Flag
  )

  enum Op {
    case Export(key: String, value: String)
    case Unset (key: String)
  }

  /** The .oys found for the current directory. The hash makes edits (and allow/deny) trigger a re-apply */
  case class Target (
    file    : String,
    hash    : String,
    allowed : Boolean
  )

  /** A variable set by oys and the value it had before, so it can be restored */
  case class Applied (
    value    : String,
    original : Option[String]
  )

  /** What we want the shell to look like for a given .oys */
  case class Desired (
    path : Option[String]      = None,
    vars : Map[String, String] = Map.empty
  )

  /** What oys changed in the shell. Kept in OYS_STATE, the only memory a hook has between prompts */
  case class State (
    target : Target,
    path   : Option[String],
    vars   : Map[String, Applied]
  )

  object State {

    val Var = "OYS_STATE"

    // url-safe base64 never contains ':', '!' or anything the shell cares about
    private val encoder = Base64.getUrlEncoder.withoutPadding
    private val decoder = Base64.getUrlDecoder
    private val NoValue = "!"

    private def enc(str: String): String = encoder.encodeToString(str.getBytes(UTF_8))
    private def dec(str: String): String = new String(decoder.decode(str), UTF_8)

    def encode(state: State): String = {
      val target = Seq("t", enc(state.target.file), state.target.hash, state.target.allowed.toString).mkString(":")
      val path   = state.path.map(entry => s"p:${enc(entry)}")
      val vars   = state.vars.toSeq.sortBy(_._1).map {
        case (key, Applied(value, original)) => Seq("v", enc(key), enc(value), original.map(enc).getOrElse(NoValue)).mkString(":")
      }
      enc((Seq(target) ++ path ++ vars).mkString("\n"))
    }

    def decode(str: String): Option[State] = Try {
      val lines  = dec(str).split("\n").toSeq.map(_.split(":", -1).toSeq)
      val target = lines.collectFirst { case Seq("t", file, hash, allowed) => Target(dec(file), hash, allowed.toBoolean) }.get
      val path   = lines.collectFirst { case Seq("p", entry)               => dec(entry) }
      val vars   = lines.collect      { case Seq("v", key, value, original) =>
        dec(key) -> Applied(dec(value), if(original == NoValue) None else Some(dec(original)))
      }
      State(target, path, vars.toMap)
    }.toOption
  }

  /** Pure part of the hook: given the environment, what was applied and what is wanted, which statements to emit */
  object Plan {

    def removeEntry(path: String, entry: String): String = {
      val entries = path.split(":", -1).toSeq
      entries.indexOf(entry) match
        case -1  => path
        case idx => entries.patch(idx, Nil, 1).mkString(":")
    }

    /** Undo what oys applied. Variables the user changed since (e.g. 'sdk use java ...') are left alone */
    def revert(env: Map[String, String], state: State): (Map[String, String], Seq[Op]) = {
      val (reverted, ops) = state.vars.toSeq.sortBy(_._1).foldLeft((env, Seq.empty[Op])) {
        case ((env, ops), (key, Applied(value, original))) if env.get(key).contains(value) =>
          original match
            case Some(previous) => (env + (key -> previous), ops :+ Op.Export(key, previous))
            case None           => (env - key              , ops :+ Op.Unset(key))
        case (acc, _) => acc
      }

      val path = for
        entry   <- state.path
        current <- reverted.get("PATH")
        updated  = removeEntry(current, entry)
        if updated != current
      yield updated

      path match
        case Some(updated) => (reverted + ("PATH" -> updated), ops :+ Op.Export("PATH", updated))
        case None          => (reverted, ops)
    }

    def apply(env: Map[String, String], target: Target, desired: Desired): (Seq[Op], State) = {
      val vars    = desired.vars.toSeq.sortBy(_._1)
      val exports = vars.collect { case (key, value) if !env.get(key).contains(value) => Op.Export(key, value) }
      val path    = desired.path.map(entry => Op.Export("PATH", env.get("PATH").fold(entry)(current => s"$entry:$current")))
      val applied = vars.map { case (key, value) => key -> Applied(value, env.get(key)) }.toMap
      (exports ++ path, State(target, desired.path, applied))
    }

    def transition(env: Map[String, String], current: Option[State], next: Option[(Target, Desired)]): Seq[Op] = {
      val (base, reverted) = current.map(revert(env, _)).getOrElse((env, Seq.empty))
      next match
        case None =>
          reverted ++ current.map(_ => Op.Unset(State.Var))
        case Some((target, desired)) =>
          val (applied, state) = apply(base, target, desired)
          reverted ++ applied :+ Op.Export(State.Var, State.encode(state))
    }

    def quote(value: String): String = "'" + value.replace("'", "'\\''") + "'"

    def render(ops: Seq[Op]): String = ops.map {
      case Op.Export(key, value) => s"export $key=${quote(value)}"
      case Op.Unset (key)        => s"unset $key"
    }.mkString("\n")
  }

  object Hooks {

    val zsh = """
      |_oys_hook() {
      |  trap -- '' SIGINT
      |  eval "$(command oys shell --export zsh)"
      |  trap - SIGINT
      |}
      |typeset -ag precmd_functions
      |if (( ! ${precmd_functions[(I)_oys_hook]} )); then
      |  precmd_functions=(_oys_hook $precmd_functions)
      |fi
      |typeset -ag chpwd_functions
      |if (( ! ${chpwd_functions[(I)_oys_hook]} )); then
      |  chpwd_functions=(_oys_hook $chpwd_functions)
      |fi
      |""".stripMargin

    val bash = """
      |_oys_hook() {
      |  local previous_exit_status=$?
      |  trap -- '' SIGINT
      |  eval "$(command oys shell --export bash)"
      |  trap - SIGINT
      |  return $previous_exit_status
      |}
      |if [[ ";${PROMPT_COMMAND[*]:-};" != *";_oys_hook;"* ]]; then
      |  PROMPT_COMMAND="_oys_hook${PROMPT_COMMAND:+;$PROMPT_COMMAND}"
      |fi
      |""".stripMargin

    def forShell(name: String): Task[String] = name match
      case "zsh"  => ZIO.succeed(zsh)
      case "bash" => ZIO.succeed(bash)
      case other  => ZIO.fail(new Exception(s"Unsupported shell '$other'. Use 'zsh' or 'bash'"))
  }

  /** .oys files that may change the shell. Like 'direnv allow': a cloned repo must not be able to change PATH by itself */
  object Trust {

    def file: File = home / ".oys_allowed"

    def hashOf(oys: File): String = {
      MessageDigest.getInstance("SHA-256").digest(oys.byteArray).map("%02x".format(_)).mkString
    }

    def entries: Map[String, String] = {
      if(!file.exists) Map.empty
      else file.lines.toSeq.flatMap { line =>
        line.split(" ", 2) match
          case Array(hash, path) => Some(path -> hash)
          case _                 => None
      }.toMap
    }

    def save(entries: Map[String, String]): Unit = {
      file.overwrite(entries.toSeq.sortBy(_._1).map { case (path, hash) => s"$hash $path\n" }.mkString)
    }

    def allow(oys: File): Unit = save(entries + (oys.pathAsString -> hashOf(oys)))
    def deny (oys: File): Unit = save(entries - oys.pathAsString)
  }

  object Resolve {

    private val ValidKey = "[A-Za-z_][A-Za-z0-9_]*".r
    private val Reserved = Set("PATH", State.Var)

    /** JAVA_HOME from an absolute path, an sdkman candidate, a jenv version or, on macOS, java_home -v */
    def javaHome(version: String, env: Map[String, String]): Either[String, String] = {

      def isJdk(dir: File): Boolean = (dir / "bin" / "java").isRegularFile

      val sdkman = env.get("SDKMAN_DIR").map(File(_)).getOrElse(home / ".sdkman") / "candidates" / "java" / version
      val jenv   = env.get("JENV_ROOT") .map(File(_)).getOrElse(home / ".jenv")   / "versions"   / version

      def explicit = {
        if     (version.startsWith("/"))  Some(File(version))
        else if(version.startsWith("~/")) Some(home / version.drop(2))
        else                              None
      }

      def macos = Try {
        val process = new ProcessBuilder("/usr/libexec/java_home", "-v", version).redirectErrorStream(false).start()
        val output  = new String(process.getInputStream.readAllBytes(), UTF_8).trim
        if(process.waitFor() == 0 && output.nonEmpty) Some(File(output)) else None
      }.toOption.flatten

      explicit.orElse(Seq(sdkman, jenv).find(isJdk)).orElse(macos) match
        case Some(dir) if isJdk(dir) => Right(dir.pathAsString)
        case _                       => Left(s"java '$version' not found (looked in $sdkman, $jenv and java_home)")
    }

    private def gcloudFile(name: String, env: Map[String, String]): File = {
      env.get("CLOUDSDK_CONFIG").map(File(_)).getOrElse(home / ".config" / "gcloud") / "configurations" / s"config_$name"
    }

    def gcloudConfig(name: String, env: Map[String, String]): Either[String, String] = {
      if(gcloudFile(name, env).isRegularFile) Right(name)
      else                                    Left(s"gcloud configuration '$name' not found (see 'gcloud config configurations list')")
    }

    /** account/project/region... from the configuration file, an ini file with 'key = value' lines */
    def gcloudDetails(name: String, env: Map[String, String]): Seq[(String, String)] = {
      val wanted = Seq("account", "project", "region", "zone")
      val values = Try(gcloudFile(name, env).lines.toSeq).getOrElse(Seq.empty).flatMap { line =>
        line.split("=", 2).map(_.trim) match
          case Array(key, value) if wanted.contains(key) => Some(key -> value)
          case _                                         => None
      }.toMap
      wanted.flatMap(key => values.get(key).map(key -> _))
    }

    /** Explicit env entries win over the ones derived from java/gcloud */
    def desired(config: ShellConfig, env: Map[String, String]): (Desired, Seq[String]) = {

      val java   = config.java  .map(javaHome    (_, env))
      val gcloud = config.gcloud.map(gcloudConfig(_, env))

      val (vars, invalid) = config.env.getOrElse(Map.empty).partition { case (key, _) =>
        ValidKey.matches(key) && !Reserved.contains(key)
      }

      val derived = Map.empty[String, String]
        ++ java  .flatMap(_.toOption).map("JAVA_HOME"                   -> _)
        ++ gcloud.flatMap(_.toOption).map("CLOUDSDK_ACTIVE_CONFIG_NAME" -> _)

      val warnings = Seq(java, gcloud).flatten.flatMap(_.left.toOption) ++
        invalid.keys.toSeq.sorted.map(key => s"ignoring env '$key': not a valid name or managed by oys")

      val desired = Desired(
        path = java.flatMap(_.toOption).map(home => s"$home/bin"),
        vars = derived ++ vars
      )

      (desired, warnings)
    }
  }

  case class ShellCommand(options: ShellOptions, loader: ConfigLoader) {

    private def warn(message: String): UIO[Unit] = printLineError(s"oys: $message").orDie

    private def target: Task[Option[(File, Target)]] = {
      for
        found   <- loader.find
        trusted <- ZIO.attempt(Trust.entries)
        result  <- ZIO.foreach(found) { file =>
                     ZIO.attempt {
                       val path = file.pathAsString
                       val hash = Trust.hashOf(file)
                       (file, Target(path, hash, trusted.get(path).contains(hash)))
                     }
                   }
      yield result
    }

    private def desiredFor(file: File, target: Target, env: Map[String, String]): UIO[Desired] = {
      loader.parse(file).either.flatMap {
        case Left(error) =>
          warn(s"invalid ${target.file}: ${Option(error.getMessage).getOrElse(error.toString).linesIterator.nextOption().getOrElse("")}").as(Desired())
        case Right(local) =>
          local.shell match
            case None                       => ZIO.succeed(Desired())
            case Some(_) if !target.allowed => warn(s"${target.file} has shell settings but is not allowed. Run 'oys shell --allow' to apply them").as(Desired())
            case Some(config)               =>
              val (desired, warnings) = Resolve.desired(config, env)
              ZIO.foreachDiscard(warnings)(warn).as(desired)
      }
    }

    private def exportFor(shellName: String): Task[String] = {
      for
        _       <- Hooks.forShell(shellName)
        env     <- ZIO.attempt(sys.env)
        current  = env.get(State.Var).flatMap(State.decode)
        found   <- target
        script  <- if(current.map(_.target) == found.map(_._2)) ZIO.succeed("") // nothing changed, the common case
                   else
                     for
                       next <- ZIO.foreach(found) { case (file, t) => desiredFor(file, t, env).map(t -> _) }
                     yield Plan.render(Plan.transition(env, current, next))
      yield script
    }

    private def trust(fn: File => Unit, verb: String): Task[String] = {
      for
        found <- loader.find
        file  <- ZIO.fromOption(found).orElseFail(new Exception("No .oys found in this directory or its parents"))
        _     <- ZIO.attempt(fn(file))
      yield s"$verb ${file.pathAsString}"
    }

    private def status: Task[String] = {
      for
        found   <- target
        current <- ZIO.attempt(sys.env.get(State.Var).flatMap(State.decode))
      yield {
        val nearest = found match
          case None         => "none"
          case Some((_, t)) => s"${t.file} ${if(t.allowed) s"${GREEN}allowed${RESET}" else s"${RED}not allowed${RESET}"}"
        val applied = current.toSeq.flatMap { state =>
          state.vars.toSeq.sortBy(_._1).map { case (key, a) => s"  $key = ${a.value}" } ++
          state.path.map(entry => s"  PATH += $entry")
        }
        val hook = if(sys.env.contains(State.Var) || found.isEmpty) "" else s"\n${YELLOW}hook not active? add 'eval \"$$(oys shell --init zsh)\"' to ~/.zshrc${RESET}"
        s"""${BOLD}nearest .oys${RESET} : $nearest
           |${BOLD}applied${RESET}      : ${if(applied.isEmpty) "nothing" else ""}
           |${applied.mkString("\n")}$hook""".stripMargin.trim
      }
    }

    def run: Task[String] = {
      options match
        case o if o.init.isDefined     => Hooks.forShell(o.init.get)
        case o if o.`export`.isDefined =>
          // never break the prompt: report the problem and leave the shell as it is
          exportFor(o.`export`.get).catchAll(error => warn(Option(error.getMessage).getOrElse(error.toString)).as(""))
        case o if o.allow.value        => trust(Trust.allow, "allowed")
        case o if o.deny.value         => trust(Trust.deny , "denied")
        case o if o.status.value       => status
        case _                         => ZIO.fail(new Exception("Please specify an action: --init, --export, --allow, --deny or --status"))
    }
  }
}

object cfg {

  import domain.*
  import better.files.*
  import File.*
  import zio.config.*
  import zio.config.magnolia.*
  import zio.config.typesafe.*

  object GlobalConfig {
    val layer = ZLayer {
      val file = home / ".oysconfig"
      // the shell hook runs on every prompt, so a missing global config must not be an error
      if(file.exists)
        TypesafeConfigProvider
          .fromHoconFile(file.toJava, enableCommaSeparatedValueAsList = true)
          .load(deriveConfig[GlobalConfig])
      else
        ZIO.succeed(domain.GlobalConfig(quiet = false))
    }
  }

  case class ConfigLoader(global: GlobalConfig) {

    /** The nearest .oys, searching from the current directory up to the filesystem root */
    def find: Task[Option[File]] = {

      def findFrom(dir: File): Option[File] = {
        val file = dir / ".oys"
        if(file.isRegularFile) Some(file)
        else                   dir.parentOption.flatMap(findFrom)
      }

      ZIO.attempt(findFrom(File(".")))
    }

    def parse(file: File): Task[LocalConfig] = {
      for
        config <- TypesafeConfigProvider
                    .fromHoconFile(file.toJava, enableCommaSeparatedValueAsList = true)
                    .load(deriveConfig[LocalConfig])
      yield config.copy(root = file.parent.toJava.getAbsolutePath())
    }

    def load: Task[LocalConfig] = {
      for
        found  <- find
        file   <- ZIO.fromOption(found).orElseFail(new Exception("Can't find project configuration. Please run this command from a project root"))
        config <- parse(file)
      yield config
    }
  }

  object ConfigLoader {
    val layer = ZLayer.fromFunction(ConfigLoader.apply)
  }
}

object app {

  import cfg.*
  import domain.*
  import project.*
  import git.*
  import docker.*
  import shell.*
  import mainargs.*
  import zio.Console.*

  object Oys {
    val layer = ZLayer.fromFunction(Oys.apply)
  }

  case class Oys(global: GlobalConfig, loader: ConfigLoader) {
    def run(args: Seq[String]) = {

      def commandName(args: Seq[String]): Task[String] = {
        if(args.nonEmpty) ZIO.succeed(args(0))
        else              ZIO.fail(new Exception("No command name provided"))
      }

      def commandGiven(name: String, args: Seq[String]): Task[Command] = {
        
        def project = for {
          cfg <- ZIO.attempt(ParserForClass[ProjectOptions].constructOrThrow(args))
        } yield ProjectCommand(cfg)

        def git = for {
          cfg <- ZIO.attempt(ParserForClass[GitOptions].constructOrThrow(args))
        } yield GitCommand(cfg)

        // 'oys docker build|tag|push [ref]', and the original 'oys docker --build'
        def docker = {
          // mainargs 0.5 has no positional args on Scala 3: 'tag presto-api:v1' becomes 'tag --ref presto-api:v1'
          def withRef(args: Seq[String]): Seq[String] = args match
            case ref +: rest if !ref.startsWith("-") => Seq("--ref", ref) ++ rest
            case _                                   => args

          val (action, rest) = args.headOption.flatMap(DockerAction.parse) match
            case Some(action) => (Some(action), withRef(args.drop(1)))
            case None         => (None        , args)
          for
            cfg    <- ZIO.attempt(ParserForClass[DockerOptions].constructOrThrow(rest))
            chosen <- ZIO.fromOption(action.orElse(Option.when(cfg.build.value)(DockerAction.Build)))
                        .orElseFail(new Exception("Please specify an action: build, tag or push"))
          yield DockerCommand(chosen, cfg)
        }

        name match {
          case "project" => project
          case "git"     => git
          case "docker"  => docker
          case _         => ZIO.fail(new Exception(s"Unknown command '$name'"))
        }
      }

      def shellCommand(args: Seq[String]): Task[String] = {
        for
          cfg    <- ZIO.attempt(ParserForClass[ShellOptions].constructOrThrow(args))
          result <- ShellCommand(cfg, loader).run
        yield result
      }

      // 'shell' runs in any directory (it is called by the prompt hook), the others need a .oys
      def projectCommand(name: String, args: Seq[String]): Task[String] = {
        for
          local   <- loader.load
          command <- commandGiven(name, args)
          result  <- command.execute(global, local)
        yield result
      }

      for
        name   <- commandName(args)
        result <- if(name == "shell") shellCommand(args.drop(1)) else projectCommand(name, args.drop(1))
        _      <- ZIO.when(result.nonEmpty)(printLine(result))
      yield ()
    }
  }
}

object table {

  def DefaultRender(row: Int, col: Column, value: String): Cell = {
    if(row == 0) {
      Cell(value).colored(BOLD)
    } else {
      Cell(value)
    }
  }

  case class Cell(value: String, color: Option[String] = None) {
    def colored(color: String) = this.copy(color = Some(color))
  }

  type CellRender = (Int, Column, String) => Cell

  case class Column(name: String)
  case class Row(values: Seq[String])

  case class Table(cols: Seq[Column], rows: Seq[Row], renderCell: CellRender) {
    
    def render(): String = {
      
      def sizeOf(col: Column): Int = {
        cols.zipWithIndex.map { case (c, index) => if(c == col) index else -1 } find { _ >= 0 } match {
          case None      => 20
          case Some(idx) => 
            if(rows.isEmpty) 
              cols.map(_.name).map(_.length()).max
            else
              rows.flatMap(row => row.values(idx).split("\n")).map(_.length()).max
        }
      }
      
      def header: Seq[String] = cols.map(_.name)
      def renderRow(index: Int, values: Seq[String], sizes: Map[Column, Int]): String = {

        val byNumber: Map[Int, Column] = cols.zipWithIndex.toMap.map(_.swap)

        def renderInnerRow(inner: Seq[String]): String = {
          val cells: Seq[String] = inner.zipWithIndex.map {
            case (value, n) =>
              val col  = byNumber(n)
              val cell = renderCell(index, col, value)
              val text = cell.value.padTo(sizeOf(col), ' ')
              cell.color.map(color => s"${color}$text${RESET}").getOrElse(text)
          }

          " " + cells.mkString("  ") //•
        }

        def combineLists[A](ss:List[A]*) = {
          val sa = ss.reverse;
          (sa.head.map(List(_)) /: sa.tail)(_.zip(_).map(p=>p._2 :: p._1))
        }

        val count = values.map(_.split("\n").length).max
        
        val padded = values.map(_.split("\n").padTo(count, " ").toList).toList
        val combined = combineLists(padded: _*)

        combined.map(renderInnerRow).mkString("\n")
      }

      val sizes = cols.map(col => (col, sizeOf(col))).toMap
      val data = Seq(renderRow(0, header, sizes)) ++
      rows.zipWithIndex.map {
        case (row, index) => renderRow(index + 1, row.values, sizes)
      }

      data.mkString("\n")
    }
  }
}

object oys extends ZIOAppDefault { 

  import cfg.*
  import app.*

  override def run = 
    for {
      args   <- getArgs
      result <- ZIO
        .serviceWithZIO[Oys](_.run(args))
        .provide(
          GlobalConfig.layer,
          ConfigLoader.layer,
          Oys.layer
        )
        // a message is more useful than a fiber stack trace; --debug commands still print their own details
        .catchAll(error => printLineError(s"${RED}${Option(error.getMessage).getOrElse(error.toString)}${RESET}").orDie *> exit(ExitCode.failure))
    } yield result
}

// @main def test() = {

//   import table.*
  
//   def render(row: Int, column: Column, value: String) = Cell(value)
  
//   val rows = Seq(
//     Row(values = Seq("a", "b")),
//     Row(values = Seq("a\naa", "b\nbb\nbbb"))
//   )
  
//   println {
//     Table(
//       cols       = Seq(Column("A"), Column("B")), 
//       rows       = rows,
//       renderCell = render
//     ).render()
//   }
// }
