import git.*
import better.files.*
import scala.sys.process.*

class ArgsSpec extends munit.FunSuite {

  test("splits on whitespace") {
    assertEquals(Args.split("git log  -1"), Right(Seq("git", "log", "-1")))
  }

  test("quotes keep spaces and are removed") {
    assertEquals(Args.split("""git log --format='%an %s' -m "a b""""), Right(Seq("git", "log", "--format=%an %s", "-m", "a b")))
    assertEquals(Args.split("""echo "it's" 'say "hi"'"""), Right(Seq("echo", "it's", "say \"hi\"")))
  }

  test("backslashes escape outside quotes and some characters inside double quotes") {
    assertEquals(Args.split("""a\ b "c\"d" 'e\f'"""), Right(Seq("a b", "c\"d", "e\\f")))
  }

  test("empty quotes are an argument") {
    assertEquals(Args.split("""commit -m """""), Right(Seq("commit", "-m", "")))
  }

  test("unterminated quotes are an error") {
    assert(Args.split("log 'oops").isLeft)
  }
}

/** Runs 'oys git --ff' against real repositories: a bare origin, a clone that gets pushed to, and the clone under test */
class FastForwardSpec extends munit.FunSuite {

  import domain.*
  import zio.*

  def sh(dir: File, cmd: String*): String = {
    val all = Seq("git", "-c", "user.name=test", "-c", "user.email=test@test", "-c", "init.defaultBranch=master") ++ cmd
    Process(all, dir.toJava).!!.trim
  }

  def commit(dir: File, name: String): Unit = {
    (dir / name).overwrite(name)
    sh(dir, "add", name)
    sh(dir, "commit", "-q", "-m", name)
  }

  def ff(root: File): String = {
    val options = cli.parse(Seq("git", "--ff")).toOption.get.asInstanceOf[cli.Parsed.Git].options
    Unsafe.unsafe { implicit unsafe =>
      Runtime.default.unsafe.run(GitCommand(options).execute(LocalConfig(root = root.pathAsString))).getOrThrow()
    }
  }

  test("fast forwards without touching the working tree, merges only the checked out branch") {
    val tmp    = File.newTemporaryDirectory()
    val origin = (tmp / "origin.git").createDirectories()
    val pusher = tmp / "pusher"
    val root   = (tmp / "workspace").createDirectories()
    val work   = root / "work"

    sh(origin, "init", "-q", "--bare")
    pusher.createDirectories()
    sh(pusher, "init", "-q")
    sh(pusher, "remote", "add", "origin", origin.pathAsString)
    commit(pusher, "one")
    sh(pusher, "push", "-q", "origin", "master")
    sh(pusher, "checkout", "-q", "-b", "develop")
    sh(pusher, "push", "-q", "origin", "develop")

    sh(tmp, "clone", "-q", origin.pathAsString, work.pathAsString)
    sh(work, "checkout", "-q", "develop")
    (work / "uncommitted.txt").overwrite("work in progress")

    // both branches move on the remote
    sh(pusher, "checkout", "-q", "master"); commit(pusher, "two");   sh(pusher, "push", "-q", "origin", "master")
    sh(pusher, "checkout", "-q", "develop"); commit(pusher, "three"); sh(pusher, "push", "-q", "origin", "develop")

    val result = ff(root)
    assert(result.contains("master:ff, develop:ff"), result)

    assertEquals(sh(work, "rev-parse", "--abbrev-ref", "HEAD"), "develop")              // still on the same branch
    assertEquals((work / "uncommitted.txt").contentAsString, "work in progress")      // untouched
    assertEquals(sh(work, "rev-parse", "master") , sh(pusher, "rev-parse", "master"))
    assertEquals(sh(work, "rev-parse", "develop"), sh(pusher, "rev-parse", "develop"))
    assert((work / "three").exists)                                                     // develop was merged into the tree

    // up to date on a second run; a diverged master is left alone
    assert(ff(root).contains("master:_, develop:_"))
    sh(pusher, "checkout", "-q", "master"); commit(pusher, "remote-only"); sh(pusher, "push", "-q", "origin", "master")
    val before = sh(work, "rev-parse", "master")
    sh(work, "checkout", "-q", "master"); commit(work, "local-only"); sh(work, "checkout", "-q", "develop")
    val local = sh(work, "rev-parse", "master")
    assert(ff(root).contains("master:diverged"))
    assertEquals(sh(work, "rev-parse", "master"), local)
    assertNotEquals(local, before)

    tmp.delete()
  }
}

/** One repo with an unreachable origin among healthy ones: every repo is reported, failures are summarized at the end */
class FailureReportSpec extends munit.FunSuite {

  import domain.*
  import zio.*

  def sh(dir: File, cmd: String*): String = {
    val all = Seq("git", "-c", "user.name=test", "-c", "user.email=test@test", "-c", "init.defaultBranch=master") ++ cmd
    Process(all, dir.toJava).!!.trim
  }

  def plain(text: String) = text.replaceAll("\u001b\\[[0-9;]*m", "")

  def git(root: File, args: String*): Either[Throwable, String] = {
    val options = cli.parse("git" +: args).toOption.get.asInstanceOf[cli.Parsed.Git].options
    Unsafe.unsafe { implicit unsafe =>
      Runtime.default.unsafe.run(GitCommand(options).execute(LocalConfig(root = root.pathAsString)).either).getOrThrow()
    }
  }

  def workspace(): (File, File) = {
    val tmp    = File.newTemporaryDirectory()
    val origin = (tmp / "origin.git").createDirectories()
    val root   = (tmp / "workspace").createDirectories()
    sh(origin, "init", "-q", "--bare")
    for name <- Seq("alpha", "broken", "gamma") do
      val repo = (root / name).createDirectories()
      sh(repo, "init", "-q")
      (repo / "file").overwrite(name)
      sh(repo, "add", "file")
      sh(repo, "commit", "-q", "-m", name)
      sh(repo, "remote", "add", "origin", if(name == "broken") (tmp / "nowhere.git").pathAsString else origin.pathAsString)
    (tmp, root)
  }

  def report(result: Either[Throwable, String]): String = result match
    case Left(PartialFailure(report)) => plain(report)
    case other                        => fail(s"expected a partial failure, got $other")

  test("fetch: all repos in the table, only the broken one in the summary") {
    val (tmp, root) = workspace()
    val out = report(git(root, "--fetch"))
    assert(out.contains("alpha") && out.contains("gamma"), out)
    assert(out.contains("1 of 3 repositories failed"), out)
    assert(out.contains("✗ broken"), out)
    assert(out.contains("$ git fetch"), out)
    assert(out.contains("exit code"), out)
    assert(out.contains("nowhere.git"), out)                       // git's own message
    val summary = out.substring(out.indexOf("repositories failed"))
    assert(!summary.contains("alpha") && !summary.contains("gamma"), summary)
    tmp.delete()
  }

  test("ff: the fetch error is reported with the repo, the other repos still run") {
    val (tmp, root) = workspace()
    val out = report(git(root, "--ff"))
    assert(out.contains("fetch:error"), out)
    assert(out.contains("✗ broken"), out)
    assert(out.contains("$ git fetch origin"), out)
    tmp.delete()
  }

  test("status: a repo that can't be read is shown as error, the others normally") {
    val (tmp, root) = workspace()
    (root / "broken" / ".git" / "HEAD").overwrite("garbage\n")    // makes every git command fail there
    val out = report(git(root, "--status"))
    assert(out.contains("alpha") && out.contains("gamma"), out)
    assert(out.contains("error"), out)
    assert(out.contains("✗ broken"), out)
    tmp.delete()
  }

  test("everything fine: no summary, no failure") {
    val (tmp, root) = workspace()
    (root / "broken").delete()
    assert(git(root, "--fetch").isRight)
    tmp.delete()
  }

  test("a single failing command still says where and why in its message (used outside the multi-repo report)") {
    val error = CommandFailed("/x/presto-api", "git fetch origin", Some(128), "\nfatal: could not read from remote\n")
    assertEquals(error.getMessage, "'git fetch origin' failed in /x/presto-api (exit code 128): fatal: could not read from remote")
  }
}
