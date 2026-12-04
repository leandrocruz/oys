import cfg.*
import better.files.*

class HoconSpec extends munit.FunSuite {

  def project(): (File, File, File) = {
    val tmp    = File.newTemporaryDirectory()
    val parent = (tmp / "parent").createDirectories()
    val child  = (parent / "child").createDirectories()
    (parent / ".oys").overwrite("""name = "parent"
      |shell { gcloud = "presto", env { A = "from-parent" } }
      |build { registry = "parent-registry" }
      |""".stripMargin)
    (child / ".oys").overwrite("""include "../.oys"
      |name = "child"
      |shell { java = "17" }
      |""".stripMargin)
    (tmp, parent / ".oys", child / ".oys")
  }

  test("include loads the exact file, relative to the including file, and merges it") {
    val (tmp, _, child) = project()
    val config = Hocon.parse(child)
    assertEquals(config.getString("name")            , "child")
    assertEquals(config.getString("build.registry")  , "parent-registry")
    assertEquals(config.getString("shell.gcloud")    , "presto")
    assertEquals(config.getString("shell.java")      , "17")
    assertEquals(config.getString("shell.env.A")     , "from-parent")
    tmp.delete()
  }

  test("a missing include is an error, not silently ignored") {
    val tmp = File.newTemporaryDirectory()
    (tmp / ".oys").overwrite("include \"../nope/.oys\"\n")
    val error = intercept[Exception](Hocon.parse(tmp / ".oys"))
    assert(error.getMessage.contains("doesn't exist"), error.getMessage)
    tmp.delete()
  }

  test("include cycles are an error") {
    val tmp = File.newTemporaryDirectory()
    (tmp / "a").createDirectories(); (tmp / "b").createDirectories()
    (tmp / "a" / ".oys").overwrite("include \"../b/.oys\"\n")
    (tmp / "b" / ".oys").overwrite("include \"../a/.oys\"\n")
    val error = intercept[Exception](Hocon.parse(tmp / "a" / ".oys"))
    assert(error.getMessage.contains("cycle"), error.getMessage)
    tmp.delete()
  }

  test("trust covers the shell section only, including what comes from included files") {
    val (tmp, parent, child) = project()
    val original = shell.Trust.hashOf(child)

    child.append("build { image = \"x\" }\n")
    parent.append("modules { inclusions = [\"/somewhere\"] }\n")
    assertEquals(shell.Trust.hashOf(child), original)          // not shell: still trusted

    parent.append("shell { env { B = \"new\" } }\n")
    assertNotEquals(shell.Trust.hashOf(child), original)       // the parent's shell changed: must be allowed again
    tmp.delete()
  }

  test("a whole-file hash stored by older versions is still accepted while the file is unchanged") {
    val (tmp, _, child) = project()
    val legacy = java.security.MessageDigest.getInstance("SHA-256").digest(child.byteArray).map("%02x".format(_)).mkString
    val stored = Map(child.pathAsString -> legacy)
    assert(shell.Trust.isAllowed(child, shell.Trust.hashOf(child), stored))
    child.append("# edited\n")
    assert(!shell.Trust.isAllowed(child, shell.Trust.hashOf(child), stored))
    tmp.delete()
  }

  test("sections that are not in the file are None") {
    import zio.*
    def load(content: String): domain.LocalConfig = {
      val tmp = File.newTemporaryDirectory()
      (tmp / ".oys").overwrite(content)
      try Unsafe.unsafe { implicit unsafe => Runtime.default.unsafe.run(ConfigLoader().parse(tmp / ".oys")).getOrThrow() }
      finally tmp.delete()
    }
    val bare = load("name = \"x\"\n")
    assertEquals(bare.shell, None)
    assertEquals(bare.build, None)
    val full = load("shell { java = \"21\" }\nbuild { }\n")
    assertEquals(full.shell.flatMap(_.java), Some("21"))
    assert(full.build.isDefined)
  }

  test("project name is 'name', or the directory name") {
    val tmp = File.newTemporaryDirectory()
    (tmp / ".oys").overwrite("shell { }\n")
    assertEquals(Hocon.projectName(tmp / ".oys", Hocon.parse(tmp / ".oys")), tmp.name)
    (tmp / ".oys").overwrite("name = \"Presto\"\n")
    assertEquals(Hocon.projectName(tmp / ".oys", Hocon.parse(tmp / ".oys")), "Presto")
    tmp.delete()
  }
}
