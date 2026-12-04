import docker.*

class DockerSpec extends munit.FunSuite {


  test("release and hotfix branches are tagged with their version") {
    assertEquals(Naming.tagFor("release/v1.2.0", None, "abc"), Right("v1.2.0"))
    assertEquals(Naming.tagFor("hotfix/v1.2.1" , None, "abc"), Right("v1.2.1"))
  }

  test("other branches are tagged with version, branch and hash") {
    assertEquals(Naming.tagFor("develop", Some("1.0.0"), "a1b2c3"), Right("1.0.0-develop-a1b2c3"))
    assert(Naming.tagFor("develop", None, "a1b2c3").isLeft)
  }

  test("version is read from build.sbt") {
    assertEquals(Naming.versionFrom("""ThisBuild / version := "2.20.0""""), Some("2.20.0"))
    assertEquals(Naming.versionFrom("name := \"x\""), None)
  }

  test("remote reference prefixes the registry") {
    assertEquals(Naming.remote("presto-api:v1", "us.gcr.io/oystr-cloud-test") , "us.gcr.io/oystr-cloud-test/presto-api:v1")
    assertEquals(Naming.remote("presto-api:v1", "us.gcr.io/oystr-cloud-test/"), "us.gcr.io/oystr-cloud-test/presto-api:v1")
  }

  test("actions are parsed case-insensitively") {
    assertEquals(DockerAction.parse("push"), Some(DockerAction.Push))
    assertEquals(DockerAction.parse("--build"), None)
  }
}

class BuildSbtSpec extends munit.FunSuite {

  import better.files.*

  test("build.sbt is found in the module or up to the project root, never above it") {
    val tmp     = File.newTemporaryDirectory()
    val root    = (tmp / "project").createDirectories()
    val module  = (root / "modules" / "backend").createDirectories()
    val rootSbt = (root / "build.sbt").createFile()
    (tmp / "build.sbt").createFile()

    assertEquals(Naming.buildSbt(module, root), Some(rootSbt))

    val moduleSbt = (module / "build.sbt").createFile()
    assertEquals(Naming.buildSbt(module, root), Some(moduleSbt))

    rootSbt.delete(); moduleSbt.delete()
    assertEquals(Naming.buildSbt(module, root), None) // tmp/build.sbt is outside the project
    tmp.delete()
  }
}
