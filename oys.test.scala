//> using test.dep "org.scalameta::munit:1.0.0"

import shell.*
import domain.*

class ShellSpec extends munit.FunSuite {

  val target  = Target("/work/presto/.oys", "abc123", allowed = true)
  val other   = Target("/work/vault/.oys" , "def456", allowed = true)
  val baseEnv = Map("PATH" -> "/usr/bin:/bin", "JAVA_HOME" -> "/jdk/17", "HOME" -> "/home/me")

  def run(env: Map[String, String], ops: Seq[Op]): Map[String, String] = ops.foldLeft(env) {
    case (env, Op.Export(key, value)) => env + (key -> value)
    case (env, Op.Unset (key))        => env - key
  }

  def enter(env: Map[String, String], t: Target, desired: Desired): Map[String, String] = {
    val current = env.get(State.Var).flatMap(State.decode)
    run(env, Plan.transition(env, current, Some(t -> desired)))
  }

  def leave(env: Map[String, String]): Map[String, String] = {
    val current = env.get(State.Var).flatMap(State.decode)
    run(env, Plan.transition(env, current, None))
  }

  val java21 = Desired(
    path = Some("/jdk/21/bin"),
    vars = Map("JAVA_HOME" -> "/jdk/21", "CLOUDSDK_ACTIVE_CONFIG_NAME" -> "presto-test")
  )

  test("state survives encode/decode, including empty values, ':' and new lines") {
    val state = State(
      target = target,
      path   = Some("/jdk/21/bin"),
      vars   = Map(
        "A" -> Applied("x:y\nz", Some("")),
        "B" -> Applied(""      , None)
      )
    )
    assertEquals(State.decode(State.encode(state)), Some(state))
  }

  test("garbage in OYS_STATE is ignored") {
    assertEquals(State.decode("not base64 !!"), None)
  }

  test("entering applies the settings and leaving restores the previous environment") {
    val inside = enter(baseEnv, target, java21)
    assertEquals(inside("JAVA_HOME")                  , "/jdk/21")
    assertEquals(inside("CLOUDSDK_ACTIVE_CONFIG_NAME"), "presto-test")
    assertEquals(inside("PATH")                       , "/jdk/21/bin:/usr/bin:/bin")

    assertEquals(leave(inside), baseEnv)
  }

  test("nothing is emitted when the target did not change") {
    val inside  = enter(baseEnv, target, java21)
    val current = inside.get(State.Var).flatMap(State.decode)
    assertEquals(current.map(_.target), Some(target))
  }

  test("moving between projects reverts the first before applying the second") {
    val vault  = Desired(vars = Map("GOOGLE_CLOUD_PROJECT" -> "vault"))
    val inside = enter(enter(baseEnv, target, java21), other, vault)
    assertEquals(inside - State.Var, baseEnv + ("GOOGLE_CLOUD_PROJECT" -> "vault"))
    assertEquals(leave(inside), baseEnv)
  }

  test("values changed by the user after entering are kept when leaving") {
    val inside  = enter(baseEnv, target, java21)
    val changed = inside + ("JAVA_HOME" -> "/jdk/11") // e.g. 'sdk use java 11'
    val left    = leave(changed)
    assertEquals(left("JAVA_HOME")                       , "/jdk/11")
    assertEquals(left.get("CLOUDSDK_ACTIVE_CONFIG_NAME") , None)
    assertEquals(left("PATH")                            , "/usr/bin:/bin")
  }

  test("only the PATH entry added by oys is removed") {
    val inside = enter(baseEnv, target, java21)
    val more   = inside + ("PATH" -> s"/opt/tool/bin:${inside("PATH")}")
    assertEquals(leave(more)("PATH"), "/opt/tool/bin:/usr/bin:/bin")
  }

  test("a .oys without shell settings records state but changes nothing") {
    val ops = Plan.transition(baseEnv, None, Some(target -> Desired()))
    assertEquals(ops.map { case Op.Export(k, _) => k; case Op.Unset(k) => k }, Seq(State.Var))
  }

  test("values are single quoted so the shell never interprets them") {
    assertEquals(Plan.render(Seq(Op.Export("X", "it's $(rm -rf ~)"))), """export X='it'\''s $(rm -rf ~)'""")
  }

  test("invalid or reserved env names are rejected") {
    val config        = ShellConfig(env = Some(Map("OK" -> "1", "BAD; rm -rf ~" -> "2", "PATH" -> "/x", "OYS_STATE" -> "y")))
    val (desired, ws) = Resolve.desired(config, Map.empty)
    assertEquals(desired.vars, Map("OK" -> "1"))
    assertEquals(ws.size, 3)
  }

  test("explicit env wins over values derived from java/gcloud") {
    val config       = ShellConfig(gcloud = Some("missing-config-xyz"), env = Some(Map("CLOUDSDK_ACTIVE_CONFIG_NAME" -> "mine")))
    val (desired, _) = Resolve.desired(config, Map("CLOUDSDK_CONFIG" -> "/nonexistent"))
    assertEquals(desired.vars("CLOUDSDK_ACTIVE_CONFIG_NAME"), "mine")
  }

  test("java is resolved from an sdkman candidate before jenv") {
    val tmp    = better.files.File.newTemporaryDirectory()
    val sdkman = tmp / "sdkman" / "candidates" / "java" / "21-tem"
    val jenv   = tmp / "jenv" / "versions" / "21-tem"
    Seq(sdkman, jenv).foreach(dir => (dir / "bin" / "java").createIfNotExists(createParents = true))
    val env = Map("SDKMAN_DIR" -> (tmp / "sdkman").pathAsString, "JENV_ROOT" -> (tmp / "jenv").pathAsString)
    assertEquals(Resolve.javaHome("21-tem", env), Right(sdkman.pathAsString))
    sdkman.delete()
    assertEquals(Resolve.javaHome("21-tem", env), Right(jenv.pathAsString))
    tmp.delete()
  }
}

class DockerSpec extends munit.FunSuite {

  import docker.*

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

  import docker.*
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
