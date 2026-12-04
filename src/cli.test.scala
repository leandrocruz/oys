import cli.*
import cli.Parsed
import docker.DockerAction

class CliSpec extends munit.FunSuite {

  def parsed(args: String*): Parsed = parse(args).fold(error => fail(s"expected a command, got: $error"), identity)

  test("help and version") {
    assertEquals(parsed()           , Parsed.Help)
    assertEquals(parsed("--help")   , Parsed.Help)
    assertEquals(parsed("--version"), Parsed.Version)
  }

  test("shell --export uses the field named 'export'") {
    parsed("shell", "--export", "zsh") match
      case Parsed.Shell(options) => assertEquals(options.`export`, Some("zsh"))
      case other                 => fail(s"unexpected $other")
  }

  test("docker actions, with the image right after the action") {
    parsed("docker", "push", "presto-api:v1", "--dry-run") match
      case Parsed.Docker(action, options) =>
        assertEquals(action                  , DockerAction.Push)
        assertEquals(options.ref             , Some("presto-api:v1"))
        assertEquals(options.`dry-run`.value , true)
      case other => fail(s"unexpected $other")
  }

  test("docker --tag and --registry") {
    parsed("docker", "tag", "--tag", "v0.0.1", "--registry", "eu.gcr.io/x") match
      case Parsed.Docker(action, options) =>
        assertEquals(action          , DockerAction.Tag)
        assertEquals(options.ref     , None)
        assertEquals(options.tag     , Some("v0.0.1"))
        assertEquals(options.registry, Some("eu.gcr.io/x"))
      case other => fail(s"unexpected $other")
  }

  test("the original 'docker --build' still works") {
    assertEquals(parsed("docker", "--build").asInstanceOf[Parsed.Docker].action, DockerAction.Build)
  }

  test("git --exec keeps its argument as one string") {
    parsed("git", "--exec", "log --format='%an %s' -1") match
      case Parsed.Git(options) => assertEquals(options.exec, Some("log --format='%an %s' -1"))
      case other               => fail(s"unexpected $other")
  }

  test("errors") {
    assert(parse(Seq("nope")).isLeft)
    assert(parse(Seq("docker")).isLeft)                // no action
    assert(parse(Seq("shell", "--bogus")).isLeft)
    assert(parse(Seq("docker", "push", "--nope")).isLeft)
  }
}
