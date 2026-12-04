import zio.*
import zio.Console.*
import io.AnsiColor._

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

    /** docker's own error for a missing image doesn't say what to do about it */
    private def ensureExists(ref: String): Task[Unit] = {
      ZIO.unless(dry) {
        git.runArgs(debug)(dir, Seq("docker", "image", "inspect", "--format", "{{.Id}}", ref)).orElseFail {
          new Exception(s"Image '$ref' doesn't exist locally. Build it first, or pass an existing image (see 'docker images')")
        }
      }.unit
    }

    private def tag(local: LocalConfig): Task[(String, String)] = {
      for
        ref    <- localRef(local)
        target <- registry(local).map(Naming.remote(ref, _))
        _      <- ensureExists(ref)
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

    override def execute(local: LocalConfig): Task[String] = {
      action match
        case DockerAction.Build => build(local)
        case DockerAction.Tag   => tag(local).map { case (ref, target) => if(dry) "" else s"Tagged ${BOLD}$ref${RESET} as ${BOLD}$target${RESET}" }
        case DockerAction.Push  => push(local)
    }
  }
}
