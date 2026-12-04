import zio.*
import zio.Console.*
import io.AnsiColor._

/** Command line parsing, kept pure so every command shape can be tested without running anything */
object cli {

  import project.*
  import git.*
  import docker.*
  import shell.*
  import mainargs.*

  enum Parsed {
    case Help
    case Version
    case Shell  (options: ShellOptions)
    case Project(options: ProjectOptions)
    case Git    (options: GitOptions)
    case Docker (action: DockerAction, options: DockerOptions)
  }

  val usage = s"""${BOLD}oys${RESET} - multi-repo workspace helper
    |
    |  oys project --describe                   what the nearest .oys sets up, checked against this machine
    |  oys git --status [--full] | --ff | --fetch | --exec "<git args>"
    |  oys docker build | tag | push [image:tag] [--tag t] [--registry r] [--dry-run] [--debug]
    |  oys shell --init zsh|bash | --allow | --deny | --status
    |  oys --version
    |
    |See commands.md for details.""".stripMargin

  private def clean[T](result: Either[String, T]): Either[String, T] = result.left.map(_.trim)

  // 'oys docker build|tag|push [ref]', and the original 'oys docker --build'
  private def dockerCommand(args: Seq[String]): Either[String, Parsed] = {

    // mainargs 0.5 has no positional args on Scala 3: 'tag presto-api:v1' becomes 'tag --ref presto-api:v1'
    def withRef(args: Seq[String]): Seq[String] = args match
      case ref +: rest if !ref.startsWith("-") => Seq("--ref", ref) ++ rest
      case _                                   => args

    val (action, rest) = args.headOption.flatMap(DockerAction.parse) match
      case Some(action) => (Some(action), withRef(args.drop(1)))
      case None         => (None        , args)

    for
      opts   <- clean(ParserForClass[DockerOptions].constructEither(rest))
      chosen <- action.orElse(Option.when(opts.build.value)(DockerAction.Build)).toRight("Please specify an action: build, tag or push")
    yield Parsed.Docker(chosen, opts)
  }

  def parse(args: Seq[String]): Either[String, Parsed] = {
    args match
      case Seq() | Seq("help" | "--help" | "-h") => Right(Parsed.Help)
      case Seq("--version" | "version")          => Right(Parsed.Version)
      case "shell"   +: rest                     => clean(ParserForClass[ShellOptions]  .constructEither(rest)).map(Parsed.Shell(_))
      case "project" +: rest                     => clean(ParserForClass[ProjectOptions].constructEither(rest)).map(Parsed.Project(_))
      case "git"     +: rest                     => clean(ParserForClass[GitOptions]    .constructEither(rest)).map(Parsed.Git(_))
      case "docker"  +: rest                     => dockerCommand(rest)
      case name      +: _                        => Left(s"Unknown command '$name'. Run 'oys --help'")
  }
}

/** Filled by install.sh (resources/oys-build.properties), so 'oys --version' tells which commit a binary came from */
object buildinfo {

  import java.util.Properties
  import scala.util.Try

  private lazy val props: Option[Properties] = Try {
    val stream = getClass.getResourceAsStream("/oys-build.properties")
    val props  = new Properties()
    props.load(stream)
    stream.close()
    props
  }.toOption

  def describe: String = props match
    case None        => "oys dev build (no version info, build with ./install.sh)"
    case Some(props) =>
      def get(key: String) = Option(props.getProperty(key)).getOrElse("?")
      s"oys ${get("commit")} (${get("branch")}, built ${get("date")})"
}

object app {

  import cfg.*
  import domain.*
  import cli.Parsed
  import project.*
  import git.*
  import docker.*
  import shell.*

  object Oys {
    val layer = ZLayer.fromFunction(Oys.apply)
  }

  case class Oys(loader: ConfigLoader) {

    // 'shell' runs in any directory (it is called by the prompt hook), the others need a .oys
    private def withProject(command: Command): Task[String] = {
      for
        local  <- loader.load
        result <- command.execute(local)
      yield result
    }

    def run(args: Seq[String]): Task[Unit] = {
      for
        parsed <- ZIO.fromEither(cli.parse(args)).mapError(new Exception(_))
        result <- parsed match
                    case Parsed.Help                    => ZIO.succeed(cli.usage)
                    case Parsed.Version                 => ZIO.succeed(buildinfo.describe)
                    case Parsed.Shell  (options)        => ShellCommand(options, loader).run
                    case Parsed.Project(options)        => withProject(ProjectCommand(options))
                    case Parsed.Git    (options)        => withProject(GitCommand(options))
                    case Parsed.Docker (action, opts)   => withProject(DockerCommand(action, opts))
        _      <- ZIO.when(result.nonEmpty)(printLine(result))
      yield ()
    }
  }
}

object oys extends ZIOAppDefault {

  import cfg.*
  import app.*

  override def run =
    for
      args   <- getArgs
      result <- ZIO
        .serviceWithZIO[Oys](_.run(args))
        .provide(
          ConfigLoader.layer,
          Oys.layer
        )
        // a message is more useful than a fiber stack trace; --debug commands still print their own details
        .catchAll {
          case domain.PartialFailure(report) => printLine(report).orDie *> exit(ExitCode.failure)
          case error                         => printLineError(s"${RED}${Option(error.getMessage).getOrElse(error.toString)}${RESET}").orDie *> exit(ExitCode.failure)
        }
    yield result
}
