import zio.*
import zio.Console.*
import io.AnsiColor._

object domain {

  import better.files.*
  import File.*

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

  /** An external command that failed, with everything needed to tell which one, where and why */
  case class CommandFailed (
    dir      : String,
    command  : String,
    exitCode : Option[Int],
    output   : String
  ) extends Exception(
    s"'$command' failed in $dir${exitCode.fold("")(code => s" (exit code $code)")}" +
    output.linesIterator.map(_.trim).find(_.nonEmpty).fold("")(line => s": $line")
  )

  /** A multi-repo operation that finished with some failures. 'report' is its full output, failures summary included */
  case class PartialFailure(report: String) extends Exception(report)

  trait Command {
    def execute(local: LocalConfig): Task[String]
  }
}
