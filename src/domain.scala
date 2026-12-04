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

  trait Command {
    def execute(local: LocalConfig): Task[String]
  }
}
