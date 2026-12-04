import zio.*
import zio.Console.*
import io.AnsiColor._

object cfg {

  import domain.*
  import better.files.*
  import File.*
  import zio.config.*
  import zio.config.magnolia.*
  import zio.config.typesafe.*

  /**
   * Parses a .oys. Typesafe's own includer appends .conf/.json/.properties to names with an unknown extension and
   * skips missing includes silently, so 'include "../.oys"' would never work. This one loads exactly the named file,
   * relative to the including file, and fails when it is missing or when includes form a cycle.
   */
  object Hocon {

    import com.typesafe.config.*
    import scala.util.Try

    def parse(file: File): Config = parse(file, Set.empty).resolve()

    private def parse(file: File, seen: Set[String]): Config = {

      val path = file.pathAsString
      if(seen.contains(path)) throw new Exception(s"Include cycle: ${(seen + path).mkString(" -> ")}")

      def load(name: String): ConfigObject = {
        val included =
          if     (name.startsWith("/"))  File(name)
          else if(name.startsWith("~/")) home / name.drop(2)
          else                           file.parent / name
        if(!included.isRegularFile) throw new Exception(s"$path includes '$name', but ${included.pathAsString} doesn't exist")
        parse(included, seen + path).root()
      }

      val includer = new ConfigIncluder with ConfigIncluderFile {
        override def withFallback(fallback: ConfigIncluder): ConfigIncluder               = this
        override def include    (context: ConfigIncludeContext, what: String)       : ConfigObject = load(what)
        override def includeFile(context: ConfigIncludeContext, what: java.io.File) : ConfigObject = load(what.getPath)
      }

      val options = ConfigParseOptions.defaults()
        .setSyntax(ConfigSyntax.CONF)
        .setAllowMissing(false)
        .setIncluder(includer)

      ConfigFactory.parseFile(file.toJava, options)
    }

    /** The resolved 'shell' section (includes applied), rendered the same way every time. Empty when there is none */
    def shellSection(config: Config): String = {
      if(config.hasPath("shell")) config.getValue("shell").render(ConfigRenderOptions.concise())
      else                        ""
    }

    /** 'name' from the .oys, or the directory name */
    def projectName(file: File, config: Config): String = {
      Some(config).filter(_.hasPath("name")).map(_.getString("name")).filter(_.nonEmpty).getOrElse(file.parent.name)
    }
  }

  case class ConfigLoader() {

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
        hocon  <- ZIO.attempt(Hocon.parse(file))
        config <- TypesafeConfigProvider
                    .fromTypesafeConfig(hocon, enableCommaSeparatedValueAsList = true)
                    .load(deriveConfig[LocalConfig])
      // zio-config decodes a missing section whose fields are all optional as Some(<all None>), so presence comes from the file
      yield config.copy(
        root  = file.parent.toJava.getAbsolutePath(),
        shell = config.shell.filter(_ => hocon.hasPath("shell")),
        build = config.build.filter(_ => hocon.hasPath("build"))
      )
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
    val layer = ZLayer.succeed(ConfigLoader())
  }
}
