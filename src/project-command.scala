import zio.*
import zio.Console.*
import io.AnsiColor._

object project {

  import better.files.*
  import File.*
  import domain.*
  import mainargs.*
  import shell.{Resolve, State, Trust}

  @main(name = "project options")
  case class ProjectOptions(
    @arg(doc = "describe the project: modules, docker, java, gcloud, env and shell hook status")
    describe: Flag
  )

  case class ProjectCommand(options: ProjectOptions) extends Command {

    private def ok   (str: String) = s"${GREEN}$str${RESET}"
    private def bad  (str: String) = s"${RED}$str${RESET}"
    private def faint(str: String) = s"${BLUE}$str${RESET}"
    private def title(str: String) = s"${BOLD}$str${RESET}"

    /** Aligned 'key : value' lines, the value already formatted */
    private def section(name: String, rows: Seq[(String, String)]): String = {
      val width = rows.map(_._1.length).maxOption.getOrElse(0)
      (title(name) +: rows.map { case (key, value) => s"  ${key.padTo(width, ' ')} : $value" }).mkString("\n")
    }

    private def modules(local: LocalConfig): String = {
      def files(paths: Seq[String]): String = {
        if(paths.isEmpty) faint("none")
        else paths.map(local.resolve).map { f =>
          s"\n    - ${f.canonicalPath} ${if(f.exists) ok("FOUND") else bad("MISSING")}"
        }.mkString
      }
      section("Modules", Seq(
        "inclusions" -> files(local.modules.inclusions),
        "exclusions" -> files(local.modules.exclusions)
      ))
    }

    private def docker(local: LocalConfig): String = {
      val build = local.build
      section("Docker", Seq(
        "image"    -> build.flatMap(_.image)   .getOrElse(faint("not set, uses the module directory name")),
        "registry" -> build.flatMap(_.registry).getOrElse(bad("not set, 'oys docker tag/push' need --registry"))
      ))
    }

    private def shellSettings(local: LocalConfig, oys: File, env: Map[String, String]): String = {
      val config = local.shell.getOrElse(ShellConfig())

      val java = config.java match
        case None          => faint("not set, sdkman/jenv decide")
        case Some(version) => Resolve.javaHome(version, env).fold(bad, home => s"$version ${faint(s"-> $home")}")

      val gcloud = config.gcloud match
        case None       => faint("not set, uses the global active configuration")
        case Some(name) => Resolve.gcloudConfig(name, env).fold(bad, _ => {
          val details = Resolve.gcloudDetails(name, env).map { case (key, value) => s"$key=$value" }
          s"$name ${faint(details.mkString("(", ", ", ")"))}"
        })

      val vars = config.env.getOrElse(Map.empty).toSeq.sortBy(_._1)
      val envs =
        if(vars.isEmpty) faint("none")
        else vars.map { case (key, value) => s"\n    $key = $value" }.mkString

      val hash    = Trust.hashOf(oys)
      val allowed = Trust.isAllowed(oys, hash)
      val trust   =
        if(local.shell.isEmpty) faint("nothing to trust")
        else if(allowed)        ok("allowed")
        else                    bad("not allowed, run 'oys shell --allow'")

      val state = env.get(State.Var).flatMap(State.decode)
      val hook  = state match
        case None if !env.contains(State.Var)                     => faint("not active in this shell, see 'oys shell --init'")
        case Some(s) if s.target.file != oys.pathAsString         => faint("not applied in this shell")
        case Some(s) if s.target.hash != hash || s.target.allowed != allowed
                                                                  => faint("outdated in this shell, re-applied on the next prompt")
        case Some(_) if local.shell.isEmpty                       => faint("nothing to apply")
        case Some(_) if allowed                                   => ok("applied in this shell")
        case _                                                    => faint("not applied in this shell")

      section("Shell", Seq(
        "java"   -> java,
        "gcloud" -> gcloud,
        "env"    -> envs,
        "trust"  -> trust,
        "hook"   -> hook
      ))
    }

    override def execute(local: LocalConfig): Task[String] = {
      def describe = {
        for
          env <- ZIO.attempt(sys.env)
          oys  = File(local.root) / ".oys"
          out <- ZIO.attempt {
                   val header = s"${title(if(local.name.nonEmpty) local.name else File(local.root).name)} ${faint(s"(${oys.pathAsString})")}"
                   Seq(header, modules(local), docker(local), shellSettings(local, oys, env)).mkString("\n\n")
                 }
        yield out
      }

      if(options.describe.value) describe
      else ZIO.fail(new Exception("Please specify an action"))
    }
  }
}
