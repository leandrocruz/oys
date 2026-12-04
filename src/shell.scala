import zio.*
import zio.Console.*
import io.AnsiColor._

object shell {

  import domain.*
  import cfg.*
  import mainargs.*
  import better.files.*
  import File.*
  import java.util.Base64
  import java.security.MessageDigest
  import java.nio.charset.StandardCharsets.UTF_8
  import scala.util.Try

  @main("shell options")
  case class ShellOptions (
    @arg(doc = "print the prompt hook for 'zsh' or 'bash'. Add 'eval \"$(oys shell --init zsh)\"' to ~/.zshrc")
    init     : Option[String],

    @arg(doc = "print the export/unset statements for the current directory (called by the hook)")
    `export` : Option[String],

    @arg(doc = "trust the nearest .oys so its shell settings are applied")
    allow    : Flag,

    @arg(doc = "stop trusting the nearest .oys")
    deny     : Flag,

    @arg(doc = "show the nearest .oys and the settings currently applied")
    status   : Flag
  )

  enum Op {
    case Export(key: String, value: String)
    case Unset (key: String)
  }

  /** The .oys found for the current directory. The hash makes edits (and allow/deny) trigger a re-apply */
  case class Target (
    file    : String,
    hash    : String,
    allowed : Boolean,
    project : String = ""
  )

  /** A variable set by oys and the value it had before, so it can be restored */
  case class Applied (
    value    : String,
    original : Option[String]
  )

  /** What we want the shell to look like for a given .oys */
  case class Desired (
    path : Option[String]      = None,
    vars : Map[String, String] = Map.empty
  )

  /** What oys changed in the shell. Kept in OYS_STATE, the only memory a hook has between prompts */
  case class State (
    target : Target,
    path   : Option[String],
    vars   : Map[String, Applied]
  )

  object State {

    val Var = "OYS_STATE"

    // url-safe base64 never contains ':', '!' or anything the shell cares about
    private val encoder = Base64.getUrlEncoder.withoutPadding
    private val decoder = Base64.getUrlDecoder
    private val NoValue = "!"

    private def enc(str: String): String = encoder.encodeToString(str.getBytes(UTF_8))
    private def dec(str: String): String = new String(decoder.decode(str), UTF_8)

    def encode(state: State): String = {
      val target = Seq("t", enc(state.target.file), state.target.hash, state.target.allowed.toString, enc(state.target.project)).mkString(":")
      val path   = state.path.map(entry => s"p:${enc(entry)}")
      val vars   = state.vars.toSeq.sortBy(_._1).map {
        case (key, Applied(value, original)) => Seq("v", enc(key), enc(value), original.map(enc).getOrElse(NoValue)).mkString(":")
      }
      enc((Seq(target) ++ path ++ vars).mkString("\n"))
    }

    def decode(str: String): Option[State] = Try {
      val lines  = dec(str).split("\n").toSeq.map(_.split(":", -1).toSeq)
      val target = lines.collectFirst {
        case Seq("t", file, hash, allowed, project) => Target(dec(file), hash, allowed.toBoolean, dec(project))
        case Seq("t", file, hash, allowed)          => Target(dec(file), hash, allowed.toBoolean) // written by older versions
      }.get
      val path   = lines.collectFirst { case Seq("p", entry)               => dec(entry) }
      val vars   = lines.collect      { case Seq("v", key, value, original) =>
        dec(key) -> Applied(dec(value), if(original == NoValue) None else Some(dec(original)))
      }
      State(target, path, vars.toMap)
    }.toOption
  }

  /** Pure part of the hook: given the environment, what was applied and what is wanted, which statements to emit */
  object Plan {

    def removeEntry(path: String, entry: String): String = {
      val entries = path.split(":", -1).toSeq
      entries.indexOf(entry) match
        case -1  => path
        case idx => entries.patch(idx, Nil, 1).mkString(":")
    }

    /** Undo what oys applied. Variables the user changed since (e.g. 'sdk use java ...') are left alone */
    def revert(env: Map[String, String], state: State): (Map[String, String], Seq[Op]) = {
      val (reverted, ops) = state.vars.toSeq.sortBy(_._1).foldLeft((env, Seq.empty[Op])) {
        case ((env, ops), (key, Applied(value, original))) if env.get(key).contains(value) =>
          original match
            case Some(previous) => (env + (key -> previous), ops :+ Op.Export(key, previous))
            case None           => (env - key              , ops :+ Op.Unset(key))
        case (acc, _) => acc
      }

      val path = for
        entry   <- state.path
        current <- reverted.get("PATH")
        updated  = removeEntry(current, entry)
        if updated != current
      yield updated

      path match
        case Some(updated) => (reverted + ("PATH" -> updated), ops :+ Op.Export("PATH", updated))
        case None          => (reverted, ops)
    }

    def apply(env: Map[String, String], target: Target, desired: Desired): (Seq[Op], State) = {
      val vars    = desired.vars.toSeq.sortBy(_._1)
      val exports = vars.collect { case (key, value) if !env.get(key).contains(value) => Op.Export(key, value) }
      val path    = desired.path.map(entry => Op.Export("PATH", env.get("PATH").fold(entry)(current => s"$entry:$current")))
      val applied = vars.map { case (key, value) => key -> Applied(value, env.get(key)) }.toMap
      (exports ++ path, State(target, desired.path, applied))
    }

    def transition(env: Map[String, String], current: Option[State], next: Option[(Target, Desired)]): Seq[Op] = {
      val (base, reverted) = current.map(revert(env, _)).getOrElse((env, Seq.empty))
      next match
        case None =>
          reverted ++ current.map(_ => Op.Unset(State.Var))
        case Some((target, desired)) =>
          val (applied, state) = apply(base, target, desired)
          reverted ++ applied :+ Op.Export(State.Var, State.encode(state))
    }

    def quote(value: String): String = "'" + value.replace("'", "'\\''") + "'"

    def render(ops: Seq[Op]): String = ops.map {
      case Op.Export(key, value) => s"export $key=${quote(value)}"
      case Op.Unset (key)        => s"unset $key"
    }.mkString("\n")
  }

  object Hooks {

    val zsh = """
      |_oys_hook() {
      |  trap -- '' SIGINT
      |  eval "$(command oys shell --export zsh)"
      |  trap - SIGINT
      |}
      |typeset -ag precmd_functions
      |if (( ! ${precmd_functions[(I)_oys_hook]} )); then
      |  precmd_functions=(_oys_hook $precmd_functions)
      |fi
      |typeset -ag chpwd_functions
      |if (( ! ${chpwd_functions[(I)_oys_hook]} )); then
      |  chpwd_functions=(_oys_hook $chpwd_functions)
      |fi
      |""".stripMargin

    val bash = """
      |_oys_hook() {
      |  local previous_exit_status=$?
      |  trap -- '' SIGINT
      |  eval "$(command oys shell --export bash)"
      |  trap - SIGINT
      |  return $previous_exit_status
      |}
      |if [[ ";${PROMPT_COMMAND[*]:-};" != *";_oys_hook;"* ]]; then
      |  PROMPT_COMMAND="_oys_hook${PROMPT_COMMAND:+;$PROMPT_COMMAND}"
      |fi
      |""".stripMargin

    /** Only when compinit already ran (compdef exists): otherwise registering would fail at every shell start */
    def zshCompletion: String = s"\nif (( $$+functions[compdef] )); then\n${completion.zsh}\nfi\n"

    def forShell(name: String): Task[String] = name match
      case "zsh"  => ZIO.succeed(zsh + zshCompletion)
      case "bash" => ZIO.succeed(bash)
      case other  => ZIO.fail(new Exception(s"Unsupported shell '$other'. Use 'zsh' or 'bash'"))
  }

  /** .oys files that may change the shell. Like 'direnv allow': a cloned repo must not be able to change PATH by itself */
  object Trust {

    def file: File = home / ".oys_allowed"

    private def sha256(bytes: Array[Byte]): String = MessageDigest.getInstance("SHA-256").digest(bytes).map("%02x".format(_)).mkString

    /**
     * Only the resolved 'shell' section is trusted, so editing modules or build doesn't require 'oys shell --allow' again,
     * while a change in an included file's shell section does. A file that doesn't parse falls back to its raw bytes
     */
    def hashOf(oys: File, parsed: Try[com.typesafe.config.Config]): String = {
      parsed.map(config => sha256(cfg.Hocon.shellSection(config).getBytes(UTF_8))).getOrElse(sha256(oys.byteArray))
    }

    def hashOf(oys: File): String = hashOf(oys, Try(cfg.Hocon.parse(oys)))

    def entries: Map[String, String] = {
      if(!file.exists) Map.empty
      else file.lines.toSeq.flatMap { line =>
        line.split(" ", 2) match
          case Array(hash, path) => Some(path -> hash)
          case _                 => None
      }.toMap
    }

    def save(entries: Map[String, String]): Unit = {
      file.overwrite(entries.toSeq.sortBy(_._1).map { case (path, hash) => s"$hash $path\n" }.mkString)
    }

    /**
     * Older versions stored the hash of the whole file. That still counts while the file is unchanged (it is exactly
     * what was approved), so upgrading doesn't require allowing every .oys again
     */
    def isAllowed(oys: File, hash: String, trusted: Map[String, String] = entries): Boolean = {
      trusted.get(oys.pathAsString).exists(stored => stored == hash || stored == sha256(oys.byteArray))
    }

    def allow(oys: File): Unit = save(entries + (oys.pathAsString -> hashOf(oys)))
    def deny (oys: File): Unit = save(entries - oys.pathAsString)
  }

  object Resolve {

    private val ValidKey = "[A-Za-z_][A-Za-z0-9_]*".r
    val ProjectVar = "OYS_PROJECT"

    private val Reserved = Set("PATH", State.Var, ProjectVar)

    /** JAVA_HOME from an absolute path, an sdkman candidate, a jenv version or, on macOS, java_home -v */
    def javaHome(version: String, env: Map[String, String]): Either[String, String] = {

      def isJdk(dir: File): Boolean = (dir / "bin" / "java").isRegularFile

      val sdkman = env.get("SDKMAN_DIR").map(File(_)).getOrElse(home / ".sdkman") / "candidates" / "java" / version
      val jenv   = env.get("JENV_ROOT") .map(File(_)).getOrElse(home / ".jenv")   / "versions"   / version

      def explicit = {
        if     (version.startsWith("/"))  Some(File(version))
        else if(version.startsWith("~/")) Some(home / version.drop(2))
        else                              None
      }

      def macos = Try {
        val process = new ProcessBuilder("/usr/libexec/java_home", "-v", version).redirectErrorStream(false).start()
        val output  = new String(process.getInputStream.readAllBytes(), UTF_8).trim
        if(process.waitFor() == 0 && output.nonEmpty) Some(File(output)) else None
      }.toOption.flatten

      explicit.orElse(Seq(sdkman, jenv).find(isJdk)).orElse(macos) match
        case Some(dir) if isJdk(dir) => Right(dir.pathAsString)
        case _                       => Left(s"java '$version' not found (looked in $sdkman, $jenv and java_home)")
    }

    private def gcloudFile(name: String, env: Map[String, String]): File = {
      env.get("CLOUDSDK_CONFIG").map(File(_)).getOrElse(home / ".config" / "gcloud") / "configurations" / s"config_$name"
    }

    def gcloudConfig(name: String, env: Map[String, String]): Either[String, String] = {
      if(gcloudFile(name, env).isRegularFile) Right(name)
      else                                    Left(s"gcloud configuration '$name' not found (see 'gcloud config configurations list')")
    }

    /** account/project/region... from the configuration file, an ini file with 'key = value' lines */
    def gcloudDetails(name: String, env: Map[String, String]): Seq[(String, String)] = {
      val wanted = Seq("account", "project", "region", "zone")
      val values = Try(gcloudFile(name, env).lines.toSeq).getOrElse(Seq.empty).flatMap { line =>
        line.split("=", 2).map(_.trim) match
          case Array(key, value) if wanted.contains(key) => Some(key -> value)
          case _                                         => None
      }.toMap
      wanted.flatMap(key => values.get(key).map(key -> _))
    }

    /** Explicit env entries win over the ones derived from java/gcloud */
    def desired(config: ShellConfig, env: Map[String, String]): (Desired, Seq[String]) = {

      val java   = config.java  .map(javaHome    (_, env))
      val gcloud = config.gcloud.map(gcloudConfig(_, env))

      val (vars, invalid) = config.env.getOrElse(Map.empty).partition { case (key, _) =>
        ValidKey.matches(key) && !Reserved.contains(key)
      }

      val derived = Map.empty[String, String]
        ++ java  .flatMap(_.toOption).map("JAVA_HOME"                   -> _)
        ++ gcloud.flatMap(_.toOption).map("CLOUDSDK_ACTIVE_CONFIG_NAME" -> _)

      val warnings = Seq(java, gcloud).flatten.flatMap(_.left.toOption) ++
        invalid.keys.toSeq.sorted.map(key => s"ignoring env '$key': not a valid name or managed by oys")

      val desired = Desired(
        path = java.flatMap(_.toOption).map(home => s"$home/bin"),
        vars = derived ++ vars
      )

      (desired, warnings)
    }
  }

  case class ShellCommand(options: ShellOptions, loader: ConfigLoader) {

    private def warn(message: String): UIO[Unit] = printLineError(s"oys: $message").orDie

    private def target: Task[Option[(File, Target)]] = {
      for
        found   <- loader.find
        trusted <- ZIO.attempt(Trust.entries)
        result  <- ZIO.foreach(found) { file =>
                     ZIO.attempt {
                       // parsed once: this runs on every prompt
                       val parsed  = Try(cfg.Hocon.parse(file))
                       val path    = file.pathAsString
                       val hash    = Trust.hashOf(file, parsed)
                       val project = parsed.map(cfg.Hocon.projectName(file, _)).getOrElse(file.parent.name)
                       (file, Target(path, hash, Trust.isAllowed(file, hash, trusted), project))
                     }
                   }
      yield result
    }

    /** OYS_PROJECT is always exported, even for untrusted files: it is only a name, for the prompt */
    private def desiredFor(file: File, target: Target, env: Map[String, String]): UIO[Desired] = {

      def withProject(desired: Desired) = desired.copy(vars = desired.vars + (Resolve.ProjectVar -> target.project))

      loader.parse(file).either.flatMap {
        case Left(error) =>
          warn(s"invalid ${target.file}: ${Option(error.getMessage).getOrElse(error.toString).linesIterator.nextOption().getOrElse("")}").as(Desired())
        case Right(local) =>
          local.shell match
            case None                       => ZIO.succeed(Desired())
            case Some(_) if !target.allowed => warn(s"${target.file} has shell settings but is not allowed. Run 'oys shell --allow' to apply them").as(Desired())
            case Some(config)               =>
              val (desired, warnings) = Resolve.desired(config, env)
              ZIO.foreachDiscard(warnings)(warn).as(desired)
      }.map(withProject)
    }

    private def exportFor(shellName: String): Task[String] = {
      for
        _       <- Hooks.forShell(shellName)
        env     <- ZIO.attempt(sys.env)
        current  = env.get(State.Var).flatMap(State.decode)
        found   <- target
        script  <- if(current.map(_.target) == found.map(_._2)) ZIO.succeed("") // nothing changed, the common case
                   else
                     for
                       next <- ZIO.foreach(found) { case (file, t) => desiredFor(file, t, env).map(t -> _) }
                     yield Plan.render(Plan.transition(env, current, next))
      yield script
    }

    private def trust(fn: File => Unit, verb: String): Task[String] = {
      for
        found <- loader.find
        file  <- ZIO.fromOption(found).orElseFail(new Exception("No .oys found in this directory or its parents"))
        _     <- ZIO.attempt(fn(file))
      yield s"$verb ${file.pathAsString}"
    }

    private def status: Task[String] = {
      for
        found   <- target
        current <- ZIO.attempt(sys.env.get(State.Var).flatMap(State.decode))
      yield {
        val nearest = found match
          case None         => "none"
          case Some((_, t)) => s"${t.file} ${if(t.allowed) s"${GREEN}allowed${RESET}" else s"${RED}not allowed${RESET}"}"
        val applied = current.toSeq.flatMap { state =>
          state.vars.toSeq.sortBy(_._1).map { case (key, a) => s"  $key = ${a.value}" } ++
          state.path.map(entry => s"  PATH += $entry")
        }
        val hook = if(sys.env.contains(State.Var) || found.isEmpty) "" else s"\n${YELLOW}hook not active? add 'eval \"$$(oys shell --init zsh)\"' to ~/.zshrc${RESET}"
        s"""${BOLD}nearest .oys${RESET} : $nearest
           |${BOLD}applied${RESET}      : ${if(applied.isEmpty) "nothing" else ""}
           |${applied.mkString("\n")}$hook""".stripMargin.trim
      }
    }

    def run: Task[String] = {
      options match
        case o if o.init.isDefined     => Hooks.forShell(o.init.get)
        case o if o.`export`.isDefined =>
          // never break the prompt: report the problem and leave the shell as it is
          exportFor(o.`export`.get).catchAll(error => warn(Option(error.getMessage).getOrElse(error.toString)).as(""))
        case o if o.allow.value        => trust(Trust.allow, "allowed")
        case o if o.deny.value         => trust(Trust.deny , "denied")
        case o if o.status.value       => status
        case _                         => ZIO.fail(new Exception("Please specify an action: --init, --export, --allow, --deny or --status"))
    }
  }
}
