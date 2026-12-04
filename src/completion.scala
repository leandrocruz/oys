import zio.*
import zio.Console.*
import io.AnsiColor._

/**
 * zsh completion for oys, generated from the same mainargs definitions the parser uses, so options can't drift.
 * Installed by 'oys shell --init zsh'.
 */
object completion {

  import mainargs.*
  import project.ProjectOptions
  import git.GitOptions
  import docker.DockerOptions
  import shell.ShellOptions

  case class Opt (
    name : String,
    doc  : String,
    flag : Boolean
  )

  /**
   * Descriptions by 'command.option'. mainargs 0.5 drops @arg(doc = ...) on Scala 3, so they live here;
   * CompletionSpec fails when an option has none
   */
  val docs = Map(
    "project.describe" -> "modules, docker, java, gcloud, env and hook status",
    "git.status"       -> "branch, commit, tag and clean/dirty of each repo",
    "git.full"         -> "with --status: also date, author and message of the last commit",
    "git.ff"           -> "fetch origin and fast forward master and develop, without checkouts",
    "git.fetch"        -> "git fetch on every repo",
    "git.debug"        -> "print every git command and its output",
    "git.exec"         -> "run git <args> on every repo",
    "shell.init"       -> "print the prompt hook (add eval to ~/.zshrc)",
    "shell.export"     -> "print export/unset for the current directory (used by the hook)",
    "shell.allow"      -> "trust the shell section of the nearest .oys",
    "shell.deny"       -> "stop trusting the nearest .oys",
    "shell.status"     -> "nearest .oys and what is applied",
    "docker.debug"     -> "print docker commands before running them",
    "docker.dry-run"   -> "print the docker commands without running them",
    "docker.registry"  -> "registry instead of build.registry",
    "docker.tag"       -> "tag for this module's image, e.g. v0.0.1"
  )

  def optionsOf[T](command: String, parser: ParserForClass[T]): Seq[Opt] = {
    parser.main.argSigs0.flatMap { sig =>
      sig.name.map(name => Opt(name, docs.getOrElse(s"$command.$name", sig.doc.getOrElse("")), sig.reader.isFlag))
    }
  }

  /** Every option of every command, the ones completion offers */
  def all: Map[String, Seq[Opt]] = Map(
    "project" -> optionsOf("project", ParserForClass[ProjectOptions]),
    "git"     -> optionsOf("git"    , ParserForClass[GitOptions]),
    "shell"   -> optionsOf("shell"  , ParserForClass[ShellOptions]),
    "docker"  -> dockerOptions
  )

  val commands = Seq(
    "project"   -> "describe what the nearest .oys sets up",
    "git"       -> "git operations on every module",
    "docker"    -> "build, tag and push the module image",
    "shell"     -> "prompt hook, trust and status",
    "--version" -> "commit and build date of this binary",
    "--help"    -> "usage"
  )

  val dockerActions = Seq(
    "build" -> "build build/Dockerfile",
    "tag"   -> "tag the image for the registry",
    "push"  -> "tag and push the image"
  )

  /** Completers for option values, by option name. The others take free text */
  private val values = Map(
    "init"     -> "shell:(zsh bash)",
    "export"   -> "shell:(zsh bash)",
    "exec"     -> "git arguments: ",
    "tag"      -> "tag: ",
    "registry" -> "registry: "
  )

  // the description goes inside '[...]' of a single quoted _arguments spec
  private def escape(doc: String): String = {
    doc.replace("\\", "\\\\").replace("[", "\\[").replace("]", "\\]").replace(":", "\\:").replace("'", "'\\''")
  }

  private def spec(opt: Opt): String = {
    val head = s"--${opt.name}[${escape(opt.doc)}]"
    if(opt.flag) s"'$head'"
    else         s"'$head:${values.getOrElse(opt.name, s"${opt.name}: ")}'"
  }

  private def describeList(name: String, entries: Seq[(String, String)]): String = {
    entries.map { case (value, doc) => s"'${value}:${escape(doc).replace("\\:", "")}'" }.mkString(s"local -a $name; $name=(", " ", ")")
  }

  private def arguments(indent: Int, opts: Seq[Opt], extra: String*): String = {
    val pad = " " * indent
    (opts.map(spec) ++ extra).mkString(s"_arguments -s \\\n$pad", s" \\\n$pad", "")
  }

  // the image right after 'docker tag|push' is what '--ref' holds, and '--build' is the old spelling of 'docker build'
  private lazy val dockerOptions = optionsOf("docker", ParserForClass[DockerOptions]).filterNot(o => o.name == "ref" || o.name == "build")

  def zsh: String = s"""
    |_oys_images() {
    |  local -a images
    |  images=($${(f)"$$(docker images --format '{{.Repository}}:{{.Tag}}' 2>/dev/null | grep -v '<none>')"})
    |  compadd -a images
    |}
    |
    |_oys() {
    |  if (( CURRENT == 2 )); then
    |    ${describeList("commands", commands)}
    |    _describe -t commands 'oys command' commands
    |    return
    |  fi
    |
    |  local command=$$words[2]
    |  shift words; (( CURRENT-- ))
    |
    |  case $$command in
    |    project)
    |      ${arguments(8, all("project"))} ;;
    |    git)
    |      ${arguments(8, all("git"))} ;;
    |    shell)
    |      ${arguments(8, all("shell"))} ;;
    |    docker)
    |      if (( CURRENT == 2 )); then
    |        ${describeList("actions", dockerActions)}
    |        _describe -t actions 'docker action' actions
    |      else
    |        shift words; (( CURRENT-- ))
    |        ${arguments(10, dockerOptions, "'1::image:_oys_images'")}
    |      fi ;;
    |  esac
    |}
    |
    |compdef _oys oys
    |""".stripMargin
}
