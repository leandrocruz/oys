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

  def optionsOf[T](parser: ParserForClass[T]): Seq[Opt] = {
    parser.main.argSigs0.flatMap { sig =>
      sig.name.map(name => Opt(name, sig.doc.getOrElse(""), sig.reader.isFlag))
    }
  }

  val commands = Seq(
    "project" -> "describe what the nearest .oys sets up",
    "git"     -> "git operations on every module",
    "docker"  -> "build, tag and push the module image",
    "shell"   -> "prompt hook, trust and status",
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

  private def arguments(opts: Seq[Opt], extra: String*): String = {
    (opts.map(spec) ++ extra).mkString("_arguments -s \\\n        ", " \\\n        ", "")
  }

  // the image right after 'docker tag|push' is what '--ref' holds, and '--build' is the old spelling of 'docker build'
  private val dockerOptions = optionsOf(ParserForClass[DockerOptions]).filterNot(o => o.name == "ref" || o.name == "build")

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
    |      ${arguments(optionsOf(ParserForClass[ProjectOptions]))} ;;
    |    git)
    |      ${arguments(optionsOf(ParserForClass[GitOptions]))} ;;
    |    shell)
    |      ${arguments(optionsOf(ParserForClass[ShellOptions]))} ;;
    |    docker)
    |      if (( CURRENT == 2 )); then
    |        ${describeList("actions", dockerActions)}
    |        _describe -t actions 'docker action' actions
    |      else
    |        shift words; (( CURRENT-- ))
    |        ${arguments(dockerOptions, "'1::image:_oys_images'")}
    |      fi ;;
    |  esac
    |}
    |
    |compdef _oys oys
    |""".stripMargin
}
