import completion.*
import better.files.*
import scala.sys.process.*

class CompletionSpec extends munit.FunSuite {

  test("every option of every command has a description") {
    val missing = for
      (command, opts) <- all.toSeq
      opt             <- opts
      if opt.doc.isEmpty
    yield s"$command.${opt.name}"
    assertEquals(missing, Seq.empty, "add them to completion.docs")
  }

  test("every option is offered, with its description") {
    val script = zsh
    for (command, opts) <- all; opt <- opts do
      assert(script.contains(s"'--${opt.name}["), s"$command --${opt.name} is missing")
    assert(script.contains("compdef _oys oys"))
  }

  test("the generated script is valid zsh") {
    val file = File.newTemporaryFile(suffix = ".zsh")
    file.overwrite(shell.Hooks.zsh + shell.Hooks.zshCompletion)
    assertEquals(Seq("zsh", "-n", file.pathAsString).!, 0)
    file.delete()
  }
}
