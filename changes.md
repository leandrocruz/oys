# Changes

 - [Leandro] New `oys shell` command that changes the shell environment per directory, like sdkman's auto env or direnv.
   `eval "$(oys shell --init zsh)"` (or `bash`) installs a prompt/cd hook that applies the `shell` section of the nearest
   `.oys`: `java` (sdkman, jenv or java_home lookup, sets `JAVA_HOME` and `PATH`), `gcloud` (`CLOUDSDK_ACTIVE_CONFIG_NAME`)
   and arbitrary `env` variables. Previous values are restored when leaving the project, and a `.oys` must be trusted with
   `oys shell --allow` before it can change the shell. Also `--deny` and `--status`.
 - [Leandro] `shell` runs in any directory; the other commands still require a `.oys`. All `.oys` keys are now optional
   and a missing `~/.oysconfig` is no longer an error.
 - [Leandro] New `oys docker tag` and `oys docker push` (push tags first) that send the module image to `build.registry`
   from the nearest `.oys`, replacing per-registry shell helpers. Accept an explicit image (`oys docker push presto-api:v1`),
   `--tag` to tag/push this module's image with a given tag (`oys docker push --tag v0.0.1`), `--registry` to override and
   `--dry-run`. The version for the derived tag is read from the nearest `build.sbt` up to the project root. `oys docker build` is an alias for `oys docker --build`, which still works.
   Docker now runs attached to the terminal, so build/push progress is visible.
 - [Leandro] `oys project --describe` now shows the whole project setup: modules, docker image/registry, java (and the JDK
   it resolves to), gcloud configuration (account/project), env variables, trust and shell hook status, with problems in red.
 - [Leandro] Errors are printed as a single red message with exit code 1 instead of a ZIO fiber stack trace.
 - [Leandro] ZIO 2.0.13 -> 2.1.27 and zio-config 4.0.0-RC16 -> 4.0.8 (4.1.x requires Scala 3.9).
 - [Leandro] `oys git --ff` no longer checks out branches: it fetches origin, merges the checked out branch with
   `--ff-only` and moves the other one's ref only when it is a fast forward, so uncommitted work is never touched.
   Reports `ff`, `_`, `ahead`, `diverged` or `x`.
 - [Leandro] zsh Tab completion, installed by `oys shell --init zsh` (when `compinit` already ran): commands, options with
   descriptions, `--init`/`--export` values and local docker images after `oys docker tag|push`. Options are generated
   from the parser definitions, so they can't drift.
 - [Leandro] Git operations (`--status`, `--fetch`, `--exec`, `--ff`) run every repo even when some fail. The table lists
   all repos with failures in red, followed by a summary per failed repo: path, git command, exit code and git's output.
   Exit code 1 when any repo failed. Single command failures also name the directory, command and git's first error line.
 - [Leandro] `oys git --exec` (and every git/docker command) keeps quoted arguments together, like a shell.
 - [Leandro] `.oys` files can `include "../.oys"` (exact file, relative to the including one; missing includes are errors).
 - [Leandro] Trust covers only the resolved `shell` section, so editing `build`/`modules` no longer needs `oys shell --allow`.
   Entries stored by older versions keep working while the file is unchanged.
 - [Leandro] The hook exports `OYS_PROJECT` for prompts.
 - [Leandro] `oys docker tag/push` check that the local image exists first.
 - [Leandro] Fixed `.oys` files without a `shell` section being reported as having unapproved shell settings.
 - [Leandro] `oys --version` and `./install.sh`, which builds the native binary with commit/branch/date and installs it.
   `oys` alone prints the usage.
 - [Leandro] Sources split into `src/` (one file per command); build with `scala-cli ... src`. Removed the unused
   `~/.oysconfig` (`quiet`), the commented out test and the deprecated syntax warnings. Command line parsing, includes,
   trust and `--ff` (against real git repositories) are now tested.
 - [Leandro] Compiles with `-Wconf:msg=match may not be exhaustive:e`.
