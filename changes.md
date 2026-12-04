# Changes

 - [Leandro] New `oys shell` command that changes the shell environment per directory, like sdkman's auto env or direnv.
   `eval "$(oys shell --init zsh)"` (or `bash`) installs a prompt/cd hook that applies the `shell` section of the nearest
   `.oys`: `java` (sdkman, jenv or java_home lookup, sets `JAVA_HOME` and `PATH`), `gcloud` (`CLOUDSDK_ACTIVE_CONFIG_NAME`)
   and arbitrary `env` variables. Previous values are restored when leaving the project, and a `.oys` must be trusted with
   `oys shell --allow` before it can change the shell. Also `--deny` and `--status`.
 - [Leandro] `shell` runs in any directory; the other commands still require a `.oys`. All `.oys` keys are now optional
   and a missing `~/.oysconfig` is no longer an error.
 - [Leandro] Compiles with `-Wconf:msg=match may not be exhaustive:e`.
