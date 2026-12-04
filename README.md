# Oys

A command-line tool for managing multiple Git repositories and building Docker images across a project workspace. Built with Scala 3, ZIO, and JGit.

## Configuration

Place a `.oys` file (HOCON) at your project root. Oys searches up the directory tree to find it.

```hocon
name = "my-project"
root = "/path/to/project/root"

modules {
  inclusions = [
    "~/dev/projects/extra-repo"
  ]
  exclusions = [
    "legacy-service"
  ]
}

# Optional: Docker build settings
build {
  image    = "my-image-name"                   # defaults to the module directory name
  registry = "us.gcr.io/oystr-cloud-test"      # where 'oys docker tag/push' send images
}

# Optional: shell settings applied when you cd into the project (see "Shell" below)
shell {
  java   = "24.0.1-graalce"        # sdkman candidate, jenv version, absolute path or java_home -v version
  gcloud = "presto"                # gcloud configuration, exported as CLOUDSDK_ACTIVE_CONFIG_NAME
  env {
    GOOGLE_CLOUD_PROJECT = "oystr-presto-test"
  }
}
```

All keys are optional, so a module can have a `.oys` with only a `shell` or `build` section.

The nearest `.oys` wins: it is not merged with `.oys` files further up, unless it includes one. Includes are
relative to the including file, and a missing include is an error:

```hocon
include "../.oys"                  # everything from the parent: shell, build, modules...
name = "vault"
build { registry = "southamerica-east1-docker.pkg.dev/oystr-presto-test/docker-default" }   # ...overriding what differs
```

Included `modules.inclusions` are resolved against the including project's root, so override `modules` when that
isn't what you want.

## Build

Sources are in `src/`, one file per command (`git.scala`, `docker.scala`, `shell.scala`, ...), with the `//> using`
directives in `src/project.scala` and tests in `src/*.test.scala`.

### Prerequisites

- [Scala CLI](https://scala-cli.virtuslab.org/)
- [GraalVM](https://www.graalvm.org/) (for native binary)

### Install

```bash
./install.sh                     # native binary with version info, installed at ~/bin/oys
OYS_BIN=/usr/local/bin ./install.sh
oys --version                    # oys 8103a83 (feature/shell-env, built 2026-12-04 18:28); '-dirty' for uncommitted changes
```

### Compile, test, IDE

```bash
scala-cli compile src
scala-cli test src
scala-cli setup-ide src          # Metals / IntelliJ
```

### Fat JAR

```bash
scala-cli --power package --assembly src -o oys.jar -f
```

## Commands

### Project

Describe everything the nearest `.oys` sets up and check it against the machine: modules (found/missing), docker image
and registry, java version and the JDK it resolves to, gcloud configuration (account, project), env variables, trust
and whether the shell hook applied it in the current shell.

```bash
oys project --describe
```

### Git

Bulk git operations across all configured modules. A failing repo never stops the others: the table lists every
repo, followed by a summary of the failures (repo, path, git command, exit code and git's output), and the exit code
is 1 when any repo failed.

```bash
# Status of all repos (branch, commit, tag, clean/dirty)
oys git --status

# Full status with date, author and last commit message
oys git --status --full

# Fetch origin and fast-forward master and develop on all repos, without checking anything out:
# the checked out branch is merged with --ff-only, the other one only has its ref moved, so uncommitted
# work is never touched. Shows ff (fast forwarded), _ (up to date), ahead, diverged or x (missing)
oys git --ff

# Fetch all repos
oys git --fetch

# Run an arbitrary git command on all repos (quotes are kept, like in a shell)
oys git --exec "log -1 --format='%h %an'"

# Debug mode
oys git --status --debug
```

### Shell

Changes the shell environment depending on the directory you are in, like sdkman's auto env or direnv.
Add the hook to `~/.zshrc` (after sdkman/jenv init) or `~/.bashrc`:

```bash
eval "$(oys shell --init zsh)"     # or bash
```

In zsh this also installs Tab completion for commands, options (with descriptions), `--init`/`--export` values and,
after `oys docker tag|push`, local image names. It needs `compinit` to run before this line. Options come from the
parser itself; their descriptions are in `src/completion.scala` (a test fails if one is missing).

Before every prompt and on every `cd`, the hook runs `oys shell --export zsh`, which finds the nearest `.oys`
and prints the `export`/`unset` statements for its `shell` section:

- `java` sets `JAVA_HOME` and puts `$JAVA_HOME/bin` first in `PATH`. It is looked up in
  `$SDKMAN_DIR/candidates/java/<version>`, then `$JENV_ROOT/versions/<version>`, then `/usr/libexec/java_home -v <version>`.
- `gcloud` sets `CLOUDSDK_ACTIVE_CONFIG_NAME`, which only affects the current shell
  (unlike `gcloud config configurations activate`, which changes every terminal).
- `env` exports the given variables. Entries here win over the ones derived from `java`/`gcloud`.

The hook also exports `OYS_PROJECT` (`name` from the `.oys`, or its directory name) for your prompt, e.g.
`RPROMPT='${OYS_PROJECT:+[$OYS_PROJECT]}'`.

The nearest `.oys` wins (see includes above). When you leave the project (or enter one with a different `.oys`) the
previous values are restored, so outside a project sdkman/jenv keep working as usual.
Variables you change yourself while inside (e.g. `sdk use java 21`) are left alone when leaving.

A `.oys` can change your `PATH`, so its shell settings are only applied after you trust it:

```bash
oys shell --allow     # trust the nearest .oys (stored with its sha256 in ~/.oys_allowed)
oys shell --deny      # stop trusting it
oys shell --status    # nearest .oys and what is currently applied
```

Only the resolved `shell` section is hashed: editing `build` or `modules` keeps the file trusted, while changing
`shell` (in the file or in one it includes) requires `oys shell --allow` again.

### Docker

Build, tag and push the Docker image of a module. Run from the module directory; `build` needs a `build/Dockerfile`.

```bash
oys docker build                        # same as the original 'oys docker --build'
oys docker tag                          # tag the image 'build' produced as <registry>/<image>:<tag>
oys docker push                         # tag, then push it
oys docker push --tag v1.2.0            # tag/push <image>:v1.2.0, where <image> is this module's image
oys docker push presto-api:v1.2.0       # tag/push a specific local image instead
oys docker push --registry eu.gcr.io/x  # override build.registry
oys docker push --dry-run               # print the docker commands without running them
oys docker push --debug
```

`tag` and `push` check that the local image exists before doing anything.

**Registry:** `build.registry` from the nearest `.oys`, so every module under a project shares its registry.
This replaces shell helpers like `docker tag $1 us.gcr.io/oystr-cloud-test/$1` / `docker push ...`.

**Image naming:** `build.image` from the nearest `.oys`, falling back to the directory name.

**Tagging:**

| Branch | Tag |
|---|---|
| `release/v1.2.0` | `v1.2.0` |
| `hotfix/v1.2.1` | `v1.2.1` |
| Any other branch | `<version>-<branch>-<hash>` (e.g., `1.0.0-develop-a1b2c3`) |

On non-release/hotfix branches, the version is read from the nearest `build.sbt`, searching up to the project root
(so sbt multi-module builds work). Use `--tag` to set the tag yourself.
