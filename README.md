# Oys

A command-line tool for managing multiple Git repositories and building Docker images across a project workspace. Built with Scala 3, ZIO, and JGit.

## Configuration

Oys uses two configuration files in HOCON format:

### Global config (`~/.oysconfig`)

```hocon
quiet = false
```

### Project config (`.oys`)

Place a `.oys` file at your project root. Oys searches up the directory tree to find it.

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

## Build

### Prerequisites

- [Scala CLI](https://scala-cli.virtuslab.org/)
- [GraalVM](https://www.graalvm.org/) (for native binary)

### Compile (JVM)

```bash
scala-cli compile oys.scala
```

### Test

```bash
scala-cli test oys.scala oys.test.scala
```

### Fat JAR

```bash
scala-cli --power package --assembly oys.scala -f
```

### Native binary

```bash
scala-cli --power package oys.scala -o oys -f --native-image -- --no-fallback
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

Bulk git operations across all configured modules.

```bash
# Status of all repos (branch, commit, tag, clean/dirty)
oys git --status

# Full status with date, author and last commit message
oys git --status --full

# Fast-forward master and develop branches on all repos
oys git --ff

# Fetch all repos
oys git --fetch

# Run an arbitrary git command on all repos
oys git --exec "log --oneline -5"

# Debug mode
oys git --status --debug
```

### Shell

Changes the shell environment depending on the directory you are in, like sdkman's auto env or direnv.
Add the hook to `~/.zshrc` (after sdkman/jenv init) or `~/.bashrc`:

```bash
eval "$(oys shell --init zsh)"     # or bash
```

Before every prompt and on every `cd`, the hook runs `oys shell --export zsh`, which finds the nearest `.oys`
and prints the `export`/`unset` statements for its `shell` section:

- `java` sets `JAVA_HOME` and puts `$JAVA_HOME/bin` first in `PATH`. It is looked up in
  `$SDKMAN_DIR/candidates/java/<version>`, then `$JENV_ROOT/versions/<version>`, then `/usr/libexec/java_home -v <version>`.
- `gcloud` sets `CLOUDSDK_ACTIVE_CONFIG_NAME`, which only affects the current shell
  (unlike `gcloud config configurations activate`, which changes every terminal).
- `env` exports the given variables. Entries here win over the ones derived from `java`/`gcloud`.

The nearest `.oys` wins: settings are not merged with `.oys` files further up. When you leave the project (or enter
one with a different `.oys`) the previous values are restored, so outside a project sdkman/jenv keep working as usual.
Variables you change yourself while inside (e.g. `sdk use java 21`) are left alone when leaving.

A `.oys` can change your `PATH`, so its shell settings are only applied after you trust it:

```bash
oys shell --allow     # trust the nearest .oys (stored with its sha256 in ~/.oys_allowed)
oys shell --deny      # stop trusting it
oys shell --status    # nearest .oys and what is currently applied
```

Editing a `.oys` changes its hash, so it must be allowed again.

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
