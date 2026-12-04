# Oys commands

Every command except `shell` needs a `.oys` in the current directory or one of its parents.
On error every command prints a single red message and exits with code 1.

| Command | What it does |
|---|---|
| `oys` / `oys --help` | Usage |
| `oys --version` | Commit, branch and build date of the binary (set by `./install.sh`) |

## `oys project`

| Command | What it does |
|---|---|
| `oys project --describe` | Everything the nearest `.oys` sets up, checked against the machine: included/excluded modules (found or missing), docker image and registry, java version and the JDK it resolves to, gcloud configuration with its account and project, env variables, whether the `.oys` is allowed and whether the shell hook has applied it in the current shell. Problems are shown in red |

## `oys git`

Runs on every module of the project (directories under the root + `modules.inclusions` − `modules.exclusions`), in parallel.

A failing repo never stops the others: the table lists every repo (failures in red), followed by a summary of each
failed repo with its path, the git command, the exit code and git's own output. The exit code is 1 when any repo failed.

| Command | What it does |
|---|---|
| `oys git --status` | Commit, clean/dirty, branch, latest tag and name of each repo |
| `oys git --status --full` | Also date, author and message of the last commit |
| `oys git --ff` | Fetches `origin` and fast-forwards `master` and `develop` without checking anything out: the checked out branch is merged with `--ff-only`, the other only has its ref moved, so uncommitted work is never touched. Reports `ff`, `_` (up to date), `ahead`, `diverged` or `x` (missing) |
| `oys git --fetch` | Same as `--exec fetch` |
| `oys git --exec "<cmd>"` | Runs `git <cmd>` in every repo. Quotes work as in a shell: `--exec "log -1 --format='%h %an'"` |
| `--debug` | Prints each command and its output |

## `oys docker`

Run it from a module's directory. The image name comes from `build.image` (default: the directory name) and the
registry from `build.registry`, both in the nearest `.oys`.

| Command | What it does |
|---|---|
| `oys docker build` (or `--build`) | `docker build` of `build/Dockerfile` |
| `oys docker tag` | Tags `<image>:<tag>` as `<registry>/<image>:<tag>` |
| `oys docker push` | Tags, then pushes |

Options for `tag` and `push`:

| Option | Effect |
|---|---|
| *(none)* | Tag from the branch: `release/vX` or `hotfix/vX` → `vX`, otherwise `<version>-<branch>-<hash>`, with the version read from the nearest `build.sbt` up to the project root |
| `--tag v0.0.1` | Uses this module's image with that tag |
| `<image:tag>` right after the action | Tags/pushes that exact local image, e.g. `oys docker push presto-api:v1` |
| `--registry <url>` | Overrides `build.registry` |
| `--dry-run` | Prints the docker commands without running them |
| `--debug` | Prints each command before running it |

`tag` and `push` check that the local image exists before doing anything.

## `oys shell`

Works in any directory.

| Command | What it does |
|---|---|
| `oys shell --init zsh\|bash` | Prints the hook. Add `eval "$(oys shell --init zsh)"` to `~/.zshrc`, after sdkman/jenv init and `compinit`. In zsh it also installs Tab completion for commands, options, `--init`/`--export` values and local docker images |
| `oys shell --export zsh\|bash` | Called by the hook before every prompt and on every `cd`. Applies the `shell` section of the nearest `.oys`, or restores the previous values when you leave the project |
| `oys shell --allow` | Trusts the nearest `.oys` (stored with the hash of its resolved `shell` section in `~/.oys_allowed`). Needed again only when `shell` changes, in the file or in one it includes |
| `oys shell --deny` | Stops trusting it |
| `oys shell --status` | Nearest `.oys`, whether it's allowed, and what is currently applied |

The `shell` section accepts:

- `java`: sets `JAVA_HOME` and puts its `bin` first in `PATH`. Looked up in sdkman, then jenv, then `java_home -v`, or given as an absolute path.
- `gcloud`: sets `CLOUDSDK_ACTIVE_CONFIG_NAME`, which affects only the current shell.
- `env { ... }`: any other variables. These win over the ones derived from `java`/`gcloud`.

The hook also exports `OYS_PROJECT` (`name`, or the directory name) for your prompt, e.g. `RPROMPT='${OYS_PROJECT:+[$OYS_PROJECT]}'`.

## `.oys` reference

All keys are optional.

```hocon
name    = "onedpo"
modules { inclusions = [...], exclusions = [...] }   # used by: project, git
build   { image = "onedpo-backend", registry = "southamerica-east1-docker.pkg.dev/onedpo-dev/docker-images" }   # used by: docker
shell   { java = "27.0.1.1-oracle", gcloud = "onedpo", env { KEY = "value" } }                                 # used by: shell
```

The nearest `.oys` wins: it is not merged with `.oys` files further up, unless it includes one with
`include "../.oys"` (relative to the including file; a missing include is an error). Keys after the include override it.

## Example setup

| Project | gcloud | Registry | Java |
|---|---|---|---|
| `~/dev/projects/oystr` | `oystr` | `us.gcr.io/oystr-cloud-test` | (sdkman default) |
| `~/dev/projects/oystr/presto` | `presto` | `southamerica-east1-docker.pkg.dev/oystr-presto-test/docker-default` | (sdkman default) |
| `~/dev/projects/onedpo` | `onedpo` | `southamerica-east1-docker.pkg.dev/onedpo-dev/docker-images` (image `onedpo-backend`) | `27.0.1.1-oracle` |
