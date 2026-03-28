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
  image = "my-image-name"
}
```

## Build

### Prerequisites

- [Scala CLI](https://scala-cli.virtuslab.org/)
- [GraalVM](https://www.graalvm.org/) (for native binary)

### Compile (JVM)

```bash
scala-cli compile oys.scala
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

Describe project configuration, showing included/excluded modules and whether they exist on disk.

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

### Docker

Build Docker images for a single module. The module must have a `build/Dockerfile`.

```bash
# Build from the module directory
cd my-service
oys docker --build

# With debug output
oys docker --build --debug
```

**Image naming:** Reads `build.image` from the local `.oys` file. Falls back to the directory name if not set.

**Tagging:**

| Branch | Tag |
|---|---|
| `release/v1.2.0` | `v1.2.0` |
| `hotfix/v1.2.1` | `v1.2.1` |
| Any other branch | `<version>-<branch>-<hash>` (e.g., `1.0.0-develop-a1b2c3`) |

On non-release/hotfix branches, the version is read from `build.sbt`.
