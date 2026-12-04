#!/usr/bin/env bash
# Builds the native oys binary with its version info and installs it (default: ~/bin/oys, override with OYS_BIN)
set -euo pipefail

cd "$(dirname "$0")"

bin_dir="${OYS_BIN:-$HOME/bin}"
commit="$(git rev-parse --short HEAD)"
branch="$(git rev-parse --abbrev-ref HEAD)"
dirty="$(git diff --quiet HEAD -- 2>/dev/null || echo "-dirty")"

mkdir -p resources
cat > resources/oys-build.properties <<PROPS
commit=${commit}${dirty}
branch=${branch}
date=$(date "+%Y-%m-%d %H:%M")
PROPS

scala-cli --power package src --resource-dir resources -o oys -f --native-image -- \
  --no-fallback -H:IncludeResources=oys-build.properties

mkdir -p "$bin_dir"
install -m 755 oys "$bin_dir/oys"
echo "Installed $("$bin_dir/oys" --version) at $bin_dir/oys"
