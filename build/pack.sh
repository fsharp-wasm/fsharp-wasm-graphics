#!/usr/bin/env bash
# pack.sh — NuGet packages of the library projects (the ones with IsPackable=true): dist/nupkg/<project>.<version>.nupkg
#
#   bash build/pack.sh [version]        # default: 0.1.0-preview (Directory.Build.props)
#
# The packages are packed as a consumer has them: the base library is a dependency of FSharp.Graphics.Primitives, hence of everything above it (FSharpWasmCoreAsDependency).
# Nothing is published; a release uploads what this makes.  Each package carries its sources under fable/ as well — a program
# compiled by fsharp-wasm compiles the libraries it uses together with its own code.
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
OUT="$ROOT/dist/nupkg"
VERSION_ARG=()
[[ $# -gt 0 ]] && VERSION_ARG=("-p:Version=$1")
rm -rf "$OUT"; mkdir -p "$OUT"
# The packages name FSharp.Wasm.Core as a dependency, at the version they are packed with (the release waits until nuget.org has it).  A version that is not released yet
# (a run of CI, a dry run of a release) is restored from a pack of the checkout of the base library, of the same version, in a feed of its own.
CORE="${FSHARP_WASM_CORE_DIR:-$ROOT/lib/fsharp-wasm-core}"
if [[ -f "$CORE/FSharp.Wasm.Core/FSharp.Wasm.Core.fsproj" ]]; then
  CORE_FEED="$ROOT/dist/core-feed"; rm -rf "$CORE_FEED"
  dotnet pack "$CORE/FSharp.Wasm.Core/FSharp.Wasm.Core.fsproj" -c Release -p:Version="${1:-0.1.0-preview}" -o "$CORE_FEED" --nologo -v q
  export RestoreAdditionalProjectSources="$CORE_FEED"
fi
# Every project of src/ that says IsPackable is packed (a list kept by hand is a list that forgets: the core's did).  Order does not matter: a package names the ones below it as
# dependencies, and they are restored from the feed or from nuget.org.
for proj in $(grep -l '<IsPackable>true' "$ROOT"/src/*/*.fsproj | sort); do
  dotnet pack "$proj" -c Release -p:FSharpWasmCoreAsDependency=true "${VERSION_ARG[@]}" -o "$OUT" --nologo -v q
done
ls -1 "$OUT"
