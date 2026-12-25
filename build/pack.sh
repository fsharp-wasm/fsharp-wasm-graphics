#!/usr/bin/env bash
# pack.sh — NuGet packages of the library projects (the ones with IsPackable=true): dist/nupkg/<project>.<version>.nupkg
#
#   bash build/pack.sh [version]        # default: 0.1.0-preview (Directory.Build.props)
#
# The packages are packed as a consumer has them: the base library is a dependency of FSharp.Graphics.Primitives, hence of everything above it (FSharpWasmCoreAsDependency).
# Nothing is published; a release uploads what this makes.  Each package carries its sources under fable/ as well — a program
# compiled by fsharp-wasm compiles the libraries it uses together with its own code.
set -euo pipefail
# The libraries ask for the lowest FSharp.Core they work with (10.0.100), not the one of the SDK that packs them: the release of 0.2.0-preview was packed on a runner with SDK 11 and asked its
# consumers for FSharp.Core 11.0.102, which an application on SDK 10 does not have (a FileNotFoundException at run time, found 2026-12-25).  A property given on the command line reaches every
# project of the pack, the layers below included; it is not in Directory.Build.props because a build there would then mix projects of two FSharp.Core versions (the submodules' own).
FSCORE=(-p:FSharpCoreImplicitPackageVersion=10.0.100)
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
  dotnet pack "$CORE/FSharp.Wasm.Core/FSharp.Wasm.Core.fsproj" -c Release -p:Version="${1:-0.1.0-preview}" "${FSCORE[@]}" -o "$CORE_FEED" --nologo -v q
  export RestoreAdditionalProjectSources="$CORE_FEED"
fi
# Every project of src/ that says IsPackable is packed (a list kept by hand is a list that forgets: the core's did).  Order does not matter: a package names the ones below it as
# dependencies, and they are restored from the feed or from nuget.org.
for proj in $(grep -l '<IsPackable>true' "$ROOT"/src/*/*.fsproj | sort); do
  dotnet pack "$proj" -c Release -p:FSharpWasmCoreAsDependency=true "${FSCORE[@]}" "${VERSION_ARG[@]}" -o "$OUT" --nologo -v q
done
ls -1 "$OUT"
