#!/usr/bin/env bash
# pack.sh — NuGet packages of the library projects (the ones with IsPackable=true): dist/nupkg/<project>.<version>.nupkg
#
#   bash build/pack.sh [version] [--pinned]   # default version: 0.1.0-preview (Directory.Build.props)
#     a release packs at the version of the platform it is part of, so that the packages depend on the others of the release (FwVersion = version);
#     --pinned (CI of a commit that is no release) leaves FwVersion at what Directory.Build.targets names; an environment that sets FwVersion (tools/fw/latest.sh) wins over both.
#
# The packages are packed as a consumer has them: the base library is a dependency of FSharp.Math, hence of everything above it, at the version these packages are packed with (FwVersion: a
# release of the platform is one version, and a package names the ones below it by it).  Where those are not released yet (a run of CI, a dry run of a release), they come from a feed:
# RestoreAdditionalProjectSources, which tools/fw/feed.sh of fsharp-wasm-core makes of the checkouts.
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
if [[ $# -gt 0 ]]; then
  VERSION_ARG=("-p:Version=$1")
  [[ -n "${FwVersion:-}" || "${2:-}" == --pinned ]] || VERSION_ARG+=("-p:FwVersion=$1")
fi
rm -rf "$OUT"; mkdir -p "$OUT"
# Every project of src/ that says IsPackable is packed (a list kept by hand is a list that forgets: the core's did).  Order does not matter: a package names the ones below it as
# dependencies, and they are restored from the feed or from nuget.org.
for proj in $(grep -l '<IsPackable>true' "$ROOT"/src/*/*.fsproj | sort); do
  dotnet pack "$proj" -c Release "${FSCORE[@]}" "${VERSION_ARG[@]}" -o "$OUT" --nologo -v q
done
ls -1 "$OUT"
