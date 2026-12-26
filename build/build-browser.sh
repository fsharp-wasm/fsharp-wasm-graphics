#!/usr/bin/env bash
# build-browser.sh — compile the scene gallery, the chart demo and the plot demo (each draws onto one <canvas>) to WasmGC.
#
#   bash build/build-browser.sh [--out dist/browser]
#
# Result: <out>/SceneGallery.wasm (the thirteen scenes of demo/FSharp.Graphics.Scenes, demo/FSharp.Graphics.Browser.Gallery) and <out>/ChartDemo.wasm (the four charts of
# FSharp.Graphics.Charts, demo/FSharp.Graphics.Browser.Charts) and <out>/PlotDemo.wasm (the charts of FSharp.Graphics.Plot on the data graph, demo/FSharp.Graphics.Browser.Plot).
# The page that runs it, and the glue it imports (runtime/gfx.js), are in fsharp-wasm-runtime (demos/graphics-gallery); that
# repository builds the project itself when it is checked out next to this one.  The widget editor, another module on the same
# canvas host (FSharp.Graphics.Canvas), lives in fsharp-wasm-ide.
#
# The compiler is the .NET tool of .config/dotnet-tools.json (FSharp.Wasm.Cli, command `fsharp-wasm`); FW_WASM names another (tools/fw/latest.sh sets it for a checkout of the compiler).
# The libraries come as packages (FwVersion, Directory.Build.targets).  `wasm-tools` must be on the PATH.
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
OUT="$ROOT/dist/browser"
while [[ $# -gt 0 ]]; do
  case $1 in
    --out) OUT="$(cd "$(dirname "$2")" && pwd)/$(basename "$2")"; shift 2 ;;
    *) echo "unknown argument: $1" >&2; exit 1 ;;
  esac
done
command -v wasm-tools >/dev/null || { echo "wasm-tools not found (cargo install wasm-tools)" >&2; exit 1; }

# project directory : module the compiler names after the last file of the project
HOSTS=("FSharp.Graphics.Browser.Gallery:SceneGallery" "FSharp.Graphics.Browser.Charts:ChartDemo" "FSharp.Graphics.Browser.Plot:PlotDemo")
mkdir -p "$OUT"

cd "$ROOT"
dotnet tool restore > /dev/null

for host in "${HOSTS[@]}"; do
  PROJECT="$ROOT/demo/${host%%:*}"
  MODULE="${host##*:}"
  dotnet build "$PROJECT" -c Release --nologo -v q > /dev/null   # the compiler wants the reference assemblies of the project references on disk
  ${FW_WASM:-dotnet fsharp-wasm} "$PROJECT" --outDir "$OUT" --noCache
  wasm-tools validate "$OUT/$MODULE.wasm" --features all
  echo "built: $OUT/$MODULE.wasm ($(wc -c < "$OUT/$MODULE.wasm") bytes)"
done
