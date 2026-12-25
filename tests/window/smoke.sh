#!/usr/bin/env bash
# smoke.sh — the native window under a virtual display (Xvfb, Mesa's software GL): the DesktopRunner opens its window, stays up for a few seconds, and draws something that is not black.
# This is the test of what crashed in Skia's GL initialisation (the names of EGL, see Window.fs); it needs xvfb, ImageMagick (import, convert) and libglfw3, and builds the runner first.
#   bash tests/window/smoke.sh
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
OUT="${OUT:-$(mktemp -d)}"
dotnet build "$ROOT/demo/FSharp.Graphics.DesktopRunner" -c Release --nologo -v q >/dev/null
export DISPLAY=:95
Xvfb :95 -screen 0 1280x800x24 +extension GLX +render -noreset >/dev/null 2>&1 &
XPID=$!
trap 'kill $XPID 2>/dev/null || true; kill ${APID:-0} 2>/dev/null || true' EXIT
sleep 2
dotnet "$ROOT/demo/FSharp.Graphics.DesktopRunner/bin/Release/net10.0/FSharp.Graphics.DesktopRunner.dll" > "$OUT/runner.log" 2>&1 &
APID=$!
sleep 8
kill -0 $APID 2>/dev/null || { echo "FAIL: the runner is not running after 8 s"; cat "$OUT/runner.log"; exit 1; }
import -window root "$OUT/screen.png"
colours=$(convert "$OUT/screen.png" -format %k info:)
[ "$colours" -gt 8 ] || { echo "FAIL: the screen has $colours colours, nothing was drawn"; exit 1; }
echo "ok: the window is up after 8 s and the screen has $colours colours"
