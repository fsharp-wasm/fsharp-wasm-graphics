# Duplicated code: inventory and the order to remove it

Measured on the tree of this repository and of `fsharp-glyph-aura` (similarity is difflib's quick ratio on the first
20 000 characters — an upper bound; "unique names" counts top-level names that occur nowhere in the other side).

## Done

| what | how |
|---|---|
| The F# base library for programs compiled by fsharp-wasm was copied per consumer (`Interop.fs` here, `Collections.props` + a second list in the compiler repository, an empty `fsharp-wasm-core`) | one library, [`fsharp-wasm-core`](https://github.com/fsharp-wasm/fsharp-wasm-core) (`FSharp.Wasm.Core`); `Directory.Build.props` names its directory once (`FSharpWasmCoreDir`), `FSharp.Math` imports its compile list, the browser host includes its `Interop.fs` |
| `Png.fs` in `Host` and in `GoldenTests` (same encoder, other module name and argument order) | `GoldenTests` references `Host` |

## Done — the monolith `src/FSharp.Graphics/` is gone (2026-11-29)

`src/FSharp.Graphics/` (16 files, 2 465 lines) was the first, single-assembly version. Nothing shipped used it: the host, the demos, the browser build and
every package use `Core`, `Primitives`, `Scene`, `SceneDsl`, `Render`, `Tea`, `Widgets`; only its own test project, `tests/FSharp.Graphics.Tests` (1 417 lines),
referenced it. It is removed together with that test project and with `src/FSharp.Graphics.Wasm/` (a bundle that linked the sources of the split projects, whose only
user was `FSharp.Graphics.WasmTests`) and `build/build-wasm.sh` (it named paths that no longer exist). `FSharp.Graphics.WasmTests` now references the split projects and
keeps its 27 tests of math, scene, diff, encode and TEA; the three tests of the old entry point (`renderFrame`, `mountProgram`) went with it.

It was **not** a pure duplicate: 120 of its 369 top-level names existed nowhere in the split projects, among them rich text with caret and selection (`TextInput`,
`RichText`, `selectionRects`, `caretPosition`), the layout result type (`LayoutResult`), the opcode decoder (`InputDecoder`) of the old `fsg_*` entry point and
`Tea.Model`. None of it was ported. The text node lives on in GlyphAura (`TextNode.fs`, 0.81 similar), and text editing on a canvas builds on its `hitTest` and on
the text fields of `Widgets`. The old code is in the history of this repository (the last commit before the removal has it).

## Open — GlyphAura (separate repository, Apache-2.0) against `Primitives` / `Core`

GlyphAura started as the text engine and carries its own copies of the drawing primitives:

| GlyphAura | here | similarity |
|---|---|---|
| `Shapes.fs` (192) | `Primitives/Shapes.fs` (240) | 0.88 |
| `TextNode.fs` (198) | (the monolith's `Text/TextNode.fs`, removed 2026-11-29) | 0.81 |
| `DrawList.fs` (159) | `Primitives/DrawList.fs` (78) | 0.66 |
| `ShapeCache.fs` (122) | `Primitives/ShapeCache.fs` (30) | 0.32 |
| `Types.fs` (98) | `Core/Types.fs`, `Core/TextTypes.fs` | — |
| `PropertyTests.fs`, `Tests.fs` | (the monolith's tests, removed 2026-11-29) | 0.85 / 0.81 |

`Host` depends on GlyphAura (fonts, shaping), so GlyphAura cannot depend on this repository without a cycle between the two
repositories, and `Primitives` has to stay free of GlyphAura (it is compiled to WasmGC; GlyphAura uses SIMD). The direction
that works: the shared primitives live in one place that both reference — `Primitives` and `Core` — and GlyphAura keeps only
the shaping, `FontProvider`, `LayoutEngine` and the adapter. That is a change in two repositories and a decision about which
copy is canonical for each file; it is not done here.

## Open — golden tests

`GoldenTests/Rasterizer.fs` (461 lines) is a copy of the host's software rasterizer (`Host/Raster.fs`). `ARCHITECTURE.md` §14
says to switch to the host and regenerate the masters; today 5 of 18 golden images differ (13 pass).
