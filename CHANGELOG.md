# Changelog

All notable changes to this repository are documented here (newest first).

*The sections per release were cut on 2027-01-01 from one long `[Unreleased]`: an entry stands under the first release whose `CHANGELOG.md` already contained it; a release that wrote nothing here has no section (its changes stand under the next).  The dates are those of the tagged commit.  From 0.2.8 on the section is cut when the release is made (AGENTS.md of the compiler, 7).*

## [Unreleased]

- 2026-12-29: **the names of a figure keep clear of its links** (#23): graphs, sankeys and maps place each name on as few lines as its free places allow; none is lost.  `Kit.declutter` takes the link marks (`Seq.empty` where there are none), `Kit.boxOf` is the room a label takes, and `Rect.crosses` of `FSharp.Math` tells whether a segment enters a rectangle.
- 2026-12-29: **a chart reaches a PDF** (fsharp-wasm-core#41, step 5): `Paper` of `FSharp.Graphics.Charts.Live` turns a scene into the shapes and text of `FSharp.Wasm.Info.Flow`, and `ChartElement.draw` is the `draw` of `PdfWrite.renderDrawn`.  Needs the core after 0.2.5-preview.
- 2026-12-29: `Plot`: a series without a name has no entry in the legend (it was a coloured square beside nothing).
### Added

- 2027-01-02: **`Semantics.Scopes`**: the ids below such an element are its own, the tree names them `<Id>/<their id>` (`SemanticTree.walk` and `collect`), so that
  an area can host another program without its ids meeting those around it (fsharp-wasm-gui#20). Measured with 503 elements, 375 of them in three areas inside one
  another: a walk takes 66 µs instead of 49 µs under .NET and 80 µs instead of 59 µs as WebAssembly GC (Node 22).

### Fixed

- 2027-01-02: **a sequence on a category axis stays level** (#34): since 0.2.12 quarters on a phone were slanted and took a third of the plot's height.  Periods and numbers
  (`Axis.sequence`: "Q1 2027", "Jan 2027", "FY 2026", "12", months and days in English) are now written level, one in several; other names slant as before.  `AxisSpec.Sequence`
  says it where the names do not (`Some true`, `Some false`).
- 2027-01-02: **`ChartBoard`** (#28) in `FSharp.Graphics.Charts.Live`: the keyed charts of a page that is built anew from its model, animated when their numbers change.  It was the `Board` of the
  accounting forecast; it now notices a change of anything a spec says (axes, stacking, legend, subtitle, …), and a series with gaps no longer counts as changed on every build.

### Changed

- 2027-01-02: **zoom and pan on every scale** (#28): `Scale.zoom` and `Scale.pan` of `FSharp.Math` work where the warp has bent the values, so a log axis zooms and pans evenly; `pan` takes
  pixels.  They replace `Domain.zoom` and `Domain.pan` of `FSharp.Graphics.Charts`.

## [0.2.12-preview] - 2027-01-02

### Changed

- 2027-01-02: **`Charts.Format` and `Plot.Fmt` write numbers with `FSharp.Wasm.Data.Format`** (the one way to write a number, core docs/number-format.md; graphics#28): the text of a number changes by its one rule: NaN is `–` (was `NaN` and `NaN%`), infinity is `∞` also in a percentage, `Charts.grouped -0.4` is `0` (was `-0`), `Plot.Fmt.value 999999.5` is `1M` (was `1 000 000`); the chart style still separates thousands with a thin space.  Measured by the session that moved it, 2027-01-02, before and after against the released core: ChartsTests 191 to 193 checks, PlotTests 173, FiguresTests 152, 0 failed each; GoldenTests 18 of 18 (no golden frame writes NaN or those edge values, so no picture changes).
- 2027-01-02: **axis labels that keep apart** (#28, third slice): `Axis` in `FSharp.Graphics.Charts` measures the labels of an axis and writes them level, slanted by 45 degrees, or one in several,
  and says the room they take; the axes of `Plot` and the charts of `Figures` are drawn by it.  Names that do not fit level are slanted where every second or more was left out before; long ones
  are cut in the middle; rows lower than a line of text no longer write their names over each other.  `View` takes the host's `Text` engine (`{ view with Text = engine }`); without one a glyph
  counts as 0.58 of the text size.  `Axes.margins` and `Axes.chrome` take the engine first, `margins` the width of the chart last.  The charts of the `Charts` library are drawn by it too:
  `Parts.axes` is now `Axis.frame` (engine first), the names under `Bars` and `BoxPlot` slant where the margin below takes that and are thinned where not, `ColorBar` numbers its side with it.
  `Theme`, `Frame` and `Parts` are in `Parts.fs`.

## [0.2.10-preview] - 2027-01-01

### Changed

- 2027-01-01: **ticks and formats apart, and a time axis on the calendar** (#28, second slice): time ticks step by real weeks, months and years, and a label says the coarsest thing that begins
  there ("2028", "Jul", "5 Mar", "14:00") where it said `2027-12-18`.  `Time.step` gives a `TimeStep` (unit and count) where it gave seconds; `Time.civil` is gone, `FSharp.Wasm.Data.Dates`
  has it; `Axis.fs` is now `Ticks.fs`, the number formats are `Format.fs`.

## [0.2.8-preview] - 2027-01-01

### Added

- 2027-01-01: **one scale below the layout** (#28, first slice): `Scale` and `Warp` (linear, log, symlog, power) in `FSharp.Math`: data to pixels and back, and the stretch of pixels between two
  values for a box.  `Linear` and `Log` of `FSharp.Graphics.Charts` and the axes of `Plot` compute with it; their records are gone, code that names the types `Linear` or `Log` names `Scale`.
- 2026-12-31: **pictures on the canvas and in SVG** (fsharp-wasm-core#41, step 1): `IPictures` in `FSharp.Graphics.Core`, drawn by the canvas host once a picture has arrived; needs the
  glue of `@fsharp-wasm/runtime` 0.2.8-preview or later.

## [0.2.7-preview] - 2026-12-29

### Added

- 2026-12-29: **a chart as data in a document** (fsharp-wasm-core#41, step 5): `ChartElement` of `FSharp.Graphics.Charts.Live` reads a `chart` element into a `Spec`, its data by reference, so that a changed cell redraws it; `Color.tryHex` reads `#rrggbb`.
- 2026-12-29: **one package for the charts on the data graph** (#19): `PlotLive` moved into `FSharp.Graphics.Charts.Live`; `FSharp.Graphics.Plot.Live` ends with 0.2.6-preview, its last version.  Namespaces and names are as they were; a program that named the old package names `FSharp.Graphics.Charts.Live`.  [docs/which-chart.md](docs/which-chart.md) says which chart library is for what.

## [0.2.6-preview] - 2026-12-29

### Added

- 2026-12-29: **the keyboard no longer dies when the pointer is over nothing** (`Hit.Dispatcher`): after a window was made smaller or a device turned, keys and text reached no handler until the pointer moved; they go to the root of the scene now. The wheel stays with the pointer.

## [0.2.5-preview] - 2026-12-28

### Added

- 2026-12-28: `SemanticNode.Laid`: where an element is laid out, also when a clip region hides it; the toolkit scrolls the keyboard focus into view with it.
- 2026-12-28: `Plot`: the name of a horizontal bar gets room for wide letters ("Numeracy" lost its last one).
- 2026-12-28: `CanvasTextEngine`: the spaces at the end of a paragraph count in its width; a text field's caret did not move when a space was typed. The spaces a wrap leaves behind still hang over the edge.
- 2026-12-26: **`FSharp.Graphics.Host.Skia` and `FSharp.Graphics.Host.Window` are packages**, so that a desktop application builds on released versions like everything else (first user: the accounting workbench). They bring SkiaSharp and Silk.NET; the application adds the native assets of SkiaSharp for its platforms.

## [0.2.3-preview] - 2026-12-26

### Added

- 2026-12-26: **no submodules**: the base library (`FSharp.Wasm.Core`, `Icons`, `Graph`, `Interop`) and GlyphAura are packages at one version (`FwVersion` in `Directory.Build.targets`), the compiler is the .NET tool of `.config/dotnet-tools.json`, and `build/pack.sh` packs a release at the version of the platform it belongs to.  CI builds `pinned` (main) and `latest` (develop: the layers of their develop, `tools/fw/latest.sh` of fsharp-wasm-core).  Measured against the released 0.2.1-preview packages from an empty package cache: build 37 s, 17 test projects green, golden masters 18 of 18, the three browser demos compile (190 463, 370 537 and 385 733 bytes).

## [0.2.0-preview] - 2026-12-25

### Added

- 2026-12-25: `build/pack.sh` packs every project of `src/` that says IsPackable instead of a list kept by hand (17 packages today).
- 2026-12-24: **`FSharp.Graphics.Host.Window`**: the native window of a desktop application (Silk.NET, GLFW, the Skia canvas in it) with the keyboard and the mouse made into the events of the scene graph and the toolkit under the names that `runtime/gfx.js` gives them in a browser (`KeyNames`: `ArrowDown`, ` `, `Ctrl+C`, `Undo`; text from the character callback of the platform). `Window.run title width height make` runs an `IDesktopApp`; the DesktopRunner is one now (43 checks of the names). The window runs under Xvfb with Mesa 25 (llvmpipe) and draws the scenes of the DesktopRunner: Skia asks for the EGL functions by name next to the GL ones, a GLX context (libglvnd) answers every name with a stub, and Skia read the stub's answer as a string and crashed (SIGSEGV in `gr_glinterface_assemble_gl_interface`); the names of EGL are refused (`tests/window/smoke.sh` opens the DesktopRunner under Xvfb and checks that it stays up and draws; it segfaults without the fix).

### Removed

- **The old monolith `src/FSharp.Graphics/`** (16 files, 2 465 lines) and its test project `tests/FSharp.Graphics.Tests` (1 417 lines): the first, single-assembly version, which nothing shipped used. With it the bundle `src/FSharp.Graphics.Wasm/` (it linked the sources of the split projects) and `build/build-wasm.sh`. What only the monolith had (rich text with caret and selection, the layout result type, the decoder of the old `fsg_*` opcodes, `Tea.Model`) was not ported; [docs/consolidation.md](docs/consolidation.md) says what it was and where the successors are. `FSharp.Graphics.WasmTests` references the split projects and keeps its tests of math, scene, diff, encode and TEA.

### Changed

- **`Plot` draws an annotation only where it reaches into the plot.** A `HLine`, `VLine` or `YBand` beyond the axis was painted all the same, over the labels and the legend around the plot (an alarm limit of 1150 on an axis of 0 to 800 lay across the legend of a short chart on a phone, with its "high" label), and the label of a line near the edge could leave the plot. A line outside the axis is out of sight now, with its label; a band that reaches past is cut at the plot's edge; a label is kept inside. Annotations still do not widen the axis (a limit far off the data would flatten it). Five new checks in `PlotTests` (163, were 158; 2026-12-17) fail without the change.
- **`Hit.Dispatcher` handles `PointerLeave`**: the pointer leaving the canvas left the last element it was over lit (a hover card that stayed after the pointer was gone). The dispatcher now sends the leave to the element it was over and forgets it; `HostTests` checks it.
- **The packages name the base library, and no package includes a file of another repository any more.** `FSharp.Graphics.Canvas` compiled `FSharp.Wasm.Core/Interop.fs` into itself by an MSBuild path that exists in a checkout and not in a package, so a program built from the packages stopped at "Source file … could not be found". It takes `FSharp.Wasm.Interop` of fsharp-wasm-core now, a package like any other, and `FSharp.Graphics.Primitives` (the root of what needs `Dictionary` and `Queue`) names `FSharp.Wasm.Core` as its dependency, with the same version as the package itself, so a program that references only the graphics packages gets the base library's sources by the props file of its package. The dependency is a matter of the pack (`build/pack.sh`, `FSharpWasmCoreAsDependency`): a plain build here needs no package of the base library, and with `FSHARP_WASM_CORE_DIR` the libraries are built against a checkout of it as before. Measured 2026-11-29: the widget editor of fsharp-wasm-ide, with its project references to `lib/` turned into package references (no reference to the base library at all), compiled from packages of a local feed into an empty packages folder: 314 246 bytes, valid, the exports the page boots. `FSharp.Graphics.Wasm` and `FSharp.Graphics.Canvas` take `FSharp.Wasm.Interop` by project reference to `lib/fsharp-wasm-core`; once it is on nuget.org this is a package reference.

### Added

- **The design engine in `FSharp.Graphics.Interact`** (`Design.fs`): what a designer does on a free-form surface, as pure geometry that an editor writes into its document. `Viewport` (zoom about the pointer, the wheel in notches, stops, fit), `Handle` (eight handles, `resize` with the shape kept or from the middle, a frame of several things scaled as one), `Snap` (the pull to the edges and middles of other things, the page and the grid, and the `Guide` lines to draw), `Arrange` (align, distribute at equal gaps, nudge), `Selection` (click, Shift, marquee, topmost), `Rotation` and `Gesture` (a state machine for a marquee, a move, a resize and a rotation, with the preview of each; Shift, Alt and Ctrl as `Modifiers`). The widget editor and the SCADA editor use the same code. 73 new checks, 136 in all, the same 136 under .NET and as WebAssembly GC (measured 2026-12-07); the suite runs in the compiler's `graphics-libs` gate.
- **`FSharp.Graphics.Plot`**, a library (packable): the charts of a report or a dashboard, the sort that Chart.js or Plotly draws ([docs/plot.md](docs/plot.md)). One declarative `Spec` (`Plot.create |> Plot.bars ... |> Plot.line ... |> Plot.smooth`) describes line, step, area, bar, scatter, bubble, waterfall, pie, donut, polar area, radar, gauge, funnel and treemap charts, combo charts and a second value axis, linear, logarithmic and time scales, annotations (lines and bands, their labels in front of the marks) and a legend; `Plot.plan` lays it out as keyed marks of plain numbers and `Plot.scene` draws them as an ordinary scene. A change of the spec does not draw again, it **moves**: the marks are joined by key, the ones that stay slide, new ones grow in from their origin, gone ones shrink away (`Tween`, staggered entrances, blended colours, resampled lines, blended axes); a change that arrives under way starts from where the chart is; a resize does not animate. `Plot.hover` finds the mark (or the category) under a point and draws its card; a click on the legend switches a series off. `Plotter` is pure in the clock, so the tests run an animation in a loop.
- **`FSharp.Graphics.Plot.Live`**, a library (packable): `LivePlot` binds a chart to the data graph of fsharp-wasm-core. The clock, the view and the pointer are sources, the spec (`PlotLive.spec`, a calc of the columns it reads) and the scene are calcs: an edit, an undo or a patch from another place makes the chart slide to the new data, a frame runs the scene only, a chart that has arrived is not run at all. `Advance` answers whether a frame is owed, the last frame of an animation included.
- `demo/FSharp.Graphics.Browser.Plot` (`PlotDemo.wasm`, 224 KB without its names, 354 KB with them, measured 2026-12-05): nine charts on one canvas, a document with their data, new data and its undo, and a stream. Driven by `tests/e2e/plot.mjs` of fsharp-wasm-runtime.
- `FrameStats` in `FSharp.Graphics.Canvas`: the milliseconds of the last frames of a page, as a median and a 95th percentile (the Charts demo and the Plot demo show them).
- Tests, measured 2026-12-05: `PlotTests` 157 checks and `PlotLiveTests` 49 checks, 0 failed under .NET; `HostTests` 97, `WidgetTests` 178, `InteractTests` 63, `CanvasTests` 28, `GoldenTests` 18, `IconsTests` 51, `ChartsTests` 169, `ChartsLiveTests` 37, `DiagramsTests` 20, all 0 failed under .NET. The browser end to end: 35 checks, 3 runs, 0 failed; a chart at rest made 0 canvas calls in one second; a frame 0.4 to 0.5 ms (headless Chromium).
- **A tree in the accessibility tree**: `Role.Tree` and `Role.TreeItem`, `Semantics.Level` (how deep a node is, from 1; 0 for an element that is not in a tree; `Expanded` and `Selected` were there) and `SemanticAction.Expand` and `Collapse` (Right and Left on a node: open it or step into it, close it or step out to its parent). The tree widget of fsharp-wasm-gui is the first user; checked in `tests/FSharp.Graphics.HostTests` (95 checks, were 91, 2026-12-04)
- **Science charts** in `FSharp.Graphics.Charts` ([docs/science-charts.md](docs/science-charts.md)): `Colormap` (viridis, grayscale, coolwarm), `Axis.Log` and `Axis.Time` (UTC, by integer date arithmetic), `Stats` (quantiles of type 7, box statistics at 1.5 IQR, mean, standard deviation) and `Histogram` (O(1) per sample), and the scenes `Scatter` (markers, a density map beyond 20 000 points in view), `Bands`, `ErrorBars`, `BoxPlot`, `HistogramBars`, `Raster`, `Contour` (marching squares, joined into lines) and `ColorBar`. 169 checks, under .NET and as WebAssembly GC.
- **`FSharp.Graphics.Charts.Live`**, a library (packable): charts on the data graph of fsharp-wasm-core. `Live.samples`, `histogram`, `box` and `field` follow a column of a `Doc` (an append costs the new samples; a write, a truncate or an undo makes the state start again), `Live.line`, `scatter`, `bars`, `boxPlot`, `raster`, `contours` and `stack` are scenes that are calcs of the engine, `Live.viewport` and `Live.show` pan and zoom without reaching the data. `GraphDiagram.view` draws the graph of a document (`Doc.Nodes`, `Doc.Links` of fsharp-wasm-core) as a node-link diagram that is made again for a node, a link or a name and for nothing else. 37 checks, with the engine's own count of what an append, a pan and an edit of the graph run.
- **`FSharp.Graphics.Diagrams`**, a library (packable): `Layered.layout` places boxes in layers (cycles broken, longest-path layers, crossings reduced by sweeps of the barycentre and counted with a Fenwick tree, places by least squares that keep the boxes apart) and routes the links, ends spread along the sides; `Diagram.scene` draws it with the theme of the charts, `Diagram.boxAt` finds the box under a point. 20 checks.
- `build/wasm-run.mjs`: runs a plain-checks test module compiled by fsharp-wasm (the number of failures, the number of checks, the number of the first failure).

## [0.1.0-preview] - 2026-11-27 (and every entry before it)

### Added

- `docs/dependencies.md`: what the libraries depend on (nothing of a third party beyond `FSharp.Core`; SkiaSharp, Silk.NET, FsCheck and xunit are in tests, demos and an optional desktop host), measured 2026-11-27.
- **Release pipeline**: `.github/workflows/release.yml` (a tag `vX.Y.Z` on `main` packs the libraries, pushes them to nuget.org when `NUGET_API_KEY` is set and attaches them to a GitHub release; run by hand it is a dry run that publishes nothing) and `build/smoke-pack.sh` (the packages restored by a new project). Every package has a description and tags.
- **`FSharp.Graphics.Icons`**, a library (packable): the icons of `FSharp.Wasm.Icons` (typed shapes on a 24 x 24 grid, the Lucide set) on a canvas. `PathData.parse` reads SVG path data to absolute commands (relative moves, `H`, `V`, the smooth curves and arcs with their flags written together, a number repeating the last command), `PathData.flatten` samples curves and arcs to straight segments (an arc by the centre form of the SVG notes: the radii scaled up when too small, the direction and the long way round), `IconScene.view size color icon` makes the strokes of every shape as round-ended segments of one colour: the same picture as the SVG text and the DOM view of the library, with no icon written twice. The library comes with the core as the submodule `lib/fsharp-wasm-core` (`FSharpWasmCoreRoot`). 51 checks under .NET and as WebAssembly GC.
- **`Keyboard`** in `FSharp.Graphics.Interact`: the same drag by the keyboard. `Keyboard.places` lists where a drop can go in reading order (before each slot, into each one that nests, after the last), `Keyboard.grab` picks something up (over the drop the pointer had, or the first place) and `Keyboard.step` moves it by an arrow key, stopping at the ends. It is a `Session` like the pointer's, so a view draws the same mark and `Drag.release` (Enter) and `Drag.cancel` (Escape) end it. `Drop.place` is the one place that makes a drop and its mark. 20 checks under .NET and as WebAssembly GC (63 of the library).
- **`Instruments`** in `FSharp.Graphics.Charts`: the instruments of a dashboard as scenes. `Instruments.gauge` (a dial of 270 degrees with zones, the value as an arc and a needle), `level` (a tank with marks for the limits), `lamp`, `sparkline` and `kpi` (the card of a key figure). The colour of a value is a `Tone` (`Normal`, `Warning`, `Alarm`, `Fault`); a reading that is not a number draws no needle and says a dash and "not trusted"; each instrument is named for assistive technology with its value and its state in words. 14 checks, the same under .NET and as WebAssembly GC (docs/dashboards.md).
- **`Properties`** and **`Chip`** of `FSharp.Graphics.Widgets`: the rows of an inspector, made once for the editors (the widget editor, the newsletter designer). A caption with the value as a chip (`field`), a number on a slider (`slider`) or with a step down and a step up (`number`), a row of presets, an angle (`angle`: a slider over the turn and the right angles), one of a few choices as a segmented row (`choice`), a colour of a palette as swatches (`color`, each a button with the name of its colour), a switch, a line of text, and a group under a heading (`section`). A number has a `Range` (limits, step, unit, decimals) and snaps to it. Each is a pure function of its value and a callback, built from the widgets that are there, so the keyboard and the screen reader work as on those (16 tests). `Label.viewSized` sets the size of the letters of a label.
- **`TextInput`**, typed text as an event of its own, `Ui.rootText` and `TextEdit.typed`: a host that has it sends what a person typed as the platform made it (layout, Shift, Caps Lock, AltGr, accents), and the text field takes it as it is. `Ui.root` does not hear it, so nothing that exists changes. A single character that is not a letter or a digit is itself in `TextEdit.apply`, for a host that still says it as a key (13 tests).
- **`FSharp.Graphics.Charts`**, a library (packable): charts of a size that a screen cannot show point by point (`docs/charts.md`). `Pyramid` keeps the minimum and maximum of every aligned block of samples, so the range of any run of them is O(log n) (built in one pass, appended to one sample at a time, cleared for a recording that starts again); `DensityGrid` is a grid of counts with its summed-area table, so the points in a rectangle of cells are four reads; `Linear`, `Domain` (zoom keeps the value under the pointer, pan, both with limits), `Ticks` and `Format`; `Geometry` (the ribbon along a line, the band between the smallest and largest sample of each pixel column, the area); and the scenes `Line` (band or ribbon by samples per pixel), `Candles`, `Bars`, `Heatmap` and `Parts` (axes, legend, crosshair with a card, the chart as an image for assistive technology). A frame costs the pixels of the chart: one frame of a line of ten million samples is 123 to 150 µs for the columns, against 12.5 to 14.3 ms reading every sample (2026-11-26, headless Chromium). 98 checks under .NET.
- `demo/FSharp.Graphics.Browser.Charts`: the demo module (`ChartDemo.wasm`): ten million samples with single-sample spikes, a stream of two series at 100 000 samples a second, a density map of five million points and two hundred thousand candles; zoom about the pointer, drag, a crosshair that reads the data, keys, and the kernels of the benchmark.
- **`Tabs`** (`FSharp.Graphics.Widgets`): a strip of tabs, closable or not, as a tab list (`Role.TabList`, `Role.Tab`, `Role.TabPanel` for what is under it); the arrows, Home and End move between tabs through `Ui.root`. 15 checks.
- **`Grid`** (`FSharp.Graphics.Widgets`): a grid for tables far larger than the screen. It draws what is in the window and asks for no more (a table of 1000 rows asks for the 40 cells it shows), knows nothing of what the rows and columns are (lines with a label, a depth and a caret; cells are functions), and keeps the arithmetic apart from the drawing: `hit`, `key`, `reveal` and `clamp` are plain functions, tested without a canvas. Selection, the keyboard (arrows, pages, Home, End, Enter, Space), the wheel (Shift for sideways), scroll bars, totals shaded, zeros quiet; `Role.Grid` with the selected cell as its value. 30 checks (151 widget checks in all).
- **`FSharp.Graphics.Interact`**, a library (packable): where a drag lands — `Slot`, `Drop.resolve` (a pointer position means before, after or into a slot; the innermost slot wins; above or below the list is before the first / after the last), `Session` and `Drag` (press, move beyond a threshold, release, cancel; a press that does not move is a click) and `Scroll.near` (the speed of an auto-scroll near an edge). Pure geometry on `FSharp.Math`, no scene graph and no DOM, so the widget editor (canvas) and the newsletter designer (DOM) use one code. 44 checks under .NET and as WasmGC.
- **`FSharp.Graphics.Canvas`**, a library (packable, the tenth package): the canvas host that was part of the browser demo — the `Gfx`
  imports of `runtime/gfx.js`, `CanvasTextEngine`, `Emit`, `CanvasSink` — plus `CanvasHost`, the frame plumbing every module that draws
  onto one canvas needs (size, input, build -> resolve -> emit -> draw, redraw only when something changed). The scene gallery and the
  widget editor of fsharp-wasm-ide are the two modules on it.
- **Scene gallery** (`demo/FSharp.Graphics.Browser.Gallery`, `SceneGallery.wasm`): the thirteen scenes of `FSharp.Graphics.Scenes` on one
  canvas. A second entry project that links the host files of `FSharp.Graphics.Browser` (surface, text engine, command sink). It
  names its scenes to the page (`Gfx.announce`), `select(i)` / `selected()` / `sceneCount()` are exported, ← → Home End switch scenes, a
  canvas narrower than 800 px shows the scene scaled to fit, static scenes are drawn only when something changes.
- The canvas host applies colour matrices (`Gfx.matrixBegin` / `matrixValue` / `matrixUse`); layers with a `ColorMatrix` (grayscale,
  sepia, invert) were drawn unfiltered. Layer alpha, blur and matrix apply to each drawn shape, not to the composed group.
- **Packages.** The nine library projects (`FSharp.Math`, `FSharp.Graphics.Core`, `Primitives`, `Scene`, `SceneDsl`, `Render`, `Tea`,
  `Widgets`, `Host`) are packable: `bash build/pack.sh` makes the `.nupkg` files (dll, XML docs and the sources under `fable/` for programs
  compiled by fsharp-wasm), the CI packs on every push and uploads them as an artifact. Nothing is published.
- `README.md`.
- **Browser host** (`demo/FSharp.Graphics.Browser`): the GUI builder compiled to WebAssembly GC and drawn onto one canvas
  through the functions of `runtime/gfx.js` (fsharp-wasm-runtime), which is also where its page lives. Exports `start`,
  `onResize`, `onPointer`, `onWheel`, `onKey`, `frame`; `bash build/build-browser.sh` builds it.
- `docs/consolidation.md`: the duplicated code (the monolith `src/FSharp.Graphics`, GlyphAura's copies of the primitives, the
  golden tests' rasterizer) with measured similarities and the order to remove it.
- Apache License 2.0 (`LICENSE`, `NOTICE`; the submodules keep their own).

### Changed

- **`Damage` no longer merges regions that merely overlap**: the two lines of a crosshair cross, and their bounding box is the plot, which a moving pointer repainted whole (78 ms a frame for a density map of 14 000 rectangles in headless Chromium, 19 ms after). Boxes are merged when their union is hardly larger than the two together, and when there are more than six the two that waste the least are merged until six are left (instead of one box around all of them). `CanvasTests` has a crosshair that moves and eight changes far apart (both fail without the change).
- A `Semantic` node with `Role.None` hides everything inside it from the semantic tree (`SemanticTree.collect` and `walk`) and from the tab order: a picture of a widget, such as an element that is being designed, is not exposed as a live widget. `Role.None` was documented as "not exposed" and did nothing.
- The libraries have no third-party dependency (only the own ones and FSharp.Core); the old Wasm project no longer takes `Fable.Core` from
  NuGet but the `Interop.fs` of FSharp.Wasm.Core. SkiaSharp and Silk.NET remain in the optional Skia host and in the desktop demo,
  xunit/FsCheck in the tests.
- CI: .NET 10 (it built with the 8.0 setup action), runnable by hand.
- `FSharp.Math` imports the compile list of `FSharp.Wasm.Core` (the portable `Dictionary`, `HashSet`, `Queue`, `Stack`, `Map`,
  `Set`) for the WasmGC build; `Directory.Build.props` names its directory once.
- Library code that the compiler could not translate was rewritten in a form that is equally plain on .NET: no
  `System.HashCode` in `Csg`, key-mapping tables of `Ui` as `match` functions, `Model.variantName`.
- The golden tests use the host's PNG encoder instead of their own copy.

### Fixed

- **A text field could type letters, digits and the space only** (a browser says `"."`, `"?"`, `"@"` and the toolkit knew the US names `"Period"`, `"Number1"`): no punctuation, nothing a layout makes of Shift, no capital with Caps Lock; found 2026-11-26 in the widget editor.
- **A key before the pointer has been seen is no longer dropped** (`Hit.Dispatcher`): it goes to what is at the origin of the scene, where the root is, so a page that is typed into at once works (it reached nothing until the pointer had moved). The check that said a key "reaches nothing" before any pointer movement said so by mistake and now says what is meant.
- **A widget inside a `ScrollView` can be reached** (`ScrollView.viewNamed`): the transparent area the region answers for was drawn above its content, and a picked shape hides what is under it, so no press got through to a button, a check box or a field in the region. It is below the content now; where there is no content, the region still answers (a press focuses it). Checked: a button in a `ScrollView` is clicked and focused (92 widget checks).
- **Two keys or presses within one frame each meet the state the one before made** (`CanvasHost.Input`): the scene was built once per frame, so Tab, Tab (key repeat, a script, a quick tap) both acted on the state of the frame before and the focus moved once. A key or a press that follows an event that changed the model within the same frame builds the scene again first; the movement of the pointer does not (it comes a thousand times a second). The parameters of `Frame` are called `designW` and `buildScene` now (they hid the host's own state).
- Keys and the wheel go to the handlers of the **current** frame under the pointer (`Hit.Dispatcher`), not to the ones of the frame in which the pointer last moved. Those closed over the state of that frame, so a key (Tab, with the focus of the moment) acted on an old one; it showed as the keyboard focus jumping to the first control.
- Golden tests: the rasterizer applied alpha twice (`Color.withAlpha` multiplies; four call sites also passed `A / 255 * x`): a
  translucent fill came out too transparent, a blur lost 14 % of its coverage, a 1.5 px stroke of alpha 40 was drawn with alpha 6.
  Seven masters were refreshed (three had the bug baked in, four predate the gradient API change); 18 of 18 pass.
- Math tests no longer fail at random: `blend` with a fully transparent background has no colour, `lerp` overflows for operands near
  the Float32 range, the determinant law needs a tolerance that scales with the operands.

### Removed

- The GUI builder (`demo/FSharp.Graphics.GuiBuilder`, its browser module `demo/FSharp.Graphics.Browser`) moved to
  [fsharp-wasm-ide](https://github.com/fsharp-wasm/fsharp-wasm-ide) as the widget editor; its scripted session is a test there. The
  desktop runner no longer lists it (it would be a dependency of an application on this library); `FSharp.Graphics.GuiBuilder.Shots`
  is now `FSharp.Graphics.Shots` and keeps the DSL, widget gallery and CSG showcases.
- `demo/FSharp.Graphics.Browser/Interop.fs` and `tests/FSharp.Graphics.GoldenTests/Png.fs` (copies).
