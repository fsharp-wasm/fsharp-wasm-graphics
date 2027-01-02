# Plot

`FSharp.Graphics.Plot` is the library for the charts of a report or a dashboard: the sort that Chart.js or Plotly draws, with a few to a few thousand marks, a legend, a hover card and
an animation when the data changes. Thirteen kinds of chart are described by one `Spec`; a layout turns it into marks (rectangles, arcs, dots, lines, bands, polygons, labels) as plain
numbers; the marks are drawn as an ordinary scene of the scene graph. It runs under .NET and as WebAssembly GC, and the same file is the test of both.

For the other end of the scale (a line of ten million samples, a density map of five million points) use [`FSharp.Graphics.Charts`](charts.md): its pyramids answer a pixel column in
O(log n). Plot takes its scales, ticks, colours and number formats from there and does not repeat them.

## A chart

A chart is a value, built by pipes:

```fsharp
open FSharp.Graphics.Plot

let revenue =
    Plot.create
    |> Plot.title "Revenue" |> Plot.subtitle "in million EUR"
    |> Plot.categories [ "Q1"; "Q2"; "Q3"; "Q4" ]
    |> Plot.bars "2025" [ 4.2; 6.1; 5.3; 7.8 ]
    |> Plot.bars "2026" [ 5.0; 6.9; 6.4; 9.1 ]
    |> Plot.line "Target" [ 5.0; 6.0; 7.0; 8.0 ] |> Plot.smooth
    |> Plot.annotate (HLine(6.0, "Break even", Color.hex 0xF59E0Bu))

let view  = View.make 720.0f 420.0f theme          // the size, the colours and what the viewer switched off
let plan  = Plot.plan view revenue                 // the layout: marks, axes, legend
let scene = Plot.scene plan plan.Target None       // the scene, with no pointer over it
```

`Plot.scene` is a scene like any other: `Group`, `Shape`, `Text`, wrapped in a `Semantic` node that says what the chart shows (`Plot.describe`) for assistive technology. The kind of the first
series says what sort of chart it is; a bar and a line series in one spec are a combo chart, and `Plot.onSecondary` puts a series on a second value axis.

| Kind | Builder | Notes |
|---|---|---|
| Line, step, smooth line | `line`, `lineXY`, `smooth`, `stepped` | `lineXY` has numeric (or time) x; `smooth` is a monotone cubic spline, it does not overshoot the data |
| Area | `area`, `areaXY`, `stacked`, `percent` | |
| Bar, column | `bars`, `horizontal`, `stacked`, `percent`, `group` | grouped by default; `group` puts series that stack together side by side with others |
| Scatter, bubble | `scatter`, `bubble` | the area of a bubble is its size |
| Waterfall | `waterfall name changes totals` | changes from one category to the next; `totals` says which bars are sums |
| Pie, donut | `pie`, `donut`, `hole`, `sweep` | a slice that is switched off in the legend leaves the circle to the others |
| Polar area | `polar` | the radius is the value |
| Radar | `radar` | one polygon a series, the categories are the axes |
| Gauge | `gauge name value lo hi` | several gauges are rings, the first outermost |
| Funnel | `funnel` | |
| Treemap | `treemap` | squarified; the categories name the leaves |

Axes are `Plot.xAxis`, `yAxis`, `y2Axis` (title, minimum, maximum, linear, logarithmic or time scale, a function that makes the text of a tick, grid on or off); annotations are horizontal
and vertical lines and a band; `Plot.style` sets the gradient, the corner of a bar, a glow around lines and dots, and the gap between bars; `Plot.legend` puts the legend on a side or removes it.

## Animation

A chart that is given another spec does not draw again: it moves.

```
spec ─ layout ─▶ marks as numbers ─ tween ─▶ the marks at time t ─ draw ─▶ scene
```

Every mark has a key (`bar/2025/Q3`, `line/Target`, `slice/B`). When the spec changes, the layout of the new spec is joined with what is shown by key: a mark in both slides to its new
place, a new one grows in from its `Origin` (a bar from the baseline, a slice from the start angle, a dot from nothing) with its alpha rising, a gone one shrinks back to its origin and fades.
Numbers are blended, colours are blended, a line is resampled so that a line of five points can become a line of nine. Entrances are staggered in the order of the data (`Motion.stagger`).
The domains of the axes are blended too, so the scale does not jump while the bars move.

A change that arrives while another is under way starts from where the chart is, not from where it was going: the shown frame is the start of the next tween. A resize does not animate (a
chart that is being dragged to another size should follow the pointer).

`Plotter` keeps all of that for one chart and is pure in the clock:

```fsharp
let plotter = Plotter()
plotter.Update(now, view, spec)             // the first spec grows in from nothing; the same spec object does nothing
let scene = plotter.Frame(now, pointer)     // the scene at `now`
if plotter.IsAnimating now then requestAnimationFrame ()
```

`now` is the time in milliseconds. Nothing in Plot reads a clock; the host gives it, which is also why the tests run the whole animation in a loop with no waiting.

## Pointer and legend

**Axis labels** are measured and keep apart (`Axis` of `FSharp.Graphics.Charts`, which draws the axes of both chart libraries): a sequence (periods and numbers, `Axis.sequence`; `Sequence` of the `AxisSpec` overrides it) stays level and is written one in several where it does not fit; names that are all wanted are slanted where they do not, one in several where even that is
too close, and cut in the middle when very long.  Give the view the host's text engine (`{ view with Text = engine }`) so that the real font measures them; without one a glyph counts as 0.58 of the text size.

`Plot.hover plan shown p` says what is under a point: the nearest mark (lines, dots, bubbles, slices) or every mark of the category the pointer is over (bars, areas), with its card: a title, the
name and value of each series. `Plot.scene` draws the card and lights the marks. `Plot.interactive plan onPointer onToggle scene` wraps a scene with the handlers: the pointer is reported (and
`None` when it leaves), and a click on an item of the legend reports its name. What the application does with them is its own: keep the pointer for `scene` and the names that are off in
`View.Hidden` (`View.toggle`), and the chart moves as the legend says. A hover changes the scene through the data graph, not through the handler (which answers `false`: nothing was
consumed), so a host that draws only what changed must be told: `host.Invalidate()` after a pointer event, as the demo does.

The labels of an annotation (`Break even`) are drawn in front of the marks, in a pill that is kept inside the plot, so that a bar does not cover them; the readings of the rings of a gauge sit
beside their ring.

## On the data graph

Plot does not know the data graph of fsharp-wasm-core. `PlotLive`, in the package `FSharp.Graphics.Charts.Live`, binds a chart to it the way `Live` of the same package binds the science charts:

```fsharp
open FSharp.Graphics.Plot.Live

let ys    = PlotLive.values doc node "revenue"                       // a column as a calc
let spec  = PlotLive.spec doc (fun () -> Plot.create |> Plot.bars "Revenue" ys.Value)
let chart = PlotLive.chart doc spec theme 720.0f 420.0f now          // a LivePlot

// every animation frame of the host
let owed = chart.Advance now                 // true: this frame is to be drawn (the last frame of an animation too)
host.Frame(nowMs, owed, 0.0f, fun _ _ -> chart.Scene.Peek)
```

- The clock, the view and the pointer are sources, the spec and the scene are calcs. An **edit** of the column (an append, a write, an undo, a patch that came from another place) runs the spec
  and the scene, and the chart slides to the new data. A **frame** runs the scene only. A chart that has **arrived** is not run at all: `Advance` does nothing for it, the clock stays where it was,
  and it answers `false`.
- `Advance` answers whether a frame is **owed**: the scene was made again since the last call (an edit, the pointer, a click on the legend, a resize, a frame of the animation) and has not
  been handed to the host, or the animation has not arrived. The last frame of an animation is owed too: the call that finds the animation over works out its end, and a host that drew only while
  the answer of the call before was `true` would never show it (the chart would stay a sub-pixel short of where it belongs). `Animating` asks the same without making a frame.
- The pointer, a click on the legend and a resize run the scene and, when the view changed, the layout. They never run the spec.
- `Hover`, `Toggle` and `Resize` flush the graph and answer with what the flush did (`Flushed`: calcs reached, run, changed), so a host can see what an interaction costs.
- An edit between two frames starts its animation from the time of the last frame; an edit in the middle of an animation goes on from where the chart is.

## In the browser

`demo/FSharp.Graphics.Browser.Plot` is the demo of fsharp-wasm-runtime (`demos/plot`): nine charts and six tabs of [figures](figures.md). The charts (revenue with a target line and an annotation, visitors as lines, areas and steps, two axes, bubbles,
a donut with a legend, a radar, rings of utilisation, a cash flow as a waterfall, and a stream), a document with the data of each, a button that writes new data (and one that undoes it, with the
inverse patch of the data graph), and a stream that appends a sample every 0.8 seconds. Every one of them is a `LivePlot`.

On 2026-12-25 the demo's frame plumbing was made about figures (a `Spec` is one kind of them): with `?fullframes` the eight charts that do not stream are pixel for pixel what they were, and
`tests/e2e/plot.mjs` (40 checks, the five new tabs among them) passes; the median frame was 0.4 ms (95th percentile 0.7 ms).

The page asks the host for a frame only where the chart owes one (`Advance`), so a chart at rest draws nothing, and a frame that is drawn repaints the regions that differ (`CanvasHost`, `Damage`).
`tests/e2e/plot.mjs` of fsharp-wasm-runtime drives it in headless Chromium and counts the calls that put ink on the canvas. Measured 2026-12-05 (35 checks, 3 runs, 0 failed): every kind draws
in many colours; a chart that has arrived makes **0** such calls in one second; one that moves makes thousands; the stream delivers 4 to 7 samples in 4.5 seconds as edits that each run the spec
and the scene and nothing else (`sample: 6 of 6 calcs ran, 6 changed`); the callback of a frame takes 0.4 to 0.5 ms (95th percentile 0.6 to 0.9 ms; headless Chromium rasterises in software, so the
browser's own share is for this configuration only).

One thing a test cannot ask of the browser: a frame that repaints only a region clips to it, and this Chromium rasterises an antialiased polygon that crosses the edge of a clip a little
differently from one that does not (reproduced 2026-12-05 in a page of twenty lines, without any code of ours: a thin ribbon, 40 to 167 pixels, up to 41 of 255 in a channel). After a legend click
and its undo, the picture is the one that was there except for 333 of 720 000 pixels on the edge of the line (195 after an undo of new data), none of them far from what it was; `?fullframes` draws
every frame whole and the pictures are identical. The test judges "the same picture" by that tolerance (`drift`), not by a hash.

On 2026-12-25 `tests/e2e/plot.mjs` (41 checks, the map among the tabs) passes with no failure; the median frame was 0.5 ms (95th percentile 0.9 ms).

## Figures

A chart of a `Spec` is one of many things that lay themselves out as marks. A `Figure` is `{ Layout: View -> Plan }`; `PlotLive`, the `Plotter`, the hover card, the legend, the selection,
`Figure.grid` and the SVG export work on any of them. The graphs, hierarchies and statistical charts built on this are in [figures.md](figures.md).

## What it does not do

- Plot is for thousands of marks, not millions. A line of a million samples is a `Pyramid` of the Charts library.
- A polyline with a gap (a `NaN` in the values) is drawn through the gap.
- Bars are categorical. A bar chart over a numeric or time x (a histogram with real bin edges) is a `Histogram` of the Charts library.
- The layout of a chart is made again when the spec or the view changes; it is not incremental inside one chart. For a chart of a few thousand marks that is a frame's work; for more, the
  scene graph's own caching (`Memo`) is where to look.
- The legend is drawn, and its clicks are reported; which series are off is the application's state (`View.Hidden`).

## A chart in a document

A chart that is part of a document is data in its tree (`FSharp.Wasm.Info`, `docs/document-model.md` of fsharp-wasm-core): an element `chart` with `series`, `axis` and `note` children that
**names** its data.  `ChartElement`, in `FSharp.Graphics.Charts.Live`, reads it into a `Spec`; who holds the data resolves the names, so it may be a sheet, a table or a column of the document.

```
chart    of="plot" title subtitle stacking horizontal legend hole start sweep
  series title kind x="#data!A2:A13" y="#data!B2:B13" size totals curve group secondary labels color
  axis   which="x|y|y2" title scale min max format="number|fixed:0..9|percent|si|date" grid zero
  note   kind="hline|vline|band" value hi label color
```

```fsharp
let data : ChartData = fun reference -> ...                  // Some atoms of the range, None when it leads nowhere
let spec, problems = ChartElement.spec data element          // what can be drawn is; every fault is named
let chart, problems = ChartElement.chart doc node data theme 720.0f 420.0f now   // a LivePlot: a changed cell animates it
```

`x` are the names of the categories, except where the chart has a scale for its x axis or the series is a scatter or a bubble: there they are numbers.  An empty cell is a gap.  `totals` marks the
bars of a waterfall that show a total (non-zero).  `percent` shows a fraction as percent.  Style, motion and theme colours are the host's; `color="#rrggbb"` is an authored colour.

### On paper

`ChartElement.draw` is the `draw` of `PdfWrite.renderDrawn` (fsharp-wasm-core): the chart of a document reaches its PDF as shapes and text, laid out as on a screen and set in points.

```fsharp
let bytes = PdfWrite.renderDrawn (ChartElement.draw PdfWrite.advances (Theme.light font) data) title Flow.Setting.a4 pictures document
```

The first argument of `draw` is the widths of the paper's fonts, which align its text.  `Paper.boxes` does the same for any scene.  Turned text (the title of a value axis) is turned on paper too.
Paper has no alpha, so a translucent colour is mixed with the ground and a gradient with itself; images are left out; a clip cuts shapes, and a text whose middle it hides is left out.

## Tests

`tests/FSharp.Graphics.PlotTests`: the builder, the scales, and a layout of every kind checked against what it has to mean (a bar is as high as its value, the slices of a pie add up to the
circle, the areas of a treemap are the values; 40 random treemaps), the tween against its definition (the start is what was shown, the end is the target, an interrupted change goes on from where it
is), hover, the plotter, and a fuzz that lays out and draws every kind of chart, and the awkward specs (an empty one, all zeros, a single value, a constant, negative values, values of 1e12 and
of 1e-9, series of different lengths, `NaN` and infinity), at three sizes (the smallest 60 by 40) and at four moments of the entrance with the pointer over the chart, checking that every
number is finite, every alpha is in [0, 1] and every chart has a plot. 157 checks, 0 failed, under .NET and as WebAssembly GC (2026-12-05).

`tests/FSharp.Graphics.PlotLiveTests`: a chart on a document is checked against the chart of the same data laid out in one piece, and the engine's counts say what an edit, a frame, the pointer
and an idle chart cost; a resize moves at once and owes one frame. 49 checks, 0 failed, under .NET and as WebAssembly GC (2026-12-05).
