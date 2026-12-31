# Which chart library

All of them make scenes of the scene graph (drawn, picked and read aloud like any widget), run under .NET and as WebAssembly GC, and take their scales, ticks, colours and number formats
from `Charts`.

| you have | use | package |
|---|---|---|
| a report or dashboard chart of a few to a few thousand values: line, area, bar, scatter, pie, radar, gauge, funnel, treemap, waterfall | a `Spec` of [Plot](plot.md) | `FSharp.Graphics.Plot` |
| relations or distributions a `Spec` cannot say: networks, flows, trees, layered statistical and financial charts, grids of cells, maps | a `Figure` of [Figures](figures.md) | `FSharp.Graphics.Figures` (countries: `FSharp.Graphics.World`) |
| more points than the screen has pixels: millions of samples, density maps, candles, rasters, contours | [Charts](charts.md), and its [science charts](science-charts.md) | `FSharp.Graphics.Charts` |
| boxes and links that are the content itself, laid out in layers | `Layered` and `Diagram` of [Diagrams](science-charts.md) | `FSharp.Graphics.Diagrams` |
| data that changes, in a document of the data graph | the binding of the library above (`Live`, `PlotLive`) | `FSharp.Graphics.Charts.Live` |
| a chart that is part of a document somebody authors | a `chart` element, read by [`ChartElement`](plot.md#a-chart-in-a-document) | `FSharp.Graphics.Charts.Live` |
| a chart as a part of a page of `FSharp.Gui`, in the theme's colours | `Chart` and `ChartTheme` | `FSharp.Gui.Charts` (in fsharp-wasm-gui) |

**Where two could do it.** `Plot` and `Figures` share the `Figure` contract (`View -> Plan`), so animation, hover card, legend, selection and SVG export are the same in both and a page may mix
them.  Take `Plot` when the chart is series over an axis or parts of one whole; take `Figures` when it is about who is linked to whom, what contains what, how values are spread, or where they
are.  A `Figure` costs its marks: beyond some thousands, aggregate first or take `Charts`, whose frame costs the pixels.

`Charts` is the engine below `Plot` and `Figures` as well as a library of its own: a scale, a tick, a colour map or a format that is missing goes there, not into a layer above it.
