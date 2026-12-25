# Figures

`FSharp.Graphics.Figures` draws what a `Spec` of [Plot](plot.md) cannot say: networks, flows, hierarchies, statistics. Everything is a `Figure` (`View -> Plan` of marks), so it is made
once and gets the rest for nothing. It runs under .NET and as WebAssembly GC.

## What every figure shares

| property | how |
|---|---|
| animation | marks are joined by key between two plans: a force graph becomes a tree, a sunburst a treemap, by the same nodes moving (`Plotter`) |
| hover card | `Mark.Tip`; the mark nearest the pointer, or every mark of a category |
| linked highlight | `Mark.Ties` names the data a mark is about: pointing at a node lights its links and neighbours, and the same name in every other figure of a grid |
| selection | `View.Selected`, names of data; `Plot.selecting` toggles one by a click, `LivePlot.Select` sets it |
| legend | `View.Hidden`, one click switches a group or a series off in every part of a grid |
| composition | `Figure.grid title columns figures`, also of grids |
| live data | `PlotLive.figure doc calc theme width height now`: the figure is a calc of the data graph |
| description | `Head.Says`, the text for assistive technology |
| export | `Svg.document width height font (Plot.scene plan plan.Target None)`; gradient and clip ids are named after their content, so documents can stand in one page |

## The families

```fsharp
open FSharp.Graphics.Figures

// graphs: a network (FSharp.Wasm.Frame), a layout, what colour and size say
Graph.create net |> Graph.layout Layouts.force |> Graph.groups Graph.communities |> Graph.sizes Graph.pageRank |> Graph.figure

// flows
Flow.sankey "Funnel" net          // Flow.chord, Flow.matrix

// hierarchies: Hierarchy and the values of its leaves
Tree.sunburst "Sales" tree values // Tree.icicle, Tree.treemap, Tree.circles

// cartesian charts as layers in one frame
Chart.create "Latency"
|> Chart.categories [ "control"; "A"; "B" ]
|> Chart.add (Layer.boxes "quartiles" samples)
|> Chart.add (Layer.swarm "samples" samples)
|> Chart.figure

// grids
Grid.heatmap "Load" days hours values   // Grid.calendar, Grid.parallel'
```

Layouts: `force` (Fruchterman and Reingold with a Barnes-Hut tree), `circular`, `grid`, `tree`, `radial`, `layered`, `layeredAcross` (Sugiyama of `FSharp.Graphics.Diagrams`), `arc`. A layout
is a value `{ Place: Network -> Vec2[]; ... }`: one of your own is one more. The layouts are deterministic.

Layers: `line`, `trend`, `movingAverage`, `points`, `regression`, `band`, `rule`, `histogram`, `density`, `boxes`, `violins`, `swarm`, `candles`, `dumbbells`, `stream`. A `Layer` is a record
of its extent and a function to marks; one of your own is one more.

Data: `Tables.series`, `Tables.columns`, `Tables.pivot`, `Tables.samples`, `Tables.facet` read a `Table`; `Network.ofTable` and `Table.hierarchy` of the data layer give graphs and trees.
The measures (components, communities, PageRank, betweenness, shortest paths) are `FSharp.Wasm.Frame.Network`.

Labels do not cover each other: `Kit.declutter` gives each, the important ones first, the first free place beside its mark, and leaves out those that have none (the hover card still says
the name). Nodes of the force and radial layouts that would cover each other are pushed apart (up to 600 nodes).

## What it does not do

- Geographic maps, 3D, and WebGL-scale rendering: there are none. For millions of points use [Charts](charts.md).
- Flows of a sankey that close a cycle are left out (the description says how many).
- The text widths are estimates (the scene has no font metrics), so a label is placed with some room to spare. The placement does not look at the links of a graph: a name can stand on a line.
- In the browser the figures are the last five tabs of the Plot demo ([plot.md](plot.md)); no application of the platform draws one yet (2026-12-25); a dashboard of an application is the first consumer it needs.

## Tests

`tests/FSharp.Graphics.FiguresTests`: every layout, every family and every layer against what it has to mean (angles are shares, parts lie in their whole, circles do not overlap, a link of a
layered graph runs down), what the figures share (hover, ties, grid, legend, plotter, SVG) and the figures of a table. 115 checks, 0 failed, under .NET and as WebAssembly GC
(2026-12-25).
