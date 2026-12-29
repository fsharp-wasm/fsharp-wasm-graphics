# Figures

`FSharp.Graphics.Figures` draws what a `Spec` of [Plot](plot.md) cannot say: networks, flows, hierarchies, statistics, maps. Everything is a `Figure` (`View -> Plan` of marks), so it is made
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
the name).  Each name then moves to the place of its own that lies on the fewest links (edges, flows, the bands of a sankey): no name is lost for it, and a line is crossed only where no free place
is clear of it.  Measured 2026-12-29 at 720 × 480 on the mesh of the demo (12 services, 19 calls): 4 to 6 names clear of every link before, 12 after, in the force, layered and circular layouts;
placing took under 0.07 ms there and under 0.25 ms for the other networks of up to 80 links (.NET, without tiered compilation).  Nodes of the force and radial layouts that would cover each other are pushed apart (up to 600 nodes).

## Maps

```fsharp
Atlas.create "Markets" (World.inhabited ())       // or your own: Geo.read "layer" geoJsonOrTopoJson
|> Atlas.projection Projection.equalEarth          // Projection.mercator, Projection.equirectangular, or one record of your own
|> Atlas.values [ "Germany", 41.0; "France", 33.0 ]
|> Atlas.places [ { Name = "Berlin"; At = Geo.at 13.4f 52.52f; Value = 12.0 } ]
|> Atlas.flows [ { From = "Berlin"; To = "Paris"; Value = 3.0 } ]
|> Atlas.figure
```

Areas take a value as colour (one hue, or two where values fall on both sides of zero), places are dots whose area is their value, flows are arcs whose width is theirs. Each mark is tied to
its names, so "Germany" or "Berlin" lights up in every figure of a grid; another projection is the same marks on the move. `Geo.read` takes GeoJSON and TopoJSON and cuts rings at the 180th
meridian and over the poles. The countries of the world (Natural Earth 1:110m, `licenses/world-atlas.txt`) are a project of their own, `FSharp.Graphics.World`: about 108 000 characters that
only a program with a world map carries. Its outline is one string literal longer than an engine builds in place; it needs the compiler of 2026-12-25 or later.

## What it does not do

- 3D and WebGL-scale rendering: there are none. For millions of points use [Charts](charts.md).
- Maps have no tiles, no zoom or pan, and no great circles: a flow is an arc on the flat map and takes the long way where the short one crosses the 180th meridian.
- Flows of a sankey that close a cycle are left out (the description says how many).
- The text widths are estimates (the scene has no font metrics), so a label is placed with some room to spare. The placement does not look at the links of a graph: a name can stand on a line.
- In the browser the figures are the last six tabs of the Plot demo ([plot.md](plot.md)).  The first application that draws them is fsharp-wasm-accounting: money flow, accounts treemap and places map (2026-12-29).

## Tests

`tests/FSharp.Graphics.FiguresTests`: every layout, every family and every layer against what it has to mean (angles are shares, parts lie in their whole, circles do not overlap, a link of a
layered graph runs down), what the figures share (hover, ties, grid, legend, plotter, SVG) the figures of a table, the geo readers, the projections and the maps. 152 checks, 0 failed, under .NET and as WebAssembly GC
(2026-12-25).
