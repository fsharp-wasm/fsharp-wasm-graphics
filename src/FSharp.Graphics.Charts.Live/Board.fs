namespace FSharp.Graphics.Plot.Live

open System.Collections.Generic
open FSharp.Math
open FSharp.Wasm.Graph
open FSharp.Graphics.Scene
open FSharp.Graphics.Charts
open FSharp.Graphics.Plot

module private Specs =
    /// An axis draws the same; its `Format` is a function and counts only as being there or not.
    let private axis (a: AxisSpec) (b: AxisSpec) : bool =
        a.Title = b.Title && a.Scale = b.Scale && a.Sequence = b.Sequence && a.Min = b.Min && a.Max = b.Max && a.Grid = b.Grid && a.IncludeZero = b.IncludeZero && a.Format.IsSome = b.Format.IsSome

    /// Whether two specs draw the same.  A gap in the data (NaN) is the same as a gap: `Equals`, not `=`, by which a series with one would never equal itself.
    let same (a: Spec) (b: Spec) : bool =
        a.Title = b.Title && a.Subtitle = b.Subtitle && a.Categories = b.Categories
        && a.Series.Length = b.Series.Length && Array.forall2 (fun (x: Series) (y: Series) -> x.Equals y) a.Series b.Series
        && a.Annotations.Length = b.Annotations.Length && Array.forall2 (fun (x: Annotation) (y: Annotation) -> x.Equals y) a.Annotations b.Annotations
        && axis a.X b.X && axis a.Y b.Y && axis a.Y2 b.Y2
        && a.Stacking = b.Stacking && a.Horizontal = b.Horizontal && a.Legend = b.Legend
        && a.Hole = b.Hole && a.Start = b.Start && a.Sweep = b.Sweep && a.Style = b.Style && a.Motion = b.Motion

type private Entry(doc: Doc, first: Spec, theme: Theme, w: float32, h: float32, now: float32) =
    let spec = Source<Spec>(doc.Engine, first, Specs.same)
    let chart = PlotLive.chart doc (PlotLive.spec doc (fun () -> spec.Value)) theme w h now

    member _.Chart : LivePlot = chart

    member _.Scene(figure: Spec, theme: Theme, w: float32, h: float32) : Scene =
        spec.Set figure |> ignore
        let view = chart.View.Peek
        if view.Size.X <> w || view.Size.Y <> h || view.Theme <> theme then
            chart.View.Set { view with Size = Vec2.create w h; Theme = theme } |> ignore
        doc.Engine.Flush() |> ignore
        chart.Scene.Value

/// The charts of a page that is built anew from its model: the page says what each shows, a `Spec`, every time it is built.  A chart whose numbers are others is laid out again and its
/// marks move to their new places; one that says the same costs nothing.  The page keeps one board beside its model.
type ChartBoard() =
    let doc = Doc(1)
    let charts = Dictionary<string, Entry>()
    let mutable time = 0.0f

    /// The scene of the chart `key` showing `figure` in a box of `w` by `h`.  It answers the pointer (the card of a mark) and clicks (an item of the legend switches its series)
    /// itself.  A chart grows in when it is first shown.
    member _.Scene(key: string, figure: Spec, theme: Theme, w: float32, h: float32) : Scene =
        match charts.TryGetValue key with
        | true, entry -> entry.Scene(figure, theme, w, h)
        | _ ->
            let entry = Entry(doc, figure, theme, w, h, time)
            charts.[key] <- entry
            entry.Scene(figure, theme, w, h)

    /// The chart of a key once it has been shown, for reading what it draws.
    member _.Chart(key: string) : LivePlot option =
        match charts.TryGetValue key with
        | true, entry -> Some entry.Chart
        | _ -> None

    /// One frame at `now` (the host's clock in milliseconds): true when the page is to be drawn again.  A board at rest costs nothing.
    member _.Advance(now: float32) : bool =
        time <- now
        // every chart takes the frame: stopping at the first that moves would leave the later ones standing
        let mutable due = false
        for entry in charts.Values do
            due <- entry.Chart.Advance now || due
        due
