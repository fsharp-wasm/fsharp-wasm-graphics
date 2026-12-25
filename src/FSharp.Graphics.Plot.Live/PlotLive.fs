namespace FSharp.Graphics.Plot.Live

open FSharp.Math
open FSharp.Wasm.Graph
open FSharp.Graphics.Scene
open FSharp.Graphics.Charts
open FSharp.Graphics.Charts.Live
open FSharp.Graphics.Plot

/// A chart of Plot on the data graph.  Its inputs are sources (the clock, the view, the pointer) and the spec, a calc of whatever columns it reads; its output is `Scene`, a calc.
///
/// - an edit that changes what the spec reads runs the spec and the scene: the marks that stay slide to their new places, new ones grow in, gone ones shrink away;
/// - a frame of that animation (`Advance`) runs the scene only, and a chart that has arrived is not run at all;
/// - the pointer, a click (on the legend: a series off or on; on a mark: its data selected) and a resize run the scene (and the layout when the view changed), never the spec.
///
/// `now` is the time of the host's clock in milliseconds (`performance.now`), the same clock that `Advance` is given; the first frame grows in from nothing at `now`.
/// `feed` gives the plotter what is to be shown: it reads the spec or the figure, which is what makes an edit reach the chart.
type LivePlot(doc: Doc, feed: Plotter -> float32 -> View -> unit, theme: Theme, width: float32, height: float32, now: float32) =
    let plotter = Plotter()
    let clock = Source<float32>(doc.Engine, now, fun a b -> a = b)
    let view = Source<View>(doc.Engine, View.make width height theme, fun a b -> View.same a b && a.Selected = b.Selected)
    let pointer =
        Source<Vec2 option>(doc.Engine, None, fun a b ->
            match a, b with
            | None, None -> true
            | Some p, Some q -> p.X = q.X && p.Y = q.Y
            | _ -> false)
    /// The time of the last frame: an edit between two frames starts its animation from here (the clock source says "run the scene", this says what time it is).
    let mutable time = now
    /// True while a frame is owed: the scene was made again since the last `Advance` (an edit, the pointer, a click on the legend, a resize, a frame of the animation) and has not been
    /// handed to the host yet.  The last frame of an animation is one of them: it is worked out by the call that finds the animation over, and drawn after it.
    let mutable owed = true

    /// The chart without handlers.  The clock is read for the dependency only; what time it is, is `time`, which an edit between frames has not moved.
    let content =
        Live.derived doc Empty (fun () ->
            clock.Value |> ignore
            owed <- true
            feed plotter time view.Value
            plotter.Frame(time, pointer.Value))

    let onPointer (p: Vec2 option) : unit =
        pointer.Set p |> ignore
        doc.Engine.Flush() |> ignore

    let onToggle (name: string) : unit =
        view.Set(View.toggle view.Peek name) |> ignore
        doc.Engine.Flush() |> ignore

    let onSelect (names: string[]) : unit =
        view.Set(names |> Array.fold View.select view.Peek) |> ignore
        doc.Engine.Flush() |> ignore

    /// The chart with the handlers of a pointer and of clicks: an item of the legend switches its series (or slice) off and on again, a mark tied to data selects it.
    let scene =
        Live.derived doc Empty (fun () ->
            let c = content.Value
            match plotter.Plan with
            | ValueSome p -> c |> Plot.selecting p (fun () -> plotter.Shown time) onSelect |> Plot.interactive p onPointer onToggle
            | ValueNone -> c)

    /// The scene of the chart: read it after a flush.
    member _.Scene : Calc<Scene> = scene
    /// The chart as the plotter has it (what is shown, the plan): for reading, not for driving.
    member _.Plotter : Plotter = plotter
    member _.Clock : Source<float32> = clock
    member _.View : Source<View> = view
    member _.Pointer : Source<Vec2 option> = pointer

    /// True while a frame is owed: the scene has been made again since the last `Advance` (and is yet to be drawn), or the animation has not arrived.
    member _.Animating : bool = owed || plotter.IsAnimating time

    /// One frame of the animation at `now`.  The answer says that the scene of this frame is to be drawn, and that the host asks for the next frame: it is true for the last frame of an
    /// animation too (the call that finds the animation over has worked out its end, and a host that drew only while the answer was `true` of the call before would never show it), and
    /// false for a chart that has arrived, which costs nothing: the clock stays where it was and no scene is made.
    member _.Advance(now: float32) : bool =
        let due = owed || plotter.IsAnimating time
        time <- now
        if due then
            clock.Set now |> ignore
            doc.Engine.Flush() |> ignore
        // the scene is made now: the frame is the host's to draw, and a chart that has arrived owes no more after it
        owed <- false
        due

    /// Another size for the chart: it moves at once (a resize is not an animation).
    member _.Resize(w: float32, h: float32) : Flushed =
        view.Set { view.Peek with Size = Vec2.create w h } |> ignore
        doc.Engine.Flush()

    /// A series (or the slices of a pie) switched off, or on again.
    member _.Toggle(name: string) : Flushed =
        view.Set(View.toggle view.Peek name) |> ignore
        doc.Engine.Flush()

    /// A name of the data selected (its marks stay lit), or no longer: what one chart is asked for, another can be given.
    member _.Select(name: string) : Flushed =
        view.Set(View.select view.Peek name) |> ignore
        doc.Engine.Flush()

    /// The pointer over the chart (None when it left).
    member _.Hover(p: Vec2 option) : Flushed =
        pointer.Set p |> ignore
        doc.Engine.Flush()

/// Charts on the data graph.
module PlotLive =
    /// The numbers of a column of the document as an array of exactly its length, as a calc: it runs again when the column changed (an append, a write, an undo).
    let values (doc: Doc) (node: int) (field: string) : Calc<float[]> =
        Live.derived doc [||] (fun () ->
            let n = doc.Count(node, field)
            Array.sub (doc.Data(node, field)) 0 n)

    /// A spec that is worked out from what it reads in the document: `f` may read columns (`values`) and other calcs, and runs again when one of them changed.
    let spec (doc: Doc) (f: unit -> Spec) : Calc<Spec> = Live.derived doc Spec.empty f

    /// A chart of a spec on the data graph, `now` being the time of the host's clock.
    let chart (doc: Doc) (spec: Calc<Spec>) (theme: Theme) (width: float32) (height: float32) (now: float32) : LivePlot =
        LivePlot(doc, (fun p t v -> p.Update(t, v, spec.Value)), theme, width, height, now)

    /// The same for a figure that is worked out from the document (a calc, so that it is the same object until what it reads changes).
    let figure (doc: Doc) (figure: Calc<Figure>) (theme: Theme) (width: float32) (height: float32) (now: float32) : LivePlot =
        LivePlot(doc, (fun p t v -> p.Update(t, v, figure.Value)), theme, width, height, now)
