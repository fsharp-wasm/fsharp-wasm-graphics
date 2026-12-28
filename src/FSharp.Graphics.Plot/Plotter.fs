namespace FSharp.Graphics.Plot

open FSharp.Math
open FSharp.Graphics.Scene

/// What a plan was made of.  It is known by reference: the same object again is the same chart.
type private Source =
    | OfSpec of spec: Spec
    | OfFigure of figure: Figure

module private Source =
    let same (a: Source) (b: Source) : bool =
        match a, b with
        | OfSpec x, OfSpec y -> obj.ReferenceEquals(x, y)
        | OfFigure x, OfFigure y -> obj.ReferenceEquals(x, y)
        | _ -> false

/// A chart that moves: it keeps what is shown, and when it is given another spec or figure (or the viewer switches a series off) the marks that stay slide to their new places, new ones
/// grow in and gone ones shrink away.  Pure in the clock: give it the time in milliseconds and it tells what is shown then.
type Plotter() =
    let mutable plan : Plan voption = ValueNone
    let mutable tween = Tween.still Keyframe.empty
    let mutable source : Source voption = ValueNone
    let mutable selected : string[] = [||]

    let take (now: float32) (view: View) (from: Source) (layout: unit -> Plan) : unit =
        selected <- view.Selected
        let same, resized =
            match plan, source with
            | ValueSome p, ValueSome s ->
                let kept = Source.same s from
                (kept && View.same p.View view, kept && obj.ReferenceEquals(p.View.Theme, view.Theme) && p.View.Hidden = view.Hidden)
            | _ -> (false, false)
        if not same then
            let next = layout ()
            tween <-
                if resized then Tween.still next.Target
                else Tween.retarget (if plan.IsSome then Tween.at tween now else Keyframe.empty) next.Target now next.Head.Motion
            plan <- ValueSome next
            source <- ValueSome from

    /// The plan that is shown or on its way.
    member _.Plan : Plan voption = plan

    /// Bring the plotter to this spec and view at time `now`.  The first one grows in from nothing; the same object again does nothing; a resize moves the marks at once.
    member _.Update(now: float32, view: View, spec: Spec) : unit = take now view (OfSpec spec) (fun () -> Plot.plan view spec)

    /// The same for any figure.
    member _.Update(now: float32, view: View, figure: Figure) : unit = take now view (OfFigure figure) (fun () -> figure.Layout view)

    /// The marks and axes as they are at `now`.
    member _.Shown(now: float32) : Keyframe = Tween.at tween now

    /// True until the change has arrived: the host draws a frame every time while it is.
    member _.IsAnimating(now: float32) : bool = plan.IsSome && not (Tween.isDone tween now)

    /// The scene at `now`, with the pointer over the chart (or not).
    member _.Frame(now: float32, pointer: Vec2 option) : Scene =
        match plan with
        | ValueSome p -> Plot.sceneWith selected p (Tween.at tween now) pointer
        | ValueNone -> Empty
