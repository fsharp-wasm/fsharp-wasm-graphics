namespace FSharp.Graphics.Scene

open FSharp.Math

/// A value on its way to a target: the model says where, this says how it gets there (a sheet that opens, a branch of a tree that unfolds).  The time is `now` of the scene's clock
/// (`ui.Time`), so an ease is kept beside the model and stepped where the scene is built.  A message is no place for it: its handler was made in an earlier frame, and on a page that
/// stood still that frame's time is long past.
type Ease =
    { From: float32
      To: float32
      /// How much of the transition has been shown, in milliseconds.
      Spent: float32
      /// The clock at the last step.
      Seen: float32
      Transition: Transition }

module Ease =
    /// One step counts at most this long (milliseconds), so that a page that stood still, or a tab that was in the background, does not skip the motion that starts now.
    [<Literal>]
    let MaxStep = 50.0f

    /// At rest on a value.
    let still (value: float32) : Ease = { From = value; To = value; Spent = 0.0f; Seen = 0.0f; Transition = Transition.linear 0 }

    let private length (e: Ease) : float32 = e.Transition.DelayMs + e.Transition.DurationMs

    let isDone (e: Ease) : bool = e.Spent >= length e

    /// What to draw.
    let value (e: Ease) : float32 =
        if isDone e then e.To else e.From + (e.To - e.From) * Timeline.progress e.Transition e.Spent

    /// Skip to the end.
    let finish (e: Ease) : Ease = { e with Spent = length e }

    /// One frame at `now` on the way to `target`.  Another target than the one it heads for starts `transition` from the value it has now, so that turning back midway does not jump;
    /// a transition of no duration (reduced motion) arrives at once.
    let towards (transition: Transition) (target: float32) (now: float32) (e: Ease) : Ease =
        let e = if isDone e then e else { e with Spent = e.Spent + Scalar.clamp 0.0f MaxStep (now - e.Seen) }
        if target = e.To then { e with Seen = now }
        else { From = value e; To = target; Spent = 0.0f; Seen = now; Transition = transition }

    /// The scene drawn from `value e`: a host keeps drawing frames until the ease has arrived.
    let frames (e: Ease) (scene: Scene) : Scene =
        if isDone e then scene
        else Animated({ e.Transition with DelayMs = e.Seen - e.Spent + e.Transition.DelayMs }, scene)
