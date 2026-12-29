namespace FSharp.Graphics.Scene

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives

/// Picking and event routing over a *resolved* scene.
///
/// Identity: the scene is immutable and rebuilt every frame, so handler closures are new
/// objects each time. A target is therefore identified by its structural path (child indices
/// from the root), which is stable across rebuilds as long as the tree shape is - the same
/// idea as key-less reconciliation in React / Elm's virtual DOM.
module Hit =

    [<Struct>]
    type Target = { Id: int; Handler: InputEvent -> bool; ToLocal: Mat3x2; Cursor: CursorKind voption }

    let private contains (p: Vec2) (r: Rect) = Rect.contains p r

    /// `toLocal` maps window coordinates into the current node's local space (accumulated inverse of
    /// the enclosing transforms); handlers receive pointer positions in *their own* local space.
    let rec private collect (s: Scene) (p: Vec2) (toLocal: Mat3x2) (path: int) (acc: ResizeArray<Target>) : bool =
        let child i c = collect c p toLocal (path * 31 + i + 1) acc
        match s with
        | Empty | Text _ -> false
        | Shape sh ->
            let slack =
                match sh.Stroke with
                | Some st -> st.Width * 0.5f
                | None    -> 0.0f
            (Shapes.toSdf sh).Sdf p <= slack
        | GlyphRun(_, _, _, _, b) -> contains p b
        | Image(_, r, _) -> contains p r
        | Group cs | Stack(_, cs) ->
            // topmost (last drawn) child wins; stop at the first hit
            let arr = List.toArray cs
            let mutable hit = false
            let mutable i = arr.Length - 1
            while not hit && i >= 0 do
                hit <- child i arr.[i]
                i <- i - 1
            hit
        | Scene.Clip(r, c) -> contains p r && child 0 c
        | Transform(m, c) ->
            match Mat3x2.invert m with
            | Some inv -> collect c (Mat3x2.transformPoint inv p) (Mat3x2.multiply toLocal inv) (path * 31 + 1) acc
            | None -> false
        | Reactive(h, c) ->
            let id = path * 31 + 7
            let hit = collect c p toLocal id acc
            if hit then acc.Add { Id = id; Handler = h; ToLocal = toLocal; Cursor = ValueNone }
            hit
        // a cursor is a region of its own that takes no event: the pointer over it shows the cursor (innermost first, like a handler)
        | Cursor(k, c) ->
            let id = path * 31 + 11
            let hit = collect c p toLocal id acc
            if hit then acc.Add { Id = id; Handler = (fun _ -> false); ToLocal = toLocal; Cursor = ValueSome k }
            hit
        | Padding(_, c) | Opacity(_, c) | Semantic(_, c) | Animated(_, c) | Blur(_, c)
        | ColorFilter(_, c) | BlendMode(_, c) | Mask(_, c) -> child 0 c

    /// Reactive targets under `p`, innermost first (bubbling order).
    let pick (scene: Scene) (p: Vec2) : Target[] =
        let acc = ResizeArray<Target>()
        collect scene p Mat3x2.identity 17 acc |> ignore
        acc.ToArray()

    /// Stateful router: hover tracking (enter/leave), press capture, bubbling until handled.
    type Dispatcher() =
        let mutable hover   : Target[] = [||]
        let mutable pressed : Target[] = [||]
        /// Where the pointer was last seen: keys and the wheel go to what is there in the scene of the moment.  Before it has been seen (a page that is
        /// typed into at once) that is the origin of the scene, where its root is.
        let mutable pointer : Vec2 voption = ValueNone
        /// Where the button went down, while it is down; and whether the pointer is over the scene at all (it is not after it left the canvas).
        let mutable pressAt : Vec2 voption = ValueNone
        let mutable inside = false

        let has (ts: Target[]) (t: Target) = ts |> Array.exists (fun x -> x.Id = t.Id)
        /// Express pointer positions in the target's own coordinate space.
        let local (t: Target) (evt: InputEvent) =
            let f p = Mat3x2.transformPoint t.ToLocal p
            match evt with
            | PointerDown(p, b)  -> PointerDown(f p, b)
            | PointerUp(p, b)    -> PointerUp(f p, b)
            | PointerMove p      -> PointerMove(f p)
            | PointerEnter p     -> PointerEnter(f p)
            | PointerLeave p     -> PointerLeave(f p)
            | other -> other
        let send (t: Target) (evt: InputEvent) = t.Handler (local t evt)
        let bubble (ts: Target[]) (evt: InputEvent) = ts |> Array.exists (fun t -> send t evt)

        /// The innermost `Cursor` of `ts`.  While a button is pressed it is the cursor of what was pressed, and a hand that can grab (`Grab`) has closed on it (`Grabbing`):
        /// the one place that says so, for every widget and every drag.
        let cursorOf (isPressed: bool) (ts: Target[]) : CursorKind =
            match ts |> Array.tryPick (fun t -> match t.Cursor with ValueSome k -> Some k | ValueNone -> None) with
            | Some CursorKind.Grab when isPressed -> CursorKind.Grabbing
            | Some k -> k
            | None -> CursorKind.Default

        /// Ids of the targets currently under the pointer.
        member _.Hover = hover |> Array.map (fun t -> t.Id)

        /// The cursor the pointer shows: that of the innermost `Cursor` it is over, as the scene was when the last event came.
        member _.Cursor : CursorKind = if pressed.Length > 0 then cursorOf true pressed else cursorOf false hover

        /// The same in `scene`, the scene of the moment.  A cursor that depends on the state (the move cross over what is selected, which the click that selects it makes true) changes
        /// with the state, and the pointer has not moved: the router would show the one of the scene the last event met, until the next event.
        member _.CursorIn(scene: Scene) : CursorKind =
            match pressAt, pointer with
            | ValueSome p, _ when pressed.Length > 0 -> cursorOf true (pick scene p)
            | _, ValueSome p when inside -> cursorOf false (pick scene p)
            | _ -> CursorKind.Default

        /// Route one event against the current resolved scene. True if a handler consumed it.
        member _.Handle(scene: Scene, evt: InputEvent) : bool =
            match evt with
            | PointerMove p ->
                pointer <- ValueSome p
                inside <- true
                let now = pick scene p
                for t in hover do if not (has now t) then send t (PointerLeave p) |> ignore
                for t in now   do if not (has hover t) then send t (PointerEnter p) |> ignore
                hover <- now
                // implicit capture: while pressed, the press target keeps receiving moves (drags)
                bubble (if pressed.Length > 0 then pressed else now) evt
            | PointerDown(p, _) ->
                pointer <- ValueSome p
                inside <- true
                pressAt <- ValueSome p
                pressed <- pick scene p
                bubble pressed evt
            | PointerUp(p, _) ->
                pointer <- ValueSome p
                // the press target keeps the pointer until release (implicit capture)
                let ts = if pressed.Length > 0 then pressed else pick scene p
                pressed <- [||]
                bubble ts evt
            // The handlers of THIS frame under the pointer, not the ones that were there when the pointer last moved: those closed over the state of that frame (the focus, a
            // text), and a key pressed since would act on it.
            | Scroll _ | KeyDown _ | KeyUp _ | TextInput _ ->
                let there = pick scene (match pointer with ValueSome p -> p | ValueNone -> Vec2.Zero)
                // the keyboard is not the pointer's: where nothing is under it any more (a window made smaller, a device turned) keys and text go to the root; the wheel does not
                let targets = match evt with Scroll _ -> there | _ when there.Length = 0 -> pick scene Vec2.Zero | _ -> there
                bubble targets evt
            // the pointer left the scene (the host says so, as the pointer leaves the canvas): what was under it is left, and nothing is under it until it moves in again
            | PointerLeave p ->
                for t in hover do send t (PointerLeave p) |> ignore
                hover <- [||]
                inside <- false
                false
            | PointerEnter _ -> false
