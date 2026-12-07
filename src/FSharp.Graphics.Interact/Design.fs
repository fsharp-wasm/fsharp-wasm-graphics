namespace FSharp.Graphics.Interact

open FSharp.Math

// The editing of a free-form surface (a layout, a process picture, a poster): what a designer does with the pointer, as pure geometry.  The application owns the document and what an
// item is; here an item is an id and a rectangle in the surface's own space (the "world"), the pointer is given in that space too (`Viewport.toWorld` turns a window position into
// it), and every function answers with new rectangles that the application writes into its document as one step of its log.  No scene graph, no DOM, no canvas: the widget editor and
// the SCADA editor use the same code, under .NET and as WebAssembly GC.

/// One thing on a surface: the application's id and its place.
type Item = { Id: int; Bounds: Rect }

/// Which part of the surface a window shows: `screen = world * Zoom + Pan`, with the window's own corner as the origin.
type Viewport = { Zoom: float32; Pan: Vec2 }

module Viewport =

    let minZoom = 0.1f
    let maxZoom = 8.0f

    let identity : Viewport = { Zoom = 1.0f; Pan = Vec2.zero }

    let toScreen (v: Viewport) (p: Vec2) : Vec2 = Vec2.create (p.X * v.Zoom + v.Pan.X) (p.Y * v.Zoom + v.Pan.Y)
    let toWorld (v: Viewport) (p: Vec2) : Vec2 = Vec2.create ((p.X - v.Pan.X) / v.Zoom) ((p.Y - v.Pan.Y) / v.Zoom)

    let rectToScreen (v: Viewport) (r: Rect) : Rect = Rect.create (r.X * v.Zoom + v.Pan.X) (r.Y * v.Zoom + v.Pan.Y) (r.W * v.Zoom) (r.H * v.Zoom)

    /// The part of the surface that a window of this size shows.
    let visible (view: Vec2) (v: Viewport) : Rect = Rect.create (-v.Pan.X / v.Zoom) (-v.Pan.Y / v.Zoom) (view.X / v.Zoom) (view.Y / v.Zoom)

    let panBy (d: Vec2) (v: Viewport) : Viewport = { v with Pan = Vec2.add v.Pan d }

    /// Zoom by `factor` about a point of the window: the point of the surface under it stays under it.
    let zoomAt (anchor: Vec2) (factor: float32) (v: Viewport) : Viewport =
        let z = Scalar.clamp minZoom maxZoom (v.Zoom * factor)
        let w = toWorld v anchor
        { Zoom = z; Pan = Vec2.create (anchor.X - w.X * z) (anchor.Y - w.Y * z) }

    /// The zoom a wheel makes of `notches` (positive in): 12 % a notch, and a notch in followed by a notch out is where it began.
    let wheelFactor (notches: float32) : float32 = if notches >= 0.0f then 1.0f + 0.12f * notches else 1.0f / (1.0f - 0.12f * notches)

    /// The stops of the zoom menu and of the keyboard (Ctrl and plus, Ctrl and minus): the next one above or below the current zoom.
    let stops : float32 list = [ 0.1f; 0.25f; 0.5f; 0.75f; 1.0f; 1.5f; 2.0f; 3.0f; 4.0f; 8.0f ]

    let stepZoom (up: bool) (zoom: float32) : float32 =
        let eps = 0.001f
        if up then (match stops |> List.tryFind (fun s -> s > zoom + eps) with Some s -> s | None -> maxZoom)
        else (match stops |> List.rev |> List.tryFind (fun s -> s < zoom - eps) with Some s -> s | None -> minZoom)

    /// The viewport that shows `content` whole, centred in a window of `view`, with `margin` around it.  A zoom above 1 is never made for a fit: a small design stays its size.
    let fit (view: Vec2) (margin: float32) (content: Rect) : Viewport =
        let aw = Scalar.max' 1.0f (view.X - 2.0f * margin)
        let ah = Scalar.max' 1.0f (view.Y - 2.0f * margin)
        let z = Scalar.clamp minZoom 1.0f (Scalar.min' (aw / Scalar.max' 1.0f content.W) (ah / Scalar.max' 1.0f content.H))
        { Zoom = z
          Pan = Vec2.create ((view.X - content.W * z) * 0.5f - content.X * z) ((view.Y - content.H * z) * 0.5f - content.Y * z) }

    /// The viewport at `zoom`, centred on a point of the surface.
    let centred (view: Vec2) (zoom: float32) (world: Vec2) : Viewport =
        { Zoom = zoom; Pan = Vec2.create (view.X * 0.5f - world.X * zoom) (view.Y * 0.5f - world.Y * zoom) }

/// The eight handles of a selection's frame.
type Handle =
    | NW
    | N
    | NE
    | E
    | SE
    | S
    | SW
    | W

module Handle =

    let all : Handle list = [ NW; N; NE; E; SE; S; SW; W ]
    let corners : Handle list = [ NW; NE; SE; SW ]
    /// What an element that has a width of its own and no height (a button, a slider) offers: the two sides.
    let sides : Handle list = [ W; E ]

    /// -1 for a handle on the left edge, 1 on the right, 0 on neither.
    let private sx (h: Handle) : int =
        match h with
        | NW | W | SW -> -1
        | NE | E | SE -> 1
        | N | S -> 0

    /// -1 for a handle on the top edge, 1 on the bottom, 0 on neither.
    let private sy (h: Handle) : int =
        match h with
        | NW | N | NE -> -1
        | SW | S | SE -> 1
        | W | E -> 0

    let isCorner (h: Handle) : bool = sx h <> 0 && sy h <> 0

    /// Where the handle sits on a frame.
    let position (r: Rect) (h: Handle) : Vec2 =
        let x = match sx h with -1 -> r.X | 1 -> r.X + r.W | _ -> r.X + r.W * 0.5f
        let y = match sy h with -1 -> r.Y | 1 -> r.Y + r.H | _ -> r.Y + r.H * 0.5f
        Vec2.create x y

    /// The direction a handle resizes in, for the cursor: 0 sideways, 1 up and down, 2 along the diagonal from top left to bottom right, 3 along the other one.
    let axis (h: Handle) : int =
        match h with
        | W | E -> 0
        | N | S -> 1
        | NW | SE -> 2
        | NE | SW -> 3

    /// The frame after the handle was dragged by `delta` (in the space of the frame): the edges of the handle move and the opposite ones stay.  `keepAspect` keeps the shape of the start
    /// (a corner follows the larger change, a side scales the other axis about the middle), `fromCentre` moves the opposite edges the other way by the same amount.  A frame is never smaller than
    /// `minSize`: past that the handle stops, as the edge does not turn over.
    let resize (minSize: float32) (keepAspect: bool) (fromCentre: bool) (start: Rect) (delta: Vec2) (h: Handle) : Rect =
        let mx = float32 (sx h)
        let my = float32 (sy h)
        let k = if fromCentre then 2.0f else 1.0f
        let w1 = if mx = 0.0f then start.W else Scalar.max' minSize (start.W + mx * delta.X * k)
        let h1 = if my = 0.0f then start.H else Scalar.max' minSize (start.H + my * delta.Y * k)
        let w2, h2 =
            if keepAspect && start.W > 0.0f && start.H > 0.0f then
                let s0 = if mx = 0.0f then h1 / start.H elif my = 0.0f then w1 / start.W else Scalar.max' (w1 / start.W) (h1 / start.H)
                let s = Scalar.max' s0 (Scalar.max' (minSize / start.W) (minSize / start.H))
                start.W * s, start.H * s
            else w1, h1
        let cx = start.X + start.W * 0.5f
        let cy = start.Y + start.H * 0.5f
        let around (m: float32) (start0: float32) (size0: float32) (size: float32) (c: float32) : float32 =
            // the edge opposite to the handle stays where it was; with no handle on this axis the frame grows about its middle (aspect lock) or stays (a side handle)
            if fromCentre then c - size * 0.5f
            elif m > 0.0f then start0
            elif m < 0.0f then start0 + size0 - size
            elif keepAspect then c - size * 0.5f
            else start0
        Rect.create (around mx start.X start.W w2 cx) (around my start.Y start.H h2 cy) w2 h2

    /// The same change of frame applied to a rectangle inside it: the rectangle keeps its place and size relative to the frame, so a selection of several things scales as one.
    let scaleInto (before: Rect) (after: Rect) (r: Rect) : Rect =
        let sxf = if before.W <= 0.0f then 1.0f else after.W / before.W
        let syf = if before.H <= 0.0f then 1.0f else after.H / before.H
        Rect.create (after.X + (r.X - before.X) * sxf) (after.Y + (r.Y - before.Y) * syf) (r.W * sxf) (r.H * syf)

/// A line that says why a thing stopped where it did: the edge or the middle of another thing, or of the page, that it lines up with.
type Guide =
    { /// a vertical line at x = `At`, else a horizontal one at y = `At`
      Vertical: bool
      At: float32
      /// the extent along the line
      From: float32
      To: float32 }

module Snap =

    /// How far (in the space of the surface) something is pulled to a guide: the application divides what it wants in pixels by the zoom.
    let reach (zoom: float32) : float32 = 6.0f / zoom

    let private eps = 0.5f

    /// The three lines of a rectangle along an axis: its start, its middle and its end.
    let private lines (lo: float32) (size: float32) : float32 list = [ lo; lo + size * 0.5f; lo + size ]

    let private linesOf (vertical: bool) (r: Rect) : float32 list = if vertical then lines r.X r.W else lines r.Y r.H

    /// The smallest signed distance from one of `mine` to one of `targets`, when it is within `reach`.
    let private nearest (reach: float32) (mine: float32 list) (targets: float32 list) : float32 option =
        let near = [ for m in mine do for t in targets do yield t - m ] |> List.filter (fun d -> abs d <= reach)
        if List.isEmpty near then None else Some (near |> List.minBy (fun d -> abs d))

    let private toGrid (grid: float32) (v: float32) : float32 = if grid > 0.0f then Scalar.round (v / grid) * grid else v

    /// The pull on one axis for the lines `mine`: to a line of another rectangle when one is within `reach`, else to the grid (when there is one).
    let private pull (reach: float32) (grid: float32) (others: Rect list) (vertical: bool) (mine: float32 list) : float32 =
        match mine with
        | [] -> 0.0f
        | first :: _ ->
            match nearest reach mine (others |> List.collect (linesOf vertical)) with
            | Some d -> d
            | None -> if grid > 0.0f then toGrid grid first - first else 0.0f

    /// Two rectangles that share a line draw it once, over the union of what they span.
    let private merged (gs: Guide list) : Guide list =
        gs |> List.fold (fun (acc: Guide list) g ->
            let same (a: Guide) = a.Vertical = g.Vertical && abs (a.At - g.At) <= eps
            if List.exists same acc then
                acc |> List.map (fun a -> if same a then { a with From = Scalar.min' a.From g.From; To = Scalar.max' a.To g.To } else a)
            else acc @ [ g ]) []

    /// The guides of a placed rectangle: a line wherever one of its lines is on a line of another rectangle, drawn across both of them.
    let guides (others: Rect list) (placed: Rect) : Guide list =
        let along (vertical: bool) : Guide list =
            others
            |> List.collect (fun o ->
                let lo = if vertical then Scalar.min' placed.Y o.Y else Scalar.min' placed.X o.X
                let hi = if vertical then Scalar.max' (Rect.bottom placed) (Rect.bottom o) else Scalar.max' (Rect.right placed) (Rect.right o)
                [ for m in linesOf vertical placed do
                    for t in linesOf vertical o do
                        if abs (t - m) <= eps then yield { Vertical = vertical; At = t; From = lo; To = hi } ])
        merged (along true @ along false)

    /// The change to add to a move of `moving` so that its edges and middle line up with those of `others` when one is within `reach`, else so that its corner is on the grid.
    let move (reach: float32) (grid: float32) (others: Rect list) (moving: Rect) : Vec2 =
        Vec2.create (pull reach grid others true (lines moving.X moving.W)) (pull reach grid others false (lines moving.Y moving.H))

    /// The frame with the edges that a handle moves pulled the same way (only they; a corner pulls both axes, a side one): the opposite edges stay.
    let edges (reach: float32) (grid: float32) (others: Rect list) (h: Handle) (frame: Rect) : Rect =
        let mine (vertical: bool) : float32 list =
            match h, vertical with
            | (W | NW | SW), true -> [ frame.X ]
            | (E | NE | SE), true -> [ Rect.right frame ]
            | (N | NW | NE), false -> [ frame.Y ]
            | (S | SW | SE), false -> [ Rect.bottom frame ]
            | _ -> []
        let dx = pull reach grid others true (mine true)
        let dy = pull reach grid others false (mine false)
        let x0, w =
            match h with
            | W | NW | SW -> frame.X + dx, frame.W - dx
            | E | NE | SE -> frame.X, frame.W + dx
            | _ -> frame.X, frame.W
        let y0, hh =
            match h with
            | N | NW | NE -> frame.Y + dy, frame.H - dy
            | S | SW | SE -> frame.Y, frame.H + dy
            | _ -> frame.Y, frame.H
        Rect.create x0 y0 w hh

/// How several things are put in order: lined up on an edge or the middle, spread at equal gaps.
type Alignment =
    | AlignLeft
    | AlignCentre
    | AlignRight
    | AlignTop
    | AlignMiddle
    | AlignBottom

module Arrange =

    /// The rectangle around all of them.
    let bounds (items: Item list) : Rect =
        match items with
        | [] -> Rect.zero
        | first :: rest -> rest |> List.fold (fun (acc: Rect) i -> Rect.union acc i.Bounds) first.Bounds

    let private alignTo (frame: Rect) (a: Alignment) (i: Item) : Item =
        let b = i.Bounds
        let moved =
            match a with
            | AlignLeft -> Rect.create frame.X b.Y b.W b.H
            | AlignCentre -> Rect.create (frame.X + (frame.W - b.W) * 0.5f) b.Y b.W b.H
            | AlignRight -> Rect.create (Rect.right frame - b.W) b.Y b.W b.H
            | AlignTop -> Rect.create b.X frame.Y b.W b.H
            | AlignMiddle -> Rect.create b.X (frame.Y + (frame.H - b.H) * 0.5f) b.W b.H
            | AlignBottom -> Rect.create b.X (Rect.bottom frame - b.H) b.W b.H
        { i with Bounds = moved }

    /// Every item lined up with the frame (the page, for a single item).
    let alignIn (frame: Rect) (a: Alignment) (items: Item list) : Item list = items |> List.map (alignTo frame a)

    /// Every item lined up with the rectangle around all of them; one item alone stays where it is.
    let align (a: Alignment) (items: Item list) : Item list =
        match items with
        | [] | [ _ ] -> items
        | _ -> alignIn (bounds items) a items

    /// The items spread so that the gaps between neighbours are equal, the outermost two where they are.  Fewer than three stay.  `horizontal` spreads along x.
    let distribute (horizontal: bool) (items: Item list) : Item list =
        if List.length items < 3 then items
        else
            let lo (i: Item) = if horizontal then i.Bounds.X else i.Bounds.Y
            let size (i: Item) = if horizontal then i.Bounds.W else i.Bounds.H
            let sorted = items |> List.sortBy lo
            let first = List.head sorted
            let last = List.last sorted
            let total = sorted |> List.sumBy size
            let gap = (lo last + size last - lo first - total) / float32 (List.length sorted - 1)
            let placed =
                sorted |> List.fold (fun (acc: (Item * float32) list, cursor: float32) i ->
                    (i, cursor) :: acc, cursor + size i + gap) ([], lo first)
                |> fst
            items |> List.map (fun i ->
                let at = placed |> List.find (fun (p, _) -> p.Id = i.Id) |> snd
                let b = i.Bounds
                { i with Bounds = (if horizontal then Rect.create at b.Y b.W b.H else Rect.create b.X at b.W b.H) })

    /// The items moved by the same amount.
    let nudge (d: Vec2) (items: Item list) : Item list = items |> List.map (fun i -> { i with Bounds = Rect.offset d.X d.Y i.Bounds })

module Selection =

    /// A click: on an item (`Some id`) or on nothing.  With Shift (`additive`) an item is added to the selection or, when it is in it, taken out; without, the item alone, unless it is in a
    /// selection already (then the selection stays, so that a press on one of several selected things can drag them all).  A click on nothing empties the selection, unless it is additive.
    let click (additive: bool) (hit: int option) (current: int list) : int list =
        match hit with
        | None -> if additive then current else []
        | Some id ->
            if additive then (if List.contains id current then current |> List.filter (fun x -> x <> id) else current @ [ id ])
            elif List.contains id current then current
            else [ id ]

    /// What is selected when the pointer is let go after a press that did not move: a plain click on one of several selected things narrows the selection to that one.
    let narrow (additive: bool) (hit: int) (current: int list) : int list =
        if additive then current elif List.length current > 1 then [ hit ] else current

    /// The ids of the items that a rectangle touches (a marquee).  With `additive` they join `before`.  The ids come in the order of the items.
    let within (additive: bool) (before: int list) (rect: Rect) (items: Item list) : int list =
        let hit = items |> List.filter (fun i -> Rect.overlaps rect i.Bounds) |> List.map (fun i -> i.Id)
        if additive then
            (before |> List.filter (fun id -> items |> List.exists (fun i -> i.Id = id))) @ (hit |> List.filter (fun id -> not (List.contains id before)))
        else hit

    /// The topmost item at a point; the items are given back to front.
    let topAt (p: Vec2) (items: Item list) : int option =
        items |> List.rev |> List.tryFind (fun i -> Rect.contains p i.Bounds) |> Option.map (fun i -> i.Id)

/// The angle of a turn about a point.
module Rotation =

    /// The angle in degrees (0 up, growing clockwise on a screen whose y points down) of a point as seen from the centre.
    let degrees (centre: Vec2) (p: Vec2) : float32 =
        let a = Scalar.toDegrees (Scalar.atan2 (p.X - centre.X) (centre.Y - p.Y))
        if a < 0.0f then a + 360.0f else a

    /// An angle brought into 0 to 360, optionally to the nearest multiple of `step` (Shift while turning).
    let normalise (step: float32) (a: float32) : float32 =
        let s = if step > 0.0f then Scalar.round (a / step) * step else a
        let r = s - 360.0f * Scalar.floor (s / 360.0f)
        if r >= 360.0f then 0.0f else r

/// What the modifier keys say.  Plain data so that a host fills it from whatever it has (the browser's flags, the desktop's key state).
type Modifiers = { Shift: bool; Ctrl: bool; Alt: bool }

module Modifiers =
    let none : Modifiers = { Shift = false; Ctrl = false; Alt = false }
    /// The bits the canvas glue reports: 1 Shift, 2 Ctrl or Cmd, 4 Alt.
    let ofMask (mask: int) : Modifiers = { Shift = (mask &&& 1) <> 0; Ctrl = (mask &&& 2) <> 0; Alt = (mask &&& 4) <> 0 }

/// What a pointer gesture on the surface is doing.  All positions are in the space of the surface.
type Gesture =
    | NoGesture
    /// a rectangle dragged out on empty space; what it touches is selected (`before` is what was selected, for an additive one)
    | Marquee of origin: Vec2 * at: Vec2 * additive: bool * before: int list
    /// the selected items dragged; `start` is where they were at the press
    | Move of origin: Vec2 * at: Vec2 * start: Item list
    /// the frame of the selection dragged by one of its handles
    | Resize of handle: Handle * origin: Vec2 * at: Vec2 * start: Item list
    /// one item turned about its middle: the angle of the pointer at the press, and the item's own angle then
    | Rotate of centre: Vec2 * grab: float32 * startAngle: float32 * at: Vec2

/// What a gesture shows while it runs, and what is written into the document when it ends.
type Preview =
    { /// the items that the gesture moves or resizes, as they would be (empty for a marquee and a rotation)
      Items: Item list
      Guides: Guide list
      /// the marquee's rectangle
      Box: Rect option
      /// the angle of a rotation
      Angle: float32 option }

module Gesture =

    type Config =
        { /// the pull of a guide, in the space of the surface (`Snap.reach zoom`)
          Reach: float32
          /// the grid of the surface, 0 for none
          Grid: float32
          /// the smallest size a resize leaves
          MinSize: float32
          /// extra things to line up with: the page's edges and middle
          Targets: Rect list }

    let none : Preview = { Items = []; Guides = []; Box = None; Angle = None }

    /// The distance the pointer moves before a press is more than a click.
    let slop (zoom: float32) : float32 = 3.0f / zoom

    let isActive (g: Gesture) : bool =
        match g with
        | NoGesture -> false
        | _ -> true

    /// Whether the pointer has moved far enough since the press for it to be a drag and not a click.
    let moved (zoom: float32) (g: Gesture) : bool =
        let far (a: Vec2) (b: Vec2) = Vec2.distance a b > slop zoom
        match g with
        | NoGesture -> false
        | Marquee (o, a, _, _) -> far o a
        | Move (o, a, _) -> far o a
        | Resize (_, o, a, _) -> far o a
        | Rotate (c, grab, _, a) -> abs (Rotation.degrees c a - grab) > 1.0f

    let private others (all: Item list) (moving: Item list) (cfg: Config) : Rect list =
        (all |> List.filter (fun i -> not (moving |> List.exists (fun m -> m.Id = i.Id))) |> List.map (fun i -> i.Bounds)) @ cfg.Targets

    let marquee (origin: Vec2) (additive: bool) (before: int list) : Gesture = Marquee (origin, origin, additive, before)
    let move (origin: Vec2) (start: Item list) : Gesture = Move (origin, origin, start)
    let resize (handle: Handle) (origin: Vec2) (start: Item list) : Gesture = Resize (handle, origin, origin, start)
    let rotate (centre: Vec2) (pointer: Vec2) (startAngle: float32) : Gesture = Rotate (centre, Rotation.degrees centre pointer, startAngle, pointer)

    /// The pointer moved: the gesture follows it, and shows what it would do.  `all` is every item (back to front), for the lines to snap to and the marquee.  Modifiers: with Shift a move keeps
    /// to one axis, a resize keeps its shape and a rotation goes by 15 degrees; with Alt a resize is about the middle; Ctrl switches the snapping off.
    let drag (cfg: Config) (mods: Modifiers) (all: Item list) (at: Vec2) (g: Gesture) : Gesture * Preview =
        match g with
        | NoGesture -> g, none
        | Marquee (origin, _, additive, before) ->
            let box = Rect.create (Scalar.min' origin.X at.X) (Scalar.min' origin.Y at.Y) (abs (at.X - origin.X)) (abs (at.Y - origin.Y))
            Marquee (origin, at, additive, before), { none with Box = Some box }
        | Move (origin, _, start) ->
            let raw = Vec2.sub at origin
            let alongX = abs raw.X >= abs raw.Y
            let d = if mods.Shift then (if alongX then Vec2.create raw.X 0.0f else Vec2.create 0.0f raw.Y) else raw
            let near = others all start cfg
            let frame = Rect.offset d.X d.Y (Arrange.bounds start)
            let pull = if mods.Ctrl then Vec2.zero else Snap.move cfg.Reach cfg.Grid near frame
            // a move kept to an axis is pulled along that axis only
            let pull' = if mods.Shift then (if alongX then Vec2.create pull.X 0.0f else Vec2.create 0.0f pull.Y) else pull
            let total = Vec2.add d pull'
            let placed = Rect.offset total.X total.Y (Arrange.bounds start)
            Move (origin, at, start), { none with Items = Arrange.nudge total start; Guides = (if mods.Ctrl then [] else Snap.guides near placed) }
        | Resize (handle, origin, _, start) ->
            let before = Arrange.bounds start
            let raw = Handle.resize cfg.MinSize mods.Shift mods.Alt before (Vec2.sub at origin) handle
            // only a free resize is pulled to the guides: one that keeps its shape or works about the middle has its own geometry
            let near = others all start cfg
            let pulled = not (mods.Ctrl || mods.Shift || mods.Alt)
            let after = if pulled then Snap.edges cfg.Reach cfg.Grid near handle raw else raw
            let after' = Rect.create after.X after.Y (Scalar.max' cfg.MinSize after.W) (Scalar.max' cfg.MinSize after.H)
            Resize (handle, origin, at, start),
            { none with Items = start |> List.map (fun i -> { i with Bounds = Handle.scaleInto before after' i.Bounds })
                        Guides = (if mods.Ctrl then [] else Snap.guides near after') }
        | Rotate (centre, grab, startAngle, _) ->
            let now = Rotation.degrees centre at
            let angle = Rotation.normalise (if mods.Shift then 15.0f else 0.0f) (startAngle + now - grab)
            Rotate (centre, grab, startAngle, at), { none with Angle = Some angle }

    /// The preview of the gesture as it stands, without a new pointer position (the view draws it every frame).
    let preview (cfg: Config) (mods: Modifiers) (all: Item list) (g: Gesture) : Preview =
        match g with
        | NoGesture -> none
        | Marquee (_, at, _, _) | Move (_, at, _) | Resize (_, _, at, _) | Rotate (_, _, _, at) -> snd (drag cfg mods all at g)
