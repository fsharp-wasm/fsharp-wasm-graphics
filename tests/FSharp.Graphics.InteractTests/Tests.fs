/// The tests of FSharp.Graphics.Interact: where a pointer position drops, the drag session, scrolling near an edge.
module FSharp.Graphics.InteractTests.Tests

open FSharp.Math
open FSharp.Graphics.Interact

let mutable private failures = 0
let mutable private count = 0
let mutable private firstFailure = 0

let private check (name: string) (ok: bool) =
    count <- count + 1
    if not ok then
        failures <- failures + 1
        if firstFailure = 0 then firstFailure <- count
        printfn "  FAIL  %s" name

let private pt (x: float) (y: float) : Vec2 = Vec2.create (float32 x) (float32 y)
let private slot (id: int) (x: float) (y: float) (w: float) (h: float) (nests: bool) : Slot =
    { Id = id; Bounds = Rect.create (float32 x) (float32 y) (float32 w) (float32 h); Flow = Down; Nests = nests }

/// three blocks of 40 px, 10 px apart, in a column 200 wide: ids 1, 2, 3 at y = 0, 50, 100
let private column : Slot list = [ slot 1 0.0 0.0 200.0 40.0 false; slot 2 0.0 50.0 200.0 40.0 false; slot 3 0.0 100.0 200.0 40.0 false ]

let private at (slots: Slot list) (x: float) (y: float) : (int * Position) option =
    match Drop.resolve slots (pt x y) with
    | Some d -> Some (d.Target, d.Position)
    | None -> None

let private dropTests () =
    check "no slots, no drop" (Drop.resolve [] (pt 10.0 10.0)).IsNone
    check "the upper half of a block is before it" (at column 50.0 10.0 = Some (1, Before))
    check "the lower half of a block is after it" (at column 50.0 30.0 = Some (1, After))
    check "the middle block, upper half" (at column 50.0 60.0 = Some (2, Before))
    check "the middle block, lower half" (at column 50.0 80.0 = Some (2, After))
    check "above the first block: before the first" (at column 50.0 (-30.0) = Some (1, Before))
    check "below the last block: after the last" (at column 50.0 400.0 = Some (3, After))
    check "in the gap, nearer to the upper block: after it" (at column 50.0 43.0 = Some (1, After))
    check "in the gap, nearer to the lower block: before it" (at column 50.0 47.0 = Some (2, Before))
    check "to the side of the column, level with a block, is that block" (at column 900.0 60.0 = Some (2, Before))
    // the mark
    let mark (x: float) (y: float) = (Drop.resolve column (pt x y)).Value.Mark
    check "the mark of a before is a line on the upper edge" (mark 50.0 10.0 = Rect.create 0.0f (0.0f - 1.5f) 200.0f 3.0f)
    check "the mark of an after is a line on the lower edge" (mark 50.0 30.0 = Rect.create 0.0f 38.5f 200.0f 3.0f)
    // containers
    let nested = [ slot 10 0.0 0.0 200.0 200.0 true ]
    check "a container: the top quarter is before" (at nested 50.0 20.0 = Some (10, Before))
    check "a container: the middle is into" (at nested 50.0 100.0 = Some (10, Into))
    check "a container: the bottom quarter is after" (at nested 50.0 180.0 = Some (10, After))
    check "the mark of an into is the outline of the container" ((Drop.resolve nested (pt 50.0 100.0)).Value.Mark = Rect.create 0.0f 0.0f 200.0f 200.0f)
    let inner = nested @ [ slot 11 10.0 60.0 180.0 40.0 false ]
    check "a slot inside a container wins where the pointer is in both" (at inner 50.0 70.0 = Some (11, Before))
    check "outside the inner slot the container is the one" (at inner 50.0 140.0 = Some (10, Into))
    // a row
    let row = [ { Id = 1; Bounds = Rect.create 0.0f 0.0f 40.0f 30.0f; Flow = Right; Nests = false }
                { Id = 2; Bounds = Rect.create 50.0f 0.0f 40.0f 30.0f; Flow = Right; Nests = false } ]
    check "a row reads the x axis: the left half is before" (at row 10.0 15.0 = Some (1, Before))
    check "a row: the right half of the second is after" (at row 80.0 15.0 = Some (2, After))
    check "the mark of a before in a row is a vertical line" ((Drop.resolve row (pt 10.0 15.0)).Value.Mark = Rect.create (0.0f - 1.5f) 0.0f 3.0f 30.0f)
    // a zero-size slot does not divide by zero
    check "an empty slot gives a position" ((Drop.resolve [ slot 7 5.0 5.0 0.0 0.0 false ] (pt 5.0 5.0)).IsSome)

/// a generated column of blocks of different heights: every pointer position gives a drop, and inside a block it is that block and the side of its middle
let private propertyTests () =
    let mutable seed = 2024
    let next () = (seed <- (seed * 1103515245 + 12345) &&& 0x7fffffff; (seed >>> 8) % 1000)
    let mutable wrong = 0
    for _ in 1 .. 200 do
        let n = 1 + next () % 8
        let mutable y = 0.0
        let slots =
            [ for i in 1 .. n do
                let h = 10.0 + float (next () % 60)
                let s = slot i 0.0 y 300.0 h false
                y <- y + h + float (next () % 20)
                yield s ]
        for s in slots do
            let cx = float (next () % 300)
            let cy = float s.Bounds.Y + float (next () % int (max 1.0f s.Bounds.H))
            match Drop.resolve slots (pt cx cy) with
            | Some d ->
                let upper = float32 cy < s.Bounds.Y + s.Bounds.H * 0.5f
                if d.Target <> s.Id || (upper && d.Position <> Before) || (not upper && d.Position <> After) then wrong <- wrong + 1
            | None -> wrong <- wrong + 1
    check "200 generated columns: inside a block the drop is that block, on the side of its middle" (wrong = 0)

let private sessionTests () =
    let slots = column
    let s0 : Session<string> = Drag.press "image" (pt 5.0 5.0)
    check "a press is a press" (match s0 with Pressed ("image", _) -> true | _ -> false)
    let tiny = Drag.move slots (pt 7.0 6.0) s0
    check "a small move stays a press: it is a click" (not (Drag.isDragging tiny))
    check "releasing a click drops nothing" (Drag.release tiny).IsNone
    let far = Drag.move slots (pt 60.0 60.0) s0
    check "beyond the threshold it is a drag" (Drag.isDragging far)
    check "a drag has its payload" (Drag.payload far = Some "image")
    check "a drag over a block has that drop" ((Drag.over far).Value.Target = 2)
    let moved = Drag.move slots (pt 60.0 130.0) far
    check "a drag follows the pointer to another block" ((Drag.over moved).Value.Target = 3 && (Drag.over moved).Value.Position = After)
    check "the release of a drag over a slot is the payload and the drop" (match Drag.release moved with Some ("image", d) -> d.Target = 3 | _ -> false)
    let outside = Drag.move [] (pt 60.0 60.0) far
    check "a drag over no slot has no drop" ((Drag.over outside).IsNone)
    check "releasing over no slot drops nothing" (Drag.release outside).IsNone
    check "cancel is idle and drops nothing" ((Drag.cancel () : Session<string>) = Idle && (Drag.release (Drag.cancel () : Session<string>)).IsNone)
    check "moving an idle session does nothing" (Drag.move slots (pt 60.0 60.0) (Idle : Session<string>) = Idle)
    // a drag does not start by itself from a position inside the threshold of the origin in both axes
    check "exactly at the threshold it is a drag" (Drag.isDragging (Drag.move slots (pt 10.0 5.0) s0))

let private scrollTests () =
    let view = Rect.create 0.0f 0.0f 400.0f 600.0f
    let near (x: float) (y: float) = Scroll.near view 40.0f 20.0f (pt x y)
    check "the quiet middle does not scroll" (near 200.0 300.0 = Vec2.create 0.0f 0.0f)
    check "near the bottom edge it scrolls down" ((near 200.0 590.0).Y > 0.0f && (near 200.0 590.0).X = 0.0f)
    check "near the top edge it scrolls up" ((near 200.0 10.0).Y < 0.0f)
    check "the nearer to the border the faster" ((near 200.0 599.0).Y > (near 200.0 575.0).Y)
    check "at the border it is the full speed" ((near 200.0 600.0).Y = 20.0f)
    check "beyond the border it stays at the full speed" ((near 200.0 700.0).Y = 20.0f)
    check "the sides scroll too" ((near 395.0 300.0).X > 0.0f && (near 5.0 300.0).X < 0.0f)
    check "no room for an edge: no scroll" ((Scroll.near view 0.0f 20.0f (pt 399.0 599.0)) = Vec2.create 0.0f 0.0f)

let private keyboardTests () =
    let target (s: Session<string>) = (Drag.over s) |> Option.map (fun d -> d.Target, d.Position)
    let places = Keyboard.places column |> List.map (fun d -> d.Target, d.Position)
    check "the places of a list: before each block and after the last" (places = [ 1, Before; 2, Before; 3, Before; 3, After ])
    let tree = [ slot 1 0.0 0.0 200.0 100.0 true; slot 2 10.0 10.0 180.0 30.0 false; slot 3 0.0 120.0 200.0 40.0 false ]
    check "a slot that nests has a place inside it, after the one before it" (Keyboard.places tree |> List.map (fun d -> d.Target, d.Position) = [ 1, Before; 1, Into; 2, Before; 3, Before; 3, After ])
    check "no slots, no places, nothing picked up" (Keyboard.places [] = [] && (Keyboard.grab "x" [] None : Session<string>) = Idle)
    let held = Keyboard.grab "image" column None
    check "picked up it is a drag over the first place" (Drag.isDragging held && target held = Some (1, Before) && Drag.payload held = Some "image")
    check "its position is the middle of the mark, where a view draws it" (match held with Dragging (_, _, at, Some d) -> at = Vec2.create (d.Mark.X + d.Mark.W * 0.5f) (d.Mark.Y + d.Mark.H * 0.5f) | _ -> false)
    check "an arrow key goes to the next place" (target (Keyboard.step column 1 held) = Some (2, Before))
    let presses (n: int) (s: Session<string>) : Session<string> = List.fold (fun acc _ -> Keyboard.step column 1 acc) s [ 1 .. n ]
    check "and on to the last place" (target (presses 3 held) = Some (3, After))
    check "it stops at the last place" (target (presses 9 held) = Some (3, After))
    check "it stops at the first place" (target (Keyboard.step column -1 held) = Some (1, Before))
    check "back from the last" (target (Keyboard.step column -1 (presses 9 held)) = Some (3, Before))
    check "picked up over the drop the pointer had, it starts there" (target (Keyboard.grab "image" column (Drop.resolve column (pt 50.0 60.0))) = Some (2, Before))
    check "the end of a block that is not the last is the start of the next one" (target (Keyboard.grab "image" column (Drop.resolve column (pt 50.0 80.0))) = Some (3, Before))
    check "the end of the last block is a place of its own" (target (Keyboard.grab "image" column (Drop.resolve column (pt 50.0 400.0))) = Some (3, After))
    check "a place that is not one of these slots starts at the first" (target (Keyboard.grab "image" column (Some { Target = 99; Position = Before; Mark = Rect.create 0.0f 0.0f 1.0f 1.0f })) = Some (1, Before))
    check "enter drops where it is, with what was picked up" (match Drag.release (Keyboard.step column 1 held) with Some ("image", d) -> d.Target = 2 && d.Position = Before | _ -> false)
    check "escape (cancel) drops nothing" ((Drag.release (Drag.cancel () : Session<string>)).IsNone)
    check "a key with nothing picked up does nothing" (Keyboard.step column 1 (Idle : Session<string>) = Idle)
    check "a key when the slots are gone leaves the drag where it was" (Keyboard.step [] 1 held = held)
    let lost = match held with Dragging (p, o, a, _) -> Dragging (p, o, a, None) | x -> x
    check "a drag over nothing goes to the first place on the way forward, the last on the way back" (target (Keyboard.step column 1 lost) = Some (1, Before) && target (Keyboard.step column -1 lost) = Some (3, After))

// ---- the design engine: viewport, handles, guides, arrange, selection, gestures ----------------------------------------------------------------------------------------------------

let private rc (x: float) (y: float) (w: float) (h: float) : Rect = Rect.create (float32 x) (float32 y) (float32 w) (float32 h)
let private item (id: int) (x: float) (y: float) (w: float) (h: float) : Item = { Id = id; Bounds = rc x y w h }
let private near (a: float32) (b: float32) : bool = abs (a - b) < 0.01f
let private nearRect (a: Rect) (b: Rect) : bool = near a.X b.X && near a.Y b.Y && near a.W b.W && near a.H b.H

let private viewportTests () =
    let v = { Zoom = 2.0f; Pan = pt 30.0 -10.0 }
    check "a point goes to the screen and back" (let p = pt 7.0 9.0 in let q = Viewport.toWorld v (Viewport.toScreen v p) in near q.X p.X && near q.Y p.Y)
    check "zooming about a point keeps the point under the pointer" (
        let a = pt 200.0 150.0
        let before = Viewport.toWorld v a
        let z = Viewport.zoomAt a 1.5f v
        let after = Viewport.toWorld z a
        near before.X after.X && near before.Y after.Y && near z.Zoom 3.0f)
    check "the zoom stays within its limits" ((Viewport.zoomAt (pt 0.0 0.0) 1000.0f v).Zoom = Viewport.maxZoom && (Viewport.zoomAt (pt 0.0 0.0) 0.0001f v).Zoom = Viewport.minZoom)
    check "a notch in and a notch out is where it began" (near (Viewport.wheelFactor 1.0f * Viewport.wheelFactor -1.0f) 1.0f)
    check "the zoom steps go up and down the stops" (Viewport.stepZoom true 1.0f = 1.5f && Viewport.stepZoom false 1.0f = 0.75f && Viewport.stepZoom true 8.0f = 8.0f && Viewport.stepZoom false 0.1f = 0.1f)
    let f = Viewport.fit (pt 1000.0 800.0) 40.0f (rc 0.0 0.0 400.0 300.0)
    check "a small design is fitted at its own size, centred" (near f.Zoom 1.0f && near f.Pan.X 300.0f && near f.Pan.Y 250.0f)
    let big = Viewport.fit (pt 1000.0 800.0) 40.0f (rc 0.0 0.0 2000.0 600.0)
    check "a large one is shrunk to fit with the margin" (near big.Zoom 0.46f && (let r = Viewport.rectToScreen big (rc 0.0 0.0 2000.0 600.0) in r.X >= 39.9f && Rect.right r <= 960.1f))
    check "the visible part of the surface" (nearRect (Viewport.visible (pt 400.0 200.0) v) (rc -15.0 5.0 200.0 100.0))

let private handleTests () =
    let r = rc 100.0 100.0 200.0 100.0
    check "the handles sit on the frame" (let p = Handle.position r NW in near p.X 100.0f && near p.Y 100.0f && (let q = Handle.position r S in near q.X 200.0f && near q.Y 200.0f))
    check "dragging the right side widens the frame and leaves the rest" (nearRect (Handle.resize 8.0f false false r (pt 30.0 99.0) E) (rc 100.0 100.0 230.0 100.0))
    check "dragging the top left corner moves the corner and keeps the opposite one" (nearRect (Handle.resize 8.0f false false r (pt -20.0 -10.0) NW) (rc 80.0 90.0 220.0 110.0))
    check "dragging the left side inwards" (nearRect (Handle.resize 8.0f false false r (pt 50.0 0.0) W) (rc 150.0 100.0 150.0 100.0))
    check "the frame is never smaller than the minimum, and does not turn over" (nearRect (Handle.resize 8.0f false false r (pt 500.0 0.0) W) (rc 292.0 100.0 8.0 100.0))
    check "from the middle both edges move" (nearRect (Handle.resize 8.0f false true r (pt 20.0 0.0) E) (rc 80.0 100.0 240.0 100.0))
    check "a corner that keeps the shape follows the larger change" (nearRect (Handle.resize 8.0f true false r (pt 100.0 10.0) SE) (rc 100.0 100.0 300.0 150.0))
    check "a side that keeps the shape scales the other axis about the middle" (nearRect (Handle.resize 8.0f true false r (pt 100.0 0.0) E) (rc 100.0 75.0 300.0 150.0))
    check "the top left corner that keeps the shape stays on the bottom right" (let q = Handle.resize 8.0f true false r (pt -40.0 0.0) NW in near (Rect.right q) 300.0f && near (Rect.bottom q) 200.0f && near (q.W / q.H) 2.0f)
    check "a frame of several things scales them into the new frame" (nearRect (Handle.scaleInto (rc 0.0 0.0 100.0 100.0) (rc 0.0 0.0 200.0 50.0) (rc 10.0 20.0 30.0 40.0)) (rc 20.0 10.0 60.0 20.0))
    check "an empty frame does not divide by zero" (nearRect (Handle.scaleInto (rc 5.0 5.0 0.0 0.0) (rc 5.0 5.0 10.0 10.0) (rc 5.0 5.0 0.0 0.0)) (rc 5.0 5.0 0.0 0.0))
    check "the cursor axes" (Handle.axis W = 0 && Handle.axis S = 1 && Handle.axis NW = 2 && Handle.axis NE = 3 && Handle.isCorner SW && not (Handle.isCorner N))

let private snapTests () =
    let others = [ rc 200.0 100.0 100.0 50.0 ]
    check "a rectangle near the left edge of another is pulled onto it" (let d = Snap.move 6.0f 0.0f others (rc 203.0 300.0 60.0 20.0) in near d.X -3.0f && near d.Y 0.0f)
    check "the middles line up too" (let d = Snap.move 6.0f 0.0f others (rc 244.0 300.0 20.0 20.0) in near d.X -4.0f)
    check "out of reach nothing moves" (let d = Snap.move 6.0f 0.0f others (rc 330.0 300.0 20.0 20.0) in near d.X 0.0f && near d.Y 0.0f)
    check "the nearest of several lines wins" (let d = Snap.move 6.0f 0.0f [ rc 100.0 0.0 10.0 10.0; rc 104.0 0.0 10.0 10.0 ] (rc 103.0 50.0 30.0 10.0) in near d.X 1.0f)
    check "with no guide in reach the corner goes to the grid" (let d = Snap.move 6.0f 8.0f [] (rc 13.0 21.0 30.0 10.0) in near d.X 3.0f && near d.Y 3.0f)
    check "a guide is stronger than the grid" (let d = Snap.move 6.0f 8.0f others (rc 203.0 301.0 60.0 20.0) in near d.X -3.0f)
    let g = Snap.guides others (rc 200.0 300.0 60.0 20.0)
    check "the guide of a shared left edge runs across both rectangles" (g |> List.exists (fun x -> x.Vertical && near x.At 200.0f && near x.From 100.0f && near x.To 320.0f))
    check "nothing aligned, no guides" ((Snap.guides others (rc 500.0 500.0 10.0 10.0)).IsEmpty)
    check "two rectangles on one line make one guide" ((Snap.guides [ rc 200.0 0.0 10.0 10.0; rc 200.0 100.0 10.0 10.0 ] (rc 200.0 200.0 10.0 10.0) |> List.filter (fun x -> x.Vertical && near x.At 200.0f)).Length = 1)
    let e = Snap.edges 6.0f 0.0f others E (rc 100.0 100.0 97.0 50.0)
    check "a side that is dragged is pulled onto a line, the other side stays" (near e.X 100.0f && near (Rect.right e) 200.0f)
    let c = Snap.edges 6.0f 0.0f [ rc 0.0 0.0 100.0 100.0 ] SE (rc 10.0 10.0 87.0 92.0)
    check "a corner pulls both of its edges" (near (Rect.right c) 100.0f && near (Rect.bottom c) 100.0f && near c.X 10.0f)

let private arrangeTests () =
    let items = [ item 1 10.0 10.0 40.0 20.0; item 2 100.0 50.0 60.0 40.0; item 3 30.0 120.0 20.0 20.0 ]
    let at (id: int) (xs: Item list) = (xs |> List.find (fun i -> i.Id = id)).Bounds
    check "the bounds of several items" (nearRect (Arrange.bounds items) (rc 10.0 10.0 150.0 130.0))
    check "left aligns to the leftmost" (Arrange.align AlignLeft items |> List.forall (fun i -> near i.Bounds.X 10.0f))
    check "right aligns to the rightmost" (Arrange.align AlignRight items |> List.forall (fun i -> near (Rect.right i.Bounds) 160.0f))
    check "centre aligns the middles" (Arrange.align AlignCentre items |> List.forall (fun i -> near (i.Bounds.X + i.Bounds.W * 0.5f) 85.0f))
    check "top, middle and bottom" (Arrange.align AlignTop items |> List.forall (fun i -> near i.Bounds.Y 10.0f)
                                    && Arrange.align AlignMiddle items |> List.forall (fun i -> near (i.Bounds.Y + i.Bounds.H * 0.5f) 75.0f)
                                    && Arrange.align AlignBottom items |> List.forall (fun i -> near (Rect.bottom i.Bounds) 140.0f))
    check "aligning keeps the other axis and the size" (let a = Arrange.align AlignLeft items in near (at 2 a).Y 50.0f && near (at 2 a).W 60.0f)
    check "one item alone is not moved by align, but is by align in a frame" (Arrange.align AlignLeft [ item 1 10.0 10.0 40.0 20.0 ] = [ item 1 10.0 10.0 40.0 20.0 ]
                                                                               && nearRect (Arrange.alignIn (rc 0.0 0.0 200.0 100.0) AlignCentre [ item 1 10.0 10.0 40.0 20.0 ] |> List.head).Bounds (rc 80.0 10.0 40.0 20.0))
    // 10..50, 100..160, 30..50 in x: sorted 1 (10), 3 (30), 2 (100); sizes 40, 20, 60; span 10..160; gap = (150 - 120) / 2 = 15
    let d = Arrange.distribute true items
    check "distribute spreads equal gaps between the outer two, which stay" (near (at 1 d).X 10.0f && near (at 2 d).X 100.0f && near (at 3 d).X 65.0f && near ((at 3 d).X - Rect.right (at 1 d)) (((at 2 d).X - Rect.right (at 3 d)) ))
    check "fewer than three are not distributed" (Arrange.distribute true (List.take 2 items) = List.take 2 items)
    check "nudge moves them all by the same amount" (Arrange.nudge (pt 5.0 -5.0) items |> List.forall2 (fun (a: Item) (b: Item) -> near (b.Bounds.X - a.Bounds.X) 5.0f && near (b.Bounds.Y - a.Bounds.Y) -5.0f) items)

let private selectionTests () =
    check "a click on an item selects it alone" (Selection.click false (Some 2) [ 1 ] = [ 2 ])
    check "a click on an item that is selected keeps the selection, so that all can be dragged" (Selection.click false (Some 2) [ 1; 2; 3 ] = [ 1; 2; 3 ])
    check "shift adds an item" (Selection.click true (Some 3) [ 1 ] = [ 1; 3 ])
    check "shift takes a selected item out" (Selection.click true (Some 1) [ 1; 3 ] = [ 3 ])
    check "a click on nothing empties it, shift leaves it" (Selection.click false None [ 1; 2 ] = [] && Selection.click true None [ 1; 2 ] = [ 1; 2 ])
    check "a click without a drag on one of several narrows to it" (Selection.narrow false 2 [ 1; 2; 3 ] = [ 2 ] && Selection.narrow true 2 [ 1; 2; 3 ] = [ 1; 2; 3 ] && Selection.narrow false 2 [ 2 ] = [ 2 ])
    let items = [ item 1 0.0 0.0 50.0 50.0; item 2 100.0 0.0 50.0 50.0; item 3 0.0 100.0 50.0 50.0 ]
    check "a marquee selects what it touches" (Selection.within false [] (rc 40.0 10.0 70.0 20.0) items = [ 1; 2 ])
    check "a marquee that touches nothing selects nothing" (Selection.within false [ 3 ] (rc 300.0 300.0 10.0 10.0) items = [])
    check "an additive marquee keeps what was selected" (Selection.within true [ 3 ] (rc 40.0 10.0 70.0 20.0) items = [ 3; 1; 2 ])
    check "an additive marquee drops what is gone" (Selection.within true [ 9 ] (rc 40.0 10.0 70.0 20.0) items = [ 1; 2 ])
    check "the topmost item at a point is the last one" (Selection.topAt (pt 10.0 10.0) [ item 1 0.0 0.0 50.0 50.0; item 2 5.0 5.0 50.0 50.0 ] = Some 2 && Selection.topAt (pt 500.0 5.0) items = None)

let private rotationTests () =
    let c = pt 100.0 100.0
    check "the angle of a point seen from the centre: up is 0, right 90, down 180, left 270" (
        near (Rotation.degrees c (pt 100.0 50.0)) 0.0f && near (Rotation.degrees c (pt 150.0 100.0)) 90.0f
        && near (Rotation.degrees c (pt 100.0 150.0)) 180.0f && near (Rotation.degrees c (pt 50.0 100.0)) 270.0f)
    check "an angle is brought into a turn, and to a step" (near (Rotation.normalise 0.0f 370.0f) 10.0f && near (Rotation.normalise 0.0f -10.0f) 350.0f && near (Rotation.normalise 15.0f 38.0f) 45.0f && near (Rotation.normalise 15.0f 359.0f) 0.0f)
    check "the modifier bits" (Modifiers.ofMask 0 = Modifiers.none && (Modifiers.ofMask 7).Shift && (Modifiers.ofMask 2).Ctrl && not (Modifiers.ofMask 2).Alt && (Modifiers.ofMask 4).Alt)

let private gestureTests () =
    let cfg : Gesture.Config = { Reach = 6.0f; Grid = 0.0f; MinSize = 8.0f; Targets = [] }
    let items = [ item 1 100.0 100.0 50.0 50.0; item 2 300.0 100.0 50.0 50.0; item 3 100.0 300.0 50.0 50.0 ]
    let one = [ item 1 100.0 100.0 50.0 50.0 ]
    // a move
    let g0 = Gesture.move (pt 120.0 120.0) one
    let g1, p1 = Gesture.drag cfg Modifiers.none items (pt 160.0 180.0) g0
    check "a move follows the pointer" (nearRect (List.head p1.Items).Bounds (rc 140.0 160.0 50.0 50.0) && p1.Guides.IsEmpty)
    check "the pointer has moved beyond the slop" (Gesture.moved 1.0f g1 && not (Gesture.moved 1.0f g0))
    let at (zoom: float32) (x: float) = Gesture.moved zoom (fst (Gesture.drag cfg Modifiers.none items (pt x 120.0) g0))
    check "the slop is the same on the screen at any zoom (3 pixels)" (not (at 2.0f 121.0) && at 2.0f 122.0 && not (at 0.5f 124.0) && at 0.5f 127.0)
    let _, p2 = Gesture.drag cfg Modifiers.none items (pt 321.0 220.0) g0
    check "a move is pulled onto the edge of another item and shows the guide" (nearRect (List.head p2.Items).Bounds (rc 300.0 200.0 50.0 50.0) && p2.Guides |> List.exists (fun g -> g.Vertical && near g.At 300.0f))
    let _, p3 = Gesture.drag cfg { Modifiers.none with Ctrl = true } items (pt 321.0 220.0) g0
    check "Ctrl switches the pull off" (nearRect (List.head p3.Items).Bounds (rc 301.0 200.0 50.0 50.0) && p3.Guides.IsEmpty)
    let _, p4 = Gesture.drag cfg { Modifiers.none with Shift = true } items (pt 190.0 130.0) g0
    check "Shift keeps a move to the axis that moved more" (nearRect (List.head p4.Items).Bounds (rc 170.0 100.0 50.0 50.0))
    let gridCfg = { cfg with Grid = 8.0f }
    let _, p5 = Gesture.drag gridCfg Modifiers.none [ item 1 100.0 100.0 50.0 50.0 ] (pt 125.0 123.0) g0
    check "a move with no guide in reach goes to the grid" (let b = (List.head p5.Items).Bounds in near (b.X % 8.0f) 0.0f && near (b.Y % 8.0f) 0.0f)
    // the page's edges are targets too
    let paged = { cfg with Targets = [ rc 0.0 0.0 400.0 600.0 ] }
    let _, p6 = Gesture.drag paged Modifiers.none one (pt 22.0 120.0) g0
    check "a move is pulled onto the edge of the page" (near (List.head p6.Items).Bounds.X 0.0f)
    // a group moves as one
    let pair = [ item 1 100.0 100.0 50.0 50.0; item 3 100.0 300.0 50.0 50.0 ]
    let _, p7 = Gesture.drag cfg Modifiers.none items (pt 140.0 130.0) (Gesture.move (pt 120.0 120.0) pair)
    check "several items move by the same amount and keep their distances" (p7.Items |> List.map (fun i -> i.Bounds.X) = [ 120.0f; 120.0f ] && near (p7.Items.[1].Bounds.Y - p7.Items.[0].Bounds.Y) 200.0f)
    // a resize
    let r0 = Gesture.resize E (pt 150.0 125.0) one
    let _, q1 = Gesture.drag cfg Modifiers.none items (pt 190.0 125.0) r0
    check "a resize moves the edge of the handle" (nearRect (List.head q1.Items).Bounds (rc 100.0 100.0 90.0 50.0))
    let _, q2 = Gesture.drag cfg Modifiers.none items (pt 297.0 125.0) r0
    check "a resize is pulled onto a guide" (near (Rect.right (List.head q2.Items).Bounds) 300.0f)
    let _, q3 = Gesture.drag cfg { Modifiers.none with Shift = true } items (pt 250.0 125.0) (Gesture.resize SE (pt 150.0 150.0) one)
    check "Shift keeps the shape in a resize" (let b = (List.head q3.Items).Bounds in near b.W b.H && b.W > 50.0f)
    let both = [ item 1 100.0 100.0 50.0 50.0; item 2 200.0 100.0 100.0 50.0 ]
    let _, q4 = Gesture.drag cfg Modifiers.none items (pt 500.0 125.0) (Gesture.resize E (pt 300.0 125.0) both)
    check "the frame of several is resized as one: positions and widths scale" (
        let b0, b1 = q4.Items.[0].Bounds, q4.Items.[1].Bounds
        near b0.X 100.0f && near (Rect.right b1) 500.0f && near (b0.W / 50.0f) (b1.W / 100.0f))
    // a marquee
    let m0 = Gesture.marquee (pt 50.0 50.0) false []
    let m1, mp = Gesture.drag cfg Modifiers.none items (pt 20.0 20.0) m0
    check "a marquee is the rectangle between the press and the pointer, whichever way it was dragged" (mp.Box = Some (rc 20.0 20.0 30.0 30.0) && mp.Items.IsEmpty && Gesture.moved 1.0f m1)
    // a rotation
    let t0 = Gesture.rotate (pt 100.0 100.0) (pt 100.0 50.0) 10.0f
    let _, t1 = Gesture.drag cfg Modifiers.none items (pt 150.0 100.0) t0
    check "a rotation adds the turn of the pointer to the angle the item had" (match t1.Angle with Some a -> near a 100.0f | None -> false)
    let _, t2 = Gesture.drag cfg { Modifiers.none with Shift = true } items (pt 150.0 90.0) t0
    check "Shift turns by 15 degrees" (match t2.Angle with Some a -> near (a % 15.0f) 0.0f | None -> false)
    check "nothing happens with no gesture" (let g, p = Gesture.drag cfg Modifiers.none items (pt 1.0 1.0) NoGesture in g = NoGesture && p = Gesture.none && not (Gesture.isActive g))
    check "the preview without a new position is the same as the last drag" (let g, p = Gesture.drag cfg Modifiers.none items (pt 160.0 180.0) g0 in Gesture.preview cfg Modifiers.none items g = p)

let private designTests () =
    viewportTests ()
    handleTests ()
    snapTests ()
    arrangeTests ()
    selectionTests ()
    rotationTests ()
    gestureTests ()

let run () : int =
    count <- 0
    failures <- 0
    firstFailure <- 0
    dropTests ()
    keyboardTests ()
    propertyTests ()
    sessionTests ()
    scrollTests ()
    designTests ()
    printfn "%d checks, %d failed" count failures
    failures

#if FABLE_COMPILER
let interact_run () : int = run ()
/// how many checks the last run made (the host checks that it is not zero)
let interact_checks () : int = count
/// the number of the first check that failed, in the order the .NET run prints them (0: none)
let interact_first_failure () : int = firstFailure
#else
[<EntryPoint>]
let main _ = if run () = 0 then 0 else 1
#endif
