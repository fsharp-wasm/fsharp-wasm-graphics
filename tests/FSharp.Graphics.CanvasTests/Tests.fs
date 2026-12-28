module FSharp.Graphics.CanvasTests.Tests

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Canvas

let mutable private passed = 0
let private failures = ResizeArray<string>()
let private check (name: string) (ok: bool) =
    if ok then passed <- passed + 1
    else
        failures.Add name
        printfn "  FAIL  %s" name

let private canvas = Rect.create 0.0f 0.0f 1000.0f 700.0f
let private colour r g b : Color = { R = r; G = g; B = b; A = 255uy }
let private rect (x: float32) (y: float32) (w: float32) (h: float32) (fill: Color) : PrimitiveShape =
    Rectangle { Bounds = Rect.create x y w h; Radius = CornerRadius.zero; Fill = Solid fill; Stroke = None; Shadow = None }
let private list (cs: DrawCommand list) : ResizeArray<DrawCommand> = ResizeArray<DrawCommand>(cs)
let private draw (s: PrimitiveShape) : DrawCommand list = DrawList.fromShape s
let private area (r: Rect) : float32 = r.W * r.H
let private covers (r: Rect) (inner: Rect) = r.X <= inner.X && r.Y <= inner.Y && r.X + r.W >= inner.X + inner.W && r.Y + r.H >= inner.Y + inner.H

/// the one region of a change that has exactly one
let private asRegion (c: Damage.Change) : Rect option =
    match c with
    | Damage.Regions [| r |] -> Some r
    | _ -> None

let tests () =
    // a panel and three buttons, the middle one is hovered in the second frame
    let panel = draw (rect 0.0f 0.0f 1000.0f 100.0f (colour 20uy 20uy 30uy))
    let button i hovered = draw (rect (20.0f + 120.0f * float32 i) 20.0f 100.0f 36.0f (if hovered then colour 90uy 90uy 255uy else colour 50uy 50uy 200uy))
    let frame hovered = list (panel @ button 0 false @ button 1 (hovered = 1) @ button 2 false)

    check "the same frame twice changes nothing" (Damage.between (frame 0) (frame 0) canvas = Damage.Nothing)
    check "an empty frame against an empty one changes nothing" (Damage.between (list []) (list []) canvas = Damage.Nothing)

    let hover = Damage.between (frame 0) (frame 1) canvas
    match asRegion hover with
    | Some r ->
        check "a button that is hovered changes the button and not much more" (covers r (Rect.create 140.0f 20.0f 100.0f 36.0f) && r.W < 130.0f && r.H < 60.0f)
        check "and the buttons beside it are outside the region" (not (Damage.touches r (Rect.create 20.0f 20.0f 100.0f 36.0f)) && not (Damage.touches r (Rect.create 260.0f 20.0f 100.0f 36.0f)))
    | None -> check "a button that is hovered is a region" false

    // two shapes that are the same are the same, though they are objects of their own
    let a = draw (rect 5.0f 5.0f 50.0f 50.0f (colour 1uy 2uy 3uy))
    let b = draw (rect 5.0f 5.0f 50.0f 50.0f (colour 1uy 2uy 3uy))
    check "equal commands made twice are the same" (List.forall2 Damage.same a b)
    check "a command that differs in its colour is not" (not (List.forall2 Damage.same a (draw (rect 5.0f 5.0f 50.0f 50.0f (colour 1uy 2uy 4uy)))))
    check "a command of another kind is not the same" (not (Damage.same (List.head a) PopClip))
    check "a push and its pop are not the same" (not (Damage.same PopTransform PopClip) && Damage.same PopTransform PopTransform)

    // two buttons changed that are far apart are two regions, and what lies between them is not drawn; two that touch are one
    let farApart = Damage.between (frame 0) (list (panel @ button 0 true @ button 1 false @ button 2 true)) canvas
    (match farApart with
     | Damage.Regions rs -> check "two changes far apart are two regions" (rs.Length = 2 && not (Damage.touches rs.[0] rs.[1]))
     | _ -> check "two changes far apart are regions" false)
    let neighbours = Damage.between (frame 0) (list (panel @ button 0 true @ button 1 true @ button 2 false)) canvas
    (match neighbours with
     | Damage.Regions rs -> check "two buttons side by side with a gap of a few pixels are one region" (rs.Length = 1)
     | _ -> check "two buttons side by side are a region" false)

    // a crosshair that moves: its two lines cross, and its card goes with it.  The regions are the lines and the card, and not the plot that the lines span
    let plotBox = rect 0.0f 100.0f 800.0f 500.0f (colour 17uy 28uy 51uy)
    let crosshair (x: float32) (y: float32) =
        draw (rect x 100.0f 1.0f 500.0f (colour 148uy 163uy 184uy)) @ draw (rect 0.0f y 800.0f 1.0f (colour 148uy 163uy 184uy)) @ draw (rect (x + 16.0f) (y - 40.0f) 110.0f 80.0f (colour 30uy 41uy 59uy))
        @ draw (rect (x - 5.0f) (y - 5.0f) 10.0f 10.0f (colour 59uy 130uy 246uy))
    let withCrosshair x y = list (draw plotBox @ crosshair x y)
    (match Damage.between (withCrosshair 300.0f 300.0f) (withCrosshair 340.0f 330.0f) (Rect.create 0.0f 0.0f 1000.0f 700.0f) with
     | Damage.Regions rs ->
        let total = rs |> Array.sumBy (fun r -> r.W * r.H)
        check "a crosshair that moves is a few thin regions, not the plot" (rs.Length <= 6 && total < 0.1f * 800.0f * 500.0f)
        check "and the old and the new places of its lines are in them" (rs |> Array.exists (fun r -> covers r (Rect.create 300.0f 100.0f 1.0f 500.0f)) && rs |> Array.exists (fun r -> covers r (Rect.create 0.0f 330.0f 800.0f 1.0f)))
     | _ -> check "a crosshair that moves is regions" false)
    // eight small changes far apart are at most six regions, and they are not one box around all of them
    let dots (moved: bool) = list (panel @ List.concat [ for i in 0 .. 7 -> draw (rect (20.0f + 120.0f * float32 i) (if moved then 400.0f else 380.0f) 20.0f 20.0f (colour 1uy 2uy 3uy)) ])
    (match Damage.between (dots false) (dots true) canvas with
     | Damage.Regions rs -> check "eight changes far apart are at most six regions, merged by the least area wasted" (rs.Length <= 6 && rs.Length >= 2)
     | _ -> check "eight changes far apart are regions" false)

    // two buttons in groups of their own (a transform each), both changed: the stretch between the changes closes the first group and opens the second, and still it is two regions
    let grouped (a: bool) (b: bool) =
        let group (dx: float32) (hovered: bool) = [ PushTransform (Mat3x2.translation dx 0.0f) ] @ draw (rect 20.0f 20.0f 100.0f 36.0f (if hovered then colour 90uy 90uy 255uy else colour 50uy 50uy 200uy)) @ [ PopTransform ]
        list (panel @ group 0.0f a @ group 500.0f b)
    (match Damage.between (grouped false false) (grouped true true) canvas with
     | Damage.Regions rs -> check "two changes in groups of their own are two regions" (rs.Length = 2 && covers rs.[0] (Rect.create 20.0f 20.0f 100.0f 36.0f) && covers rs.[1] (Rect.create 520.0f 20.0f 100.0f 36.0f))
     | _ -> check "two changes in groups of their own are regions" false)

    // a shape put in between: the region is where it is
    let extra = draw (rect 700.0f 300.0f 40.0f 40.0f (colour 200uy 0uy 0uy))
    let inserted = list (panel @ button 0 false @ button 1 false @ extra @ button 2 false)
    (match asRegion (Damage.between (frame 0) inserted canvas) with
     | Some r -> check "a shape put in between is the region, and only that" (covers r (Rect.create 700.0f 300.0f 40.0f 40.0f) && r.W < 60.0f && r.H < 60.0f)
     | None -> check "a shape put in between is a region" false)
    check "and taking it out again is the same region" (Damage.between inserted (frame 0) canvas = Damage.between (frame 0) inserted canvas)

    // under a transform that is the same in both frames: the region is where the transform puts it
    let moved (fill: Color) = list [ PushTransform (Mat3x2.translation 300.0f 300.0f) ] |> fun l -> (l.AddRange(draw (rect 0.0f 0.0f 50.0f 50.0f fill)); l.Add PopTransform; l)
    (match asRegion (Damage.between (moved (colour 1uy 1uy 1uy)) (moved (colour 9uy 9uy 9uy)) canvas) with
     | Some r -> check "a change inside a transform is where the transform puts it" (covers r (Rect.create 300.0f 300.0f 50.0f 50.0f) && r.X > 250.0f && r.Y > 250.0f)
     | None -> check "a change inside a transform is a region" false)

    // a transform that changes puts everything after it elsewhere: that is not a region
    let shifted (dx: float32) = list [ PushTransform (Mat3x2.translation dx 0.0f) ] |> fun l -> (l.AddRange(draw (rect 0.0f 0.0f 50.0f 50.0f (colour 1uy 1uy 1uy))); l.Add PopTransform; l)
    (match asRegion (Damage.between (shifted 10.0f) (shifted 20.0f) canvas) with
     | Some r -> check "a transform that changes is the region of what is drawn under it, before and now" (covers r (Rect.create 10.0f 0.0f 60.0f 50.0f) && r.W < 90.0f)
     | None -> check "a transform that changes is a region" false)
    check "a push without its pop in a frame, and a frame without it, are drawn whole" (Damage.between (list [ PushClip (Rect.create 0.0f 0.0f 5.0f 5.0f) ]) (list [ PushClip (Rect.create 0.0f 0.0f 9.0f 9.0f) ]) canvas = Damage.Everything)

    // a change inside a clip that is the same in both
    let clipped (fill: Color) = list [ PushClip (Rect.create 0.0f 0.0f 200.0f 200.0f) ] |> fun l -> (l.AddRange(draw (rect 10.0f 10.0f 30.0f 30.0f fill)); l.Add PopClip; l)
    (match asRegion (Damage.between (clipped (colour 1uy 1uy 1uy)) (clipped (colour 2uy 2uy 2uy)) canvas) with
     | Some r -> check "a change inside a clip is the region of the change" (covers r (Rect.create 10.0f 10.0f 30.0f 30.0f) && r.W < 60.0f)
     | None -> check "a change inside a clip is a region" false)
    check "a clip that changes with nothing drawn in it changes nothing" (Damage.between (list [ PushClip (Rect.create 0.0f 0.0f 10.0f 10.0f); PopClip ]) (list [ PushClip (Rect.create 0.0f 0.0f 20.0f 20.0f); PopClip ]) canvas = Damage.Nothing)

    // a blurred layer reaches beyond its shapes
    let blurred (sigma: float32) = list [ PushLayer { LayerParams.none with BlurSigma = sigma } ] |> fun l -> (l.AddRange(draw (rect 400.0f 300.0f 40.0f 40.0f (colour 1uy 1uy 1uy))); l.Add PopLayer; l)
    (match asRegion (Damage.between (blurred 4.0f) (blurred 6.0f) canvas) with
     | Some r -> check "a blurred layer is drawn with room for its blur (3 sigma)" (covers r (Rect.create 382.0f 282.0f 76.0f 76.0f))
     | None -> check "a blurred layer is a region" false)

    // a shadow reaches beyond its shape: blur, spread and offset
    let shadowed (blur: float32) =
        draw (Rectangle { Bounds = Rect.create 500.0f 400.0f 60.0f 30.0f; Radius = CornerRadius.zero; Fill = Solid (colour 5uy 5uy 5uy); Stroke = None
                          Shadow = Some { Offset = Vec2.create 0.0f 4.0f; Blur = blur; Spread = 0.0f; Color = colour 0uy 0uy 0uy; Inner = false } }) |> list
    (match asRegion (Damage.between (shadowed 8.0f) (shadowed 12.0f) canvas) with
     | Some r -> check "a shadow is drawn with room for its blur and its offset" (covers r (Rect.create 464.0f 372.0f 132.0f 90.0f))
     | None -> check "a shadow is a region" false)

    // text: the region holds the line, with its glyphs' advance
    let line (word: string) =
        let glyphs = word |> Seq.mapi (fun i ch -> { GlyphId = uint32 ch; X = 100.0f + 10.0f * float32 i; Y = 200.0f; AdvanceX = 10.0f }) |> Seq.toArray
        list [ DrawTextBatch(FontId 1UL, 16.0f, glyphs, colour 255uy 255uy 255uy) ]
    (match asRegion (Damage.between (line "Hello") (line "Help!") canvas) with
     | Some r -> check "a line of text is the region of its glyphs" (covers r (Rect.create 100.0f 185.0f 50.0f 20.0f) && r.W < 100.0f)
     | None -> check "a line of text is a region" false)

    // a change at the edge is cut to the canvas; one that covers most of it is the whole canvas
    let edge (fill: Color) = draw (rect 960.0f 660.0f 100.0f 100.0f fill) |> list
    (match asRegion (Damage.between (edge (colour 1uy 1uy 1uy)) (edge (colour 2uy 2uy 2uy)) canvas) with
     | Some r -> check "the region is cut to the canvas" (r.X + r.W <= 1000.0f && r.Y + r.H <= 700.0f)
     | None -> check "a change at the edge is a region" false)
    let whole (fill: Color) = draw (rect 0.0f 0.0f 1000.0f 700.0f fill) |> list
    check "a change over most of the canvas is a frame drawn whole" (Damage.between (whole (colour 1uy 1uy 1uy)) (whole (colour 2uy 2uy 2uy)) canvas = Damage.Everything)

    // what a region draws: the commands that reach it, and the state commands
    let st = Damage.initial
    check "a command outside the region does not reach it" (match Damage.reach st (List.head (draw (rect 500.0f 500.0f 10.0f 10.0f (colour 1uy 1uy 1uy)))) with
                                                            | ValueSome box -> not (Damage.touches (Rect.create 0.0f 0.0f 100.0f 100.0f) box)
                                                            | ValueNone -> false)
    check "a command that changes the state draws nothing" (Damage.reach st PopClip = ValueNone && Damage.reach st (PushTransform Mat3x2.identity) = ValueNone)

/// A scene as a tree of rectangles on a grid of 10 px cells, flattened to the commands of a frame: what the host would draw.
type private Item =
    | Box of x: int * y: int * w: int * h: int * colour: int
    | Group of dx: int * dy: int * items: Item list

let private paintOf (c: int) : Paint = Solid { R = byte (c * 40 + 10); G = byte (c * 70 + 5); B = byte (255 - c * 30); A = 255uy }

let rec private commandsOf (items: Item list) : DrawCommand list =
    items |> List.collect (function
        | Box(x, y, w, h, c) -> [ DrawRect(Rect.create (float32 x * 10.0f) (float32 y * 10.0f) (float32 w * 10.0f) (float32 h * 10.0f), CornerRadius.zero, paintOf c) ]
        | Group(dx, dy, inner) -> [ PushTransform (Mat3x2.translation (float32 dx * 10.0f) (float32 dy * 10.0f)) ] @ commandsOf inner @ [ PopTransform ])

/// The canvas as the grid of cells it comes out as: later commands over earlier ones, a transform moves what is drawn under it.
let private rasterise (items: Item list) : int[] =
    let cells = Array.create (100 * 70) -1
    let rec go (ox: int) (oy: int) (items: Item list) =
        for it in items do
            match it with
            | Box(x, y, w, h, c) ->
                for cy in max 0 (oy + y) .. min 69 (oy + y + h - 1) do
                    for cx in max 0 (ox + x) .. min 99 (ox + x + w - 1) do cells.[cy * 100 + cx] <- c
            | Group(dx, dy, inner) -> go (ox + dx) (oy + dy) inner
    go 0 0 items
    cells

let private inside (rs: Rect array) (cell: int) : bool =
    let cx = float32 (cell % 100) * 10.0f + 5.0f
    let cy = float32 (cell / 100) * 10.0f + 5.0f
    rs |> Array.exists (fun r -> cx >= r.X && cx < r.X + r.W && cy >= r.Y && cy < r.Y + r.H)

let private damageTests () =
    // a grid of 280 cells fills the canvas: what is between two changes is most of it
    let grid = [ for gy in 0 .. 13 do for gx in 0 .. 19 -> Box(gx * 5, gy * 5, 5, 5, (gx + gy) % 4) ]
    let corner (c: int) = Box(1, 1, 3, 3, c)
    let footer (n: int) = [ for i in 0 .. n - 1 -> Box(2 + i * 3, 66, 2, 2, 5) ]

    // a hover at the top and a text that grows at the bottom: as many commands in the middle as in the grid, and not one more or less on the way
    let before = list (commandsOf (corner 1 :: grid @ footer 2))
    let after = list (commandsOf (corner 2 :: grid @ footer 3))
    (match Damage.between before after canvas with
     | Damage.Regions rs ->
        check "a change at the top and one at the bottom are two regions, and the grid between is not drawn again" (rs.Length = 2 && rs |> Array.forall (fun r -> area r < 20000.0f))
        check "both are where the changes are" (inside rs (1 * 100 + 1) && inside rs (66 * 100 + 8))
        check "and the cells between are outside them" (not (inside rs (35 * 100 + 50)))
     | other -> check (sprintf "a change at the top and one at the bottom are regions (was %A)" other) false)

    // a transform that changes, and under it a second change a long way into what it holds, and a third far away
    let tooltip (dx: int) (c: int) = Group(dx, 2, [ Box(0, 0, 6, 2, 1) ] @ [ for i in 0 .. 11 -> Box(0, 3 + i, 1, 1, 2) ] @ [ Box(2, 20, 2, 2, c) ])
    let withTip dx c n = list (commandsOf (grid @ [ tooltip dx c ] @ footer n))
    (match Damage.between (withTip 10 1 2) (withTip 12 3 3) canvas with
     | Damage.Regions rs ->
        check "a transform that changes with a change inside it and one far away are a few small regions" (rs.Length <= 6 && rs |> Array.forall (fun r -> area r < 20000.0f))
        check "they hold all that the transform draws, before and now" (inside rs (2 * 100 + 10) && inside rs (22 * 100 + 14) && inside rs (22 * 100 + 12))
        check "and the footer, and not the grid between" (inside rs (66 * 100 + 8) && not (inside rs (40 * 100 + 40)))
     | other -> check (sprintf "a transform that changes, and a change far away, are regions (was %A)" other) false)

    // an icon of fifty-five paths, all of them in another colour: the box of the icon, and not the union of what changed with it on the canvas
    let icon (c: int) = [ for i in 0 .. 54 -> Box(70 + i % 11 * 5 / 2, 30 + i / 11, 2, 1, c) ]
    let withIcon c n = list (commandsOf (grid @ icon c @ footer n))
    (match Damage.between (withIcon 1 2) (withIcon 2 3) canvas with
     | Damage.Regions rs ->
        check "an icon of fifty paths that change is one region of its own, and the footer another" (rs.Length = 2 && rs |> Array.forall (fun r -> area r < 20000.0f))
        check "the icon is in it" (inside rs (32 * 100 + 75))
     | other -> check (sprintf "an icon whose paths all change is a region (was %A)" other) false)

    // the same two frames drawn whole and the regions of their difference come out as the same picture: for many frames and many changes
    let rng = System.Random 20261217
    let pick (n: int) = rng.Next n
    let rec mutate (depth: int) (items: Item list) : Item list =
        [ for it in items do
            match pick 60 with
            | 0 -> () // taken out
            | 1 -> yield it; yield Box(pick 84, pick 54, 1 + pick 5, 1 + pick 5, pick 5) // one put after it
            | 2 -> yield (match it with Box(x, y, w, h, _) -> Box(x, y, w, h, pick 5) | g -> g)
            | 3 -> yield (match it with Box(x, y, w, h, c) -> Box(max 0 (x + pick 5 - 2), y, w, h, c) | g -> g)
            | 4 -> yield (match it with Group(dx, dy, inner) -> Group(dx + pick 5 - 2, dy, inner) | b -> b)
            | _ -> yield (match it with Group(dx, dy, inner) when depth < 3 -> Group(dx, dy, mutate (depth + 1) inner) | other -> other) ]
    // boxes inside a window of the canvas; a group is a small window of its own (a card, a tooltip) put somewhere by its transform
    let rec scene (depth: int) (w: int) (h: int) (n: int) : Item list =
        [ for _ in 1 .. n ->
            if depth < 2 && pick 25 = 0 then Group(pick 60, pick 40, scene (depth + 1) 20 14 (2 + pick 8))
            else Box(pick (w - 6), pick (h - 6), 1 + pick 5, 1 + pick 5, pick 5) ]
    let mutable wrong = 0
    let mutable regions = 0
    let mutable nothing = 0
    for _ in 1 .. 400 do
        let a = scene 0 90 60 (30 + pick 150)
        let b = mutate 0 a
        let differ = Array.zip (rasterise a) (rasterise b) |> Array.mapi (fun i (x, y) -> if x <> y then Some i else None) |> Array.choose id
        let ch = Damage.between (list (commandsOf a)) (list (commandsOf b)) canvas
        match ch with
        | Damage.Nothing -> nothing <- nothing + 1; if differ.Length > 0 then wrong <- wrong + 1
        | Damage.Regions rs -> regions <- regions + 1; if differ |> Array.exists (fun cell -> not (inside rs cell)) then wrong <- wrong + 1
        | Damage.Everything -> ()
    check (sprintf "in 400 random pairs of frames, no cell that differs is outside the regions (%d wrong)" wrong) (wrong = 0)
    check (sprintf "and the regions are what most of them come to (%d regions, %d nothing of 400)" regions nothing) (regions + nothing > 200)

let private faces () =
    check "a face travels in the font id and comes out of it" (Face.parts (Face.make true false true) = (true, false, true))
    check "no face is the default font" (Face.make false false false = FontId 0UL)
    check "a registered font is no face" (Face.parts (FontId 7UL) = (false, false, false))
    check "the weight argument of the canvas carries it" ([ for f in [ FontId 0UL; Face.make true false false; Face.make true true true ] -> CanvasFace.code f ] = [ 400; 700; 3700 ])

/// every character 10 wide, a surrogate pair 20
let private surrogates () =
    let engine = CanvasTextEngine(fun s _ _ -> if s.Length = 2 then 20.0 else 10.0) :> ITextEngine
    let style = TextStyle.defaultStyle (FontId 0UL)
    let l = engine.Layout("a\uD83D\uDE00b", style, 0.0f)
    check "a surrogate pair is measured as one character" (l.Width = 40.0f && [ for g in l.Glyphs -> g.AdvanceX ] = [ 10.0f; 20.0f; 0.0f; 10.0f ])
    let wrapped = engine.Layout("\uD83D\uDE00\uD83D\uDE00", style, 15.0f)
    check "and no line is broken inside it" (wrapped.Glyphs.[0].Y = wrapped.Glyphs.[1].Y && wrapped.Glyphs.[2].Y = wrapped.Glyphs.[3].Y && wrapped.Glyphs.[2].Y > wrapped.Glyphs.[0].Y)

/// every character 10 wide
let private spaces () =
    let engine = CanvasTextEngine(fun _ _ _ -> 10.0) :> ITextEngine
    let style = TextStyle.defaultStyle (FontId 0UL)
    check "a typed space moves what stands behind the text" (engine.Layout("ab  ", style, 0.0f).Width = 40.0f && engine.Layout(" ", style, 0.0f).Width = 10.0f)
    check "the space a wrap leaves behind hangs over the edge" (engine.Layout("ab cd", style, 25.0f).Width = 20.0f)

[<EntryPoint>]
let main _ =
    tests ()
    damageTests ()
    faces ()
    surrogates ()
    spaces ()
    printfn "%d checks passed, %d failed" passed failures.Count
    failures.Count
