namespace FSharp.Graphics.Plot.Live

open System
open FSharp.Math
open FSharp.Wasm.Info
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene

/// A scene on paper: its shapes and text as the boxes of the one layout (`FSharp.Wasm.Info.Flow`), which is what a PDF is written from.  Any scene of a chart, a figure or a diagram; images are
/// left out.  Paper has no alpha: a translucent colour is mixed with the ground and a gradient with itself first, so what is drawn under a translucent area is covered by it.
module Paper =

    /// The widths of text in the fonts of the paper (`PdfWrite.advances`).
    type Metrics = Flow.Face -> float -> string -> float[]

    /// Where the walk is: how local lengths become those of the paper, what of them is seen, and how opaque it is.
    type private At = { To: Mat3x2; Seen: Rect option; Alpha: float32 }

    type private Step =
        | Move of Vec2
        | Line of Vec2
        | Curve of Vec2 * Vec2 * Vec2
        | Shut

    // ---- outlines ----------------------------------------------------------------------------------------------------------------------------

    /// How far the handles of a cubic stand towards the corner of a quarter circle.
    [<Literal>]
    let private Kappa = 0.5522848f

    let private towards (a: Vec2) (b: Vec2) (t: float32) : Vec2 = Vec2.create (a.X + (b.X - a.X) * t) (a.Y + (b.Y - a.Y) * t)

    let private quarter (from: Vec2) (corner: Vec2) (upto: Vec2) : Step = Curve(towards from corner Kappa, towards upto corner Kappa, upto)

    let private ellipse (c: Vec2) (rx: float32) (ry: float32) : Step list =
        let p (x: float32) (y: float32) = Vec2.create (c.X + x * rx) (c.Y + y * ry)
        [ Move(p 1.0f 0.0f)
          quarter (p 1.0f 0.0f) (p 1.0f 1.0f) (p 0.0f 1.0f)
          quarter (p 0.0f 1.0f) (p -1.0f 1.0f) (p -1.0f 0.0f)
          quarter (p -1.0f 0.0f) (p -1.0f -1.0f) (p 0.0f -1.0f)
          quarter (p 0.0f -1.0f) (p 1.0f -1.0f) (p 1.0f 0.0f)
          Shut ]

    let private rectangle (r: Rect) (radius: CornerRadius) : Step list =
        let cap (v: float32) = max 0.0f (min v (min r.W r.H * 0.5f))
        let p (x: float32) (y: float32) = Vec2.create x y
        let x0, y0, x1, y1 = r.X, r.Y, r.X + r.W, r.Y + r.H
        let corner (size: float32) (from: Vec2) (vertex: Vec2) (upto: Vec2) = [ if size > 0.0f then yield quarter from vertex upto ]
        let tl, tr, br, bl = cap radius.TopLeft, cap radius.TopRight, cap radius.BottomRight, cap radius.BottomLeft
        [ yield Move(p (x0 + tl) y0)
          yield Line(p (x1 - tr) y0)
          yield! corner tr (p (x1 - tr) y0) (p x1 y0) (p x1 (y0 + tr))
          yield Line(p x1 (y1 - br))
          yield! corner br (p x1 (y1 - br)) (p x1 y1) (p (x1 - br) y1)
          yield Line(p (x0 + bl) y1)
          yield! corner bl (p (x0 + bl) y1) (p x0 y1) (p x0 (y1 - bl))
          yield Line(p x0 (y0 + tl))
          yield! corner tl (p x0 (y0 + tl)) (p x0 y0) (p (x0 + tl) y0)
          yield Shut ]

    let private polygon (vs: Vec2[]) : Step list =
        if vs.Length = 0 then []
        else
            [ yield Move vs.[0]
              for v in Seq.skip 1 vs do yield Line v
              yield Shut ]

    let private mapped (f: Vec2 -> Vec2) (step: Step) : Step =
        match step with
        | Move p -> Move(f p)
        | Line p -> Line(f p)
        | Curve(a, b, c) -> Curve(f a, f b, f c)
        | Shut -> Shut

    // ---- what of an outline is seen ----------------------------------------------------------------------------------------------------------

    let private inside (r: Rect) (p: Vec2) : bool = p.X >= r.X - 0.01f && p.X <= r.X + r.W + 0.01f && p.Y >= r.Y - 0.01f && p.Y <= r.Y + r.H + 0.01f

    let private points (steps: Step list) : Vec2 list =
        steps |> List.collect (fun s -> match s with Move p | Line p -> [ p ] | Curve(a, b, c) -> [ a; b; c ] | Shut -> [])

    /// The corners of an outline, its curves sampled.
    let private flattened (steps: Step list) : Vec2[] =
        let out = Collections.Generic.List<Vec2>()
        let mutable last = Vec2.create 0.0f 0.0f
        for step in steps do
            match step with
            | Move p
            | Line p ->
                out.Add p
                last <- p
            | Curve(a, b, c) ->
                for i in 1 .. 8 do
                    let t = float32 i / 8.0f
                    let ab, bc, cc = towards last a t, towards a b t, towards b c t
                    out.Add(towards (towards ab bc t) (towards bc cc t) t)
                last <- c
            | Shut -> ()
        out.ToArray()

    /// One side of a rectangle cuts a polygon (Sutherland and Hodgman).
    let private cut (keeps: Vec2 -> bool) (crossing: Vec2 -> Vec2 -> Vec2) (pts: Vec2[]) : Vec2[] =
        [| for i in 0 .. pts.Length - 1 do
               let a = pts.[(i + pts.Length - 1) % pts.Length]
               let b = pts.[i]
               if keeps b then
                   if not (keeps a) then yield crossing a b
                   yield b
               elif keeps a then yield crossing a b |]

    let private within (seen: Rect option) (steps: Step list) : Step list =
        match seen with
        | None -> steps
        | Some r when points steps |> List.forall (inside r) -> steps
        | Some r ->
            let atX (x: float32) (a: Vec2) (b: Vec2) = towards a b ((x - a.X) / (b.X - a.X))
            let atY (y: float32) (a: Vec2) (b: Vec2) = towards a b ((y - a.Y) / (b.Y - a.Y))
            flattened steps
            |> cut (fun p -> p.X >= r.X) (atX r.X)
            |> cut (fun p -> p.X <= r.X + r.W) (atX (r.X + r.W))
            |> cut (fun p -> p.Y >= r.Y) (atY r.Y)
            |> cut (fun p -> p.Y <= r.Y + r.H) (atY (r.Y + r.H))
            |> polygon

    // ---- colour ------------------------------------------------------------------------------------------------------------------------------

    /// One colour for a paint: that of a gradient is the mean of its stops.
    let private flat (paint: Paint) : Color voption =
        match paint with
        | Solid c -> ValueSome c
        | LinearGradient(_, _, stops)
        | RadialGradient(_, _, stops) when stops.Length > 0 ->
            let mean (channel: Color -> uint8) = uint8 (stops |> Array.averageBy (fun s -> float (channel s.Color)) |> Math.Round)
            ValueSome(Color.rgba (mean (fun c -> c.R)) (mean (fun c -> c.G)) (mean (fun c -> c.B)) (mean (fun c -> c.A)))
        | _ -> ValueNone

    let private ink (ground: Color) (alpha: float32) (c: Color) : Flow.Ink voption =
        let a = float32 c.A / 255.0f * alpha
        if a <= 0.004f then ValueNone
        else
            let mix (over: uint8) (under: uint8) = int (float32 under + (float32 over - float32 under) * a + 0.5f)
            ValueSome(Flow.Ink.Rgb((mix c.R ground.R <<< 16) ||| (mix c.G ground.G <<< 8) ||| mix c.B ground.B))

    // ---- the walk ----------------------------------------------------------------------------------------------------------------------------

    let private point (p: Vec2) : Flow.Point = { X = float p.X; Y = float p.Y }

    let private segment (step: Step) : Flow.Segment =
        match step with
        | Move p -> Flow.MoveTo(point p)
        | Line p -> Flow.LineTo(point p)
        | Curve(a, b, c) -> Flow.CurveTo(point a, point b, point c)
        | Shut -> Flow.Close

    /// The boxes of `scene`, a length of it taking `scale` lengths of the paper, on a ground of this colour.
    let boxes (advances: Metrics) (ground: Color) (scale: float32) (scene: Scene) : Flow.Box[] =
        let out = Collections.Generic.List<Flow.Box>()
        let grown (at: At) = sqrt (abs (Mat3x2.determinant at.To))
        let outline (at: At) (steps: Step list) (fill: Color voption) (stroke: (Color * float32) voption) : unit =
            let fill = fill |> ValueOption.bind (ink ground at.Alpha)
            let stroke = stroke |> ValueOption.bind (fun (c, width) -> ink ground at.Alpha c |> ValueOption.map (fun i -> struct (i, width * grown at)))
            if fill.IsSome || stroke.IsSome then
                match steps |> List.map (mapped (Mat3x2.transformPoint at.To)) |> within at.Seen with
                | [] -> ()
                | seen ->
                    let paint : Flow.Paint =
                        { Fill = fill
                          Stroke = stroke |> ValueOption.map (fun struct (i, _) -> i)
                          Width = match stroke with ValueSome(struct (_, w)) -> float w | ValueNone -> 0.0 }
                    out.Add(Flow.Shape(seen |> List.map segment |> Array.ofList, paint))
        let shape (at: At) (steps: Step list) (fill: Paint) (stroke: Stroke option) : unit =
            let line = match stroke with Some s -> flat s.Paint |> ValueOption.map (fun c -> c, s.Width) | None -> ValueNone
            outline at steps (flat fill) line
        let primitive (at: At) (p: PrimitiveShape) : unit =
            match p with
            | Rectangle r -> shape at (rectangle r.Bounds r.Radius) r.Fill r.Stroke
            | Circle c -> shape at (ellipse c.Center c.Radius c.Radius) c.Fill c.Stroke
            | Ellipse e -> shape at (ellipse e.Center e.RadiusX e.RadiusY) e.Fill e.Stroke
            | Path(sdf, fill, stroke, _) ->
                match sdf.Geometry with
                | GPolygon vs -> shape at (polygon vs) fill stroke
                | GRect(b, r) -> shape at (rectangle b r) fill stroke
                | GCircle(c, r) -> shape at (ellipse c r r) fill stroke
                | GEllipse(c, rx, ry) -> shape at (ellipse c rx ry) fill stroke
                | GLine(a, b, thickness) -> outline at [ Move a; Line b ] ValueNone (flat fill |> ValueOption.map (fun c -> c, thickness))
                | GOpaque b -> shape at (rectangle b (CornerRadius.all 0.0f)) fill stroke
        // a text in a box of `width` (0: none), aligned in it as on the screen; a run is where its baseline starts, and turns about that point
        let label (at: At) (s: string) (style: TextStyle) (width: float32) : unit =
            match ink ground at.Alpha style.Color with
            | ValueSome colour when s <> "" ->
                let bold, italic, mono = Face.parts style.FontId
                let face : Flow.Face = { Bold = bold || style.Weight = Bold || style.Weight = SemiBold; Italic = italic; Mono = mono }
                let size = style.SizePx * grown at
                let wide = float32 (advances face (float size) s).[s.Length]
                let local = wide / grown at
                let start =
                    match style.Align with
                    | TextAlign.Center when width > 0.0f -> (width - local) * 0.5f
                    | TextAlign.Right when width > 0.0f -> width - local
                    | _ -> 0.0f
                if at.Seen |> Option.forall (fun r -> inside r (Mat3x2.transformPoint at.To (Vec2.create (start + local * 0.5f) (style.SizePx * 0.6f)))) then
                    let from = Mat3x2.transformPoint at.To (Vec2.create start (style.SizePx * 0.95f))
                    let along = Mat3x2.transformVector at.To (Vec2.create 1.0f 0.0f)
                    out.Add(
                        Flow.Box.Run
                            { X = float from.X; Y = float (from.Y - size * 0.95f); H = float (size * 1.2f); Angle = float (MathF.Atan2(along.Y, along.X)); Text = s; Face = face; Size = float size
                              Ink = colour; Strike = false; Link = ""; From = { At = []; Offset = 0; Line = -1; Col = 0 } })
            | _ -> ()
        let rec node (at: At) (s: Scene) : unit =
            let moved (m: Mat3x2) = { at with To = Mat3x2.multiply m at.To }
            let shifted (dx: float32) (dy: float32) = moved (Mat3x2.translation dx dy)
            let seen (r: Rect) =
                let mine = Mat3x2.transformRect at.To r
                match at.Seen with
                | None -> Some mine
                | Some o ->
                    let x, y = max mine.X o.X, max mine.Y o.Y
                    Some(Rect.create x y (max 0.0f (min (mine.X + mine.W) (o.X + o.W) - x)) (max 0.0f (min (mine.Y + mine.H) (o.Y + o.H) - y)))
            match s with
            | Empty | GlyphRun _ | Image _ -> ()
            | Shape p -> primitive at p
            | Text(t, style) -> label at t style 0.0f
            | Group cs
            | Stack({ Direction = ZStack }, cs) -> for c in cs do node at c
            | Stack(props, cs) ->
                let across = props.Direction = Horizontal
                let mutable along = 0.0f
                for c in cs do
                    match Svg.extent c with
                    | Some b ->
                        node (if across then shifted (along - b.X) -b.Y else shifted -b.X (along - b.Y)) c
                        along <- along + (if across then b.W else b.H) + props.Gap
                    | None -> ()
            | Padding(i, c) -> node (shifted i.Left i.Top) c
            // a clip is also the box of a text: what aligns it
            | Clip(r, Text(t, style)) -> label (shifted r.X r.Y) t style r.W
            | Clip(r, c) -> node { at with Seen = seen r } c
            | Transform(m, c) -> node (moved m) c
            | Opacity(a, c) -> node { at with Alpha = at.Alpha * a } c
            | Semantic(_, c) | Reactive(_, c) | Cursor(_, c) | Animated(_, c) | Blur(_, c) | ColorFilter(_, c) | BlendMode(_, c) | Mask(_, c) -> node at c
        node { To = Mat3x2.scale scale scale; Seen = None; Alpha = 1.0f } scene
        out.ToArray()
