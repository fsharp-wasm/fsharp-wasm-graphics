namespace FSharp.Graphics.Figures

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.Charts
open FSharp.Graphics.Plot

/// What the figures of this library are made with: marks from points, curves, and the plan of a figure inside its titles and legend.
module Kit =

    let inline finite (v: float) = v - v = 0.0
    let inline positive (v: float) = if finite v && v > 0.0 then v else 0.0

    let colour (th: Theme) (i: int) : Color = Page.colour th i

    let flat (points: Vec2[]) : float32[] = Array.init (points.Length * 2) (fun i -> if i % 2 = 0 then points.[i / 2].X else points.[i / 2].Y)

    /// The lowest and the highest of the finite values; (0, 0) when there is none.
    let extent (values: float seq) : float * float =
        let mutable lo = Double.PositiveInfinity
        let mutable hi = Double.NegativeInfinity
        for v in values do
            if finite v then
                lo <- min lo v
                hi <- max hi v
        if lo > hi then (0.0, 0.0) else (lo, hi)

    /// The colour of a value in a range: one hue from the colour of the plot to the first of the palette for a magnitude; where the range lies on both sides of zero, the colour of
    /// a gain and of a loss, each the stronger the farther from zero.
    let ramp (th: Theme) (lo: float, hi: float) (v: float) : Color =
        let towards (hue: Color) (t: float32) = Color.lerp th.Plot hue (0.18f + 0.82f * t)
        if lo < 0.0 && hi > 0.0 then
            let t = float32 (abs v / max hi -lo)
            towards (if v < 0.0 then th.Down else th.Up) t
        else towards (colour th 0) (if hi > lo then float32 ((v - lo) / (hi - lo)) else 1.0f)

    let private at (p: Vec2) (n: int) : float32[] = flat (Array.create n p)

    let rect (key: string) (r: Rect) (fill: Color) : Mark = Mark.make key RectMark [| r.X; r.Y; r.W; r.H |] fill

    /// A dot that grows from nothing where it stands.
    let dot (key: string) (p: Vec2) (radius: float32) (fill: Color) : Mark =
        { Mark.make key DotMark [| p.X; p.Y; radius |] fill with Origin = [| p.X; p.Y; 0.0f |] }

    /// A line through the points that unrolls from its first one.
    let line (key: string) (points: Vec2[]) (width: float32) (fill: Color) : Mark =
        { Mark.make key LineMark (flat points) fill with Origin = (if points.Length = 0 then [||] else at points.[0] points.Length); Size = width }

    /// A filled outline that grows out of `origin`.
    let polygon (key: string) (points: Vec2[]) (origin: Vec2) (fill: Color) : Mark =
        { Mark.make key PolyMark (flat points) fill with Origin = at origin points.Length }

    /// A text centred on a point.
    let label (key: string) (p: Vec2) (size: float32) (colour: Color) (text: string) : Mark =
        { Mark.make key LabelMark [| p.X; p.Y |] colour with Size = size; Text = text }

    /// Where a label may stand: its point, and where that point is in the text.
    type Spot = { At: Vec2; Align: TextAlign }

    let private boxOf (size: float32) (text: string) (s: Spot) : Rect =
        // the width is an estimate, and two names that only just miss each other read as one: a third of the size stays free between them
        let w = Axes.textWidthAt size text * 0.9f + size * 0.35f
        let left = match s.Align with TextAlign.Left -> s.At.X | TextAlign.Right -> s.At.X - w | _ -> s.At.X - w * 0.5f
        Rect.create left (s.At.Y - size * 0.6f) w (size * 1.2f)

    let private overlap (a: Rect) (b: Rect) : bool = a.X < b.X + b.W && b.X < a.X + a.W && a.Y < b.Y + b.H && b.Y < a.Y + a.H

    /// Labels that do not cover each other or the `taken` boxes: every one, in the order given (the important ones first), is the first of its texts (the most telling first)
    /// that one of its spots has room for, inside `room`; it is left out if none has (the card of its mark still says the name).
    let declutter (room: Rect) (taken: Rect seq) (labels: (Spot list * Mark list)[]) : Mark[] =
        let occupied = ResizeArray<Rect>(taken)
        let free (box: Rect) =
            box.X >= room.X - 1.0f && box.X + box.W <= room.X + room.W + 1.0f && box.Y >= room.Y - 1.0f && box.Y + box.H <= room.Y + room.H + 1.0f
            && not (occupied |> Seq.exists (overlap box))
        let placed (spots: Spot list) (m: Mark) = spots |> List.tryFind (fun s -> free (boxOf m.Size m.Text s)) |> Option.map (fun s -> m, s)
        [| for spots, texts in labels do
             match texts |> List.tryPick (placed spots) with
             | Some(m, s) ->
                 occupied.Add(boxOf m.Size m.Text s)
                 yield { m with Geo = [| s.At.X; s.At.Y |]; Origin = [| s.At.X; s.At.Y |]; Align = s.Align }
             | None -> () |]

    let tip (title: string) (name: string) (value: string) : Tip = { Title = title; Name = name; Value = value }

    /// `steps + 1` points of a cubic Bezier curve.
    let cubic (p0: Vec2) (p1: Vec2) (p2: Vec2) (p3: Vec2) (steps: int) : Vec2[] =
        Array.init (steps + 1) (fun i ->
            let t = float32 i / float32 steps
            let u = 1.0f - t
            let a = u * u * u
            let b = 3.0f * u * u * t
            let c = 3.0f * u * t * t
            let d = t * t * t
            Vec2.create (a * p0.X + b * p1.X + c * p2.X + d * p3.X) (a * p0.Y + b * p1.Y + c * p2.Y + d * p3.Y))

    let polar (cx: float32) (cy: float32) (r: float32) (angle: float32) : Vec2 = Vec2.create (cx + MathF.Cos angle * r) (cy + MathF.Sin angle * r)

    /// Dark text on a light colour, light text on a dark one.
    let ink (c: Color) : Color =
        if (0.299f * float32 c.R + 0.587f * float32 c.G + 0.114f * float32 c.B) / 255.0f > 0.6f then Color.hex 0x0F172Au else Color.hex 0xF8FAFCu

    /// The text that fits in a box `room` wide.
    let fit (th: Theme) (room: float32) (text: string) : string = Axes.fit th room text

    let head (title: string) (says: string) : Head = { Head.empty with Title = title; Says = says }

    /// The legend entries of these names (none when there is but one), coloured in order.
    let items (view: View) (names: string[]) : (string * Color * bool)[] =
        if names.Length < 2 then [||]
        else names |> Array.mapi (fun i n -> (n, colour view.Theme i, not (View.isHidden view n)))

    /// What a figure draws in its room.
    type Drawing =
        { Marks: Mark[]
          Domains: float[]
          Chrome: float[] -> Scene
          Front: float[] -> Scene
          Pick: Pick }

    let drawing (marks: Mark[]) : Drawing = { Marks = marks; Domains = [||]; Chrome = (fun _ -> Empty); Front = (fun _ -> Empty); Pick = Nearest }

    /// The plan of a figure: its titles and legend, and in the room they leave whatever `draw` makes of it.
    let plan (head: Head) (entries: (string * Color * bool)[]) (view: View) (draw: Rect -> Drawing) : Plan =
        let inner, legend = Page.frame view.Theme head.Title head.Subtitle (if entries.Length = 0 then NoLegend else LegendBottom) view.Size entries
        let d = draw inner
        { Head = head; View = view; Plot = inner; Legend = legend
          Target = { Marks = d.Marks; Domains = d.Domains }
          Chrome = d.Chrome; Front = d.Front; Pick = d.Pick }
