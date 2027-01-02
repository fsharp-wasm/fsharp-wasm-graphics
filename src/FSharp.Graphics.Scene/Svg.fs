namespace FSharp.Graphics.Scene

open System
open System.Text
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives

/// A scene as an SVG document: the same picture as on the canvas, for a report, a mail, a file to keep or a page without the program.  It walks the authored scene, so text stays text
/// (searchable, selectable, drawn with the font of the viewer).  Effects that SVG has no plain form for (colour filters, blend modes, masks) are left out and their child is drawn;
/// a scene that was already resolved has glyph runs for its text, which SVG cannot name, so export before resolving.
module Svg =

    let private num (v: float32) : string = string (MathF.Round(v * 100.0f) / 100.0f)

    let private escape (s: string) : string =
        s.Replace("&", "&amp;").Replace("<", "&lt;").Replace(">", "&gt;").Replace("\"", "&quot;")

    let private hex2 (v: uint8) : string =
        let digits = "0123456789abcdef"
        String([| digits.[int v / 16]; digits.[int v % 16] |])

    let private rgb (c: Color) : string = "#" + hex2 c.R + hex2 c.G + hex2 c.B

    type private Writer() =
        member val Body = StringBuilder()
        member val Defs = StringBuilder()
        member val Seen = System.Collections.Generic.HashSet<string>()

    /// FNV-1a from a given start.
    let private hash (start: uint32) (s: string) : uint32 =
        let mutable h = start
        for c in s do h <- (h ^^^ uint32 c) * 16777619u
        h

    /// A definition (a gradient, a clip), named after what it is: the same one is written once, and documents that stand in one page cannot take each other's for their own.
    let private define (w: Writer) (prefix: string) (body: string -> string) : string =
        let content = body ""
        let id = prefix + string (hash 2166136261u content) + "-" + string (hash 84696351u content)
        if w.Seen.Add id then w.Defs.Append(body id) |> ignore
        "url(#" + id + ")"

    let private colour (w: Writer) (name: string) (c: Color) : unit =
        w.Body.Append(" " + name + "=\"" + rgb c + "\"") |> ignore
        if c.A < 255uy then w.Body.Append(" " + name + "-opacity=\"" + num (float32 c.A / 255.0f) + "\"") |> ignore

    let private gradient (w: Writer) (tag: string) (geometry: string) (stops: GradientStop[]) : string =
        let stop (s: GradientStop) =
            "<stop offset=\"" + num s.Offset + "\" stop-color=\"" + rgb s.Color + "\" stop-opacity=\"" + num (float32 s.Color.A / 255.0f) + "\"/>"
        let inner = String.Join("", stops |> Array.map stop)
        define w "g" (fun id -> "<" + tag + " id=\"" + id + "\" gradientUnits=\"userSpaceOnUse\"" + geometry + ">" + inner + "</" + tag + ">")

    /// `name` is `fill` or `stroke`.
    let private paint (w: Writer) (name: string) (p: Paint) : unit =
        match p with
        | Solid c -> colour w name c
        | LinearGradient(a, b, stops) ->
            let url = gradient w "linearGradient" (" x1=\"" + num a.X + "\" y1=\"" + num a.Y + "\" x2=\"" + num b.X + "\" y2=\"" + num b.Y + "\"") stops
            w.Body.Append(" " + name + "=\"" + url + "\"") |> ignore
        | RadialGradient(c, r, stops) ->
            let url = gradient w "radialGradient" (" cx=\"" + num c.X + "\" cy=\"" + num c.Y + "\" r=\"" + num r + "\"") stops
            w.Body.Append(" " + name + "=\"" + url + "\"") |> ignore
        | ImageFill _ -> w.Body.Append(" " + name + "=\"none\"") |> ignore

    let private shape (w: Writer) (start: string) (fill: Paint) (stroke: Stroke option) (shadow: Shadow option) : unit =
        w.Body.Append start |> ignore
        paint w "fill" fill
        match stroke with
        | Some s ->
            paint w "stroke" s.Paint
            w.Body.Append(" stroke-width=\"" + num s.Width + "\"") |> ignore
            if s.Cap <> Butt then w.Body.Append(" stroke-linecap=\"" + (if s.Cap = Round then "round" else "square") + "\"") |> ignore
            if s.Join <> Miter then w.Body.Append(" stroke-linejoin=\"" + (if s.Join = RoundJoin then "round" else "bevel") + "\"") |> ignore
        | None -> ()
        match shadow with
        | Some s when not s.Inner ->
            w.Body.Append(
                " style=\"filter:drop-shadow(" + num s.Offset.X + "px " + num s.Offset.Y + "px " + num (s.Blur * 0.5f) + "px rgba(" + string s.Color.R + "," + string s.Color.G + ","
                + string s.Color.B + "," + num (float32 s.Color.A / 255.0f) + "))\"")
            |> ignore
        | _ -> ()
        w.Body.Append "/>" |> ignore

    let private rect (r: Rect) : string = " x=\"" + num r.X + "\" y=\"" + num r.Y + "\" width=\"" + num r.W + "\" height=\"" + num r.H + "\""

    let private points (vs: Vec2[]) : string = String.Join(" ", vs |> Array.map (fun v -> num v.X + "," + num v.Y))

    let private primitive (w: Writer) (p: PrimitiveShape) : unit =
        match p with
        | Rectangle r ->
            let c = r.Radius
            if c.TopLeft = c.TopRight && c.TopLeft = c.BottomRight && c.TopLeft = c.BottomLeft then
                let round = min c.TopLeft (min r.Bounds.W r.Bounds.H * 0.5f)
                shape w ("<rect" + rect r.Bounds + (if round > 0.0f then " rx=\"" + num round + "\"" else "")) r.Fill r.Stroke r.Shadow
            else
                let b = r.Bounds
                let arc (radius: float32) (x: float32) (y: float32) = "A" + num radius + " " + num radius + " 0 0 1 " + num x + " " + num y
                let d =
                    "M" + num (b.X + c.TopLeft) + " " + num b.Y
                    + "H" + num (b.X + b.W - c.TopRight) + arc c.TopRight (b.X + b.W) (b.Y + c.TopRight)
                    + "V" + num (b.Y + b.H - c.BottomRight) + arc c.BottomRight (b.X + b.W - c.BottomRight) (b.Y + b.H)
                    + "H" + num (b.X + c.BottomLeft) + arc c.BottomLeft b.X (b.Y + b.H - c.BottomLeft)
                    + "V" + num (b.Y + c.TopLeft) + arc c.TopLeft (b.X + c.TopLeft) b.Y + "Z"
                shape w ("<path d=\"" + d + "\"") r.Fill r.Stroke r.Shadow
        | Circle c -> shape w ("<circle cx=\"" + num c.Center.X + "\" cy=\"" + num c.Center.Y + "\" r=\"" + num c.Radius + "\"") c.Fill c.Stroke c.Shadow
        | Ellipse e -> shape w ("<ellipse cx=\"" + num e.Center.X + "\" cy=\"" + num e.Center.Y + "\" rx=\"" + num e.RadiusX + "\" ry=\"" + num e.RadiusY + "\"") e.Fill e.Stroke e.Shadow
        | Path(sdf, fill, stroke, shadow) ->
            match sdf.Geometry with
            | GPolygon vs -> shape w ("<polygon points=\"" + points vs + "\"") fill stroke shadow
            | GRect(b, r) -> shape w ("<rect" + rect b + " rx=\"" + num r.TopLeft + "\"") fill stroke shadow
            | GCircle(c, r) -> shape w ("<circle cx=\"" + num c.X + "\" cy=\"" + num c.Y + "\" r=\"" + num r + "\"") fill stroke shadow
            | GEllipse(c, rx, ry) -> shape w ("<ellipse cx=\"" + num c.X + "\" cy=\"" + num c.Y + "\" rx=\"" + num rx + "\" ry=\"" + num ry + "\"") fill stroke shadow
            | GLine(a, b, thickness) ->
                let line = Stroke.create fill thickness
                shape w ("<line x1=\"" + num a.X + "\" y1=\"" + num a.Y + "\" x2=\"" + num b.X + "\" y2=\"" + num b.Y + "\"") (Solid Color.Transparent) (Some line) shadow
            | GOpaque b -> shape w ("<rect" + rect b) fill stroke shadow

    let private text (w: Writer) (s: string) (style: TextStyle) (width: float32) : unit =
        let x, anchor =
            match style.Align with
            | TextAlign.Center when width > 0.0f -> width * 0.5f, "middle"
            | TextAlign.Right when width > 0.0f -> width, "end"
            | _ -> 0.0f, ""
        w.Body.Append("<text x=\"" + num x + "\" y=\"" + num (style.SizePx * 0.95f) + "\" font-size=\"" + num style.SizePx + "\"") |> ignore
        if anchor <> "" then w.Body.Append(" text-anchor=\"" + anchor + "\"") |> ignore
        let bold, italic, mono = Face.parts style.FontId
        if bold || style.Weight = Bold || style.Weight = SemiBold then w.Body.Append " font-weight=\"600\"" |> ignore
        if italic then w.Body.Append " font-style=\"italic\"" |> ignore
        if mono then w.Body.Append " font-family=\"monospace\"" |> ignore
        colour w "fill" style.Color
        w.Body.Append(">" + escape s + "</text>") |> ignore

    /// What a scene covers, for the flow of a stack in a lowering of an unresolved scene; a text is taken to be as wide as the fixed-pitch estimate says.
    let extent (s: Scene) : Rect option =
        let measured = TextEngine.approximate
        Resolve.bounds (
            let rec sized (s: Scene) : Scene =
                match s with
                | Text(t, style) ->
                    let l = measured.Layout(t, style, 0.0f)
                    GlyphRun(style.FontId, style.SizePx, style.Color, [||], Rect.create 0.0f 0.0f l.Width l.Height)
                | other -> Scene.mapChildren sized other
            sized s)

    let rec private node (w: Writer) (s: Scene) : unit =
        let wrap (attributes: string) (child: Scene) =
            w.Body.Append("<g" + attributes + ">") |> ignore
            node w child
            w.Body.Append "</g>" |> ignore
        match s with
        | Empty | GlyphRun _ -> ()
        | Image(id, r, opacity) ->
            match Pictures.source id with
            | ValueSome source ->
                let seen = if opacity < 1.0f then " opacity=\"" + num (max 0.0f opacity) + "\"" else ""
                w.Body.Append("<image href=\"" + escape source + "\"" + rect r + seen + " preserveAspectRatio=\"none\"/>") |> ignore
            | ValueNone -> ()
        | Shape p -> primitive w p
        | Text(t, style) -> text w t style 0.0f
        | Group cs -> for c in cs do node w c
        | Stack({ Direction = ZStack }, cs) -> for c in cs do node w c
        | Stack(props, cs) ->
            let across = props.Direction = Horizontal
            let mutable at = 0.0f
            for c in cs do
                match extent c with
                | Some b ->
                    let dx = if across then at - b.X else -b.X
                    let dy = if across then -b.Y else at - b.Y
                    wrap (" transform=\"translate(" + num dx + " " + num dy + ")\"") c
                    at <- at + (if across then b.W else b.H) + props.Gap
                | None -> ()
        | Padding(i, c) -> wrap (" transform=\"translate(" + num i.Left + " " + num i.Top + ")\"") c
        // a clip is also the box of a text: what aligns it
        | Clip(r, Text(t, style)) when r.X = 0.0f && r.Y = 0.0f -> text w t style r.W
        | Clip(r, Text(t, style)) ->
            w.Body.Append("<g transform=\"translate(" + num r.X + " " + num r.Y + ")\">") |> ignore
            text w t style r.W
            w.Body.Append "</g>" |> ignore
        | Clip(r, c) ->
            let url = define w "c" (fun id -> "<clipPath id=\"" + id + "\"><rect" + rect r + "/></clipPath>")
            wrap (" clip-path=\"" + url + "\"") c
        | Transform(m, c) -> wrap (" transform=\"matrix(" + num m.M11 + " " + num m.M12 + " " + num m.M21 + " " + num m.M22 + " " + num m.M31 + " " + num m.M32 + ")\"") c
        | Opacity(a, c) -> wrap (" opacity=\"" + num a + "\"") c
        | Semantic(info, c) when info.Name <> "" ->
            w.Body.Append("<g role=\"img\" aria-label=\"" + escape info.Name + "\">") |> ignore
            if info.Description <> "" then w.Body.Append("<desc>" + escape info.Description + "</desc>") |> ignore
            node w c
            w.Body.Append "</g>" |> ignore
        | Semantic(_, c) | Reactive(_, c) | Cursor(_, c) | Animated(_, c) | Blur(_, c) | ColorFilter(_, c) | BlendMode(_, c) | Mask(_, c) -> node w c

    /// The document of a scene of this size; `font` is the CSS font family of its text.
    let document (width: float32) (height: float32) (font: string) (scene: Scene) : string =
        let w = Writer()
        node w scene
        "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"" + num width + "\" height=\"" + num height + "\" viewBox=\"0 0 " + num width + " " + num height + "\" font-family=\""
        + escape font + "\">" + (if w.Defs.Length = 0 then "" else "<defs>" + w.Defs.ToString() + "</defs>") + w.Body.ToString() + "</svg>"
