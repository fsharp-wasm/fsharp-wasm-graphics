namespace FSharp.Graphics.Plot

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.Charts

/// Marks as scenes.
module internal Draw =

    let private lighter (c: Color) : Color = Color.lerp c Color.White 0.22f
    let private faded (a: float32) (c: Color) : Color = Color.withAlpha a c

    let private polygon (pts: Vec2[]) (paint: Paint) (stroke: Stroke option) (shadow: Shadow option) : Scene =
        if pts.Length < 3 then Empty else Shape(Path(PolygonSdf pts, paint, stroke, shadow))

    let private glow (style: Style) (c: Color) : Shadow option =
        if style.Glow then Some(Shadow.simple 0.0f 0.0f 10.0f (Color.withAlpha 0.55f c)) else None

    /// One mark.  `emphasis` (0 to 1) dims it when something else is under the pointer.
    let mark (th: Theme) (style: Style) (emphasis: float32) (m: Mark) : Scene =
        let g = m.Geo
        let a = m.Alpha * emphasis
        if a <= 0.004f then Empty
        else
            let c = faded a m.Fill
            match m.Kind with
            | RectMark when g.Length >= 4 && g.[2] > 0.0f && g.[3] > 0.0f ->
                let r = Rect.create g.[0] g.[1] g.[2] g.[3]
                let paint = if style.Gradient then Paint.linearV r [| { Offset = 0.0f; Color = faded a (lighter m.Fill) }; { Offset = 1.0f; Color = c } |] else Solid c
                Shape(Shapes.roundedRect r (CornerRadius.all (min style.Corner (min g.[2] g.[3] * 0.5f))) paint)
            | ArcMark when g.Length >= 6 ->
                polygon (Poly.arc g.[0] g.[1] g.[2] g.[3] g.[4] g.[5]) (Solid c) (Some(Stroke.solid th.Background 1.5f)) None
            | DotMark when g.Length >= 3 && g.[2] > 0.05f ->
                Shape(Shapes.circleFull (Vec2.create g.[0] g.[1], g.[2], Solid c, Some(Stroke.solid (faded a th.Background) 1.5f), glow style m.Fill))
            | LineMark when g.Length >= 4 ->
                polygon (Geometry.ribbon (Poly.points g 2) m.Size) (Solid c) None (glow style m.Fill)
            | BandMark when g.Length >= 6 ->
                let n = g.Length / 3
                let top = Array.init n (fun i -> Vec2.create g.[3 * i] g.[3 * i + 1])
                let bottom = Array.init n (fun i -> Vec2.create g.[3 * (n - 1 - i)] g.[3 * (n - 1 - i) + 2])
                let pts = Array.append top bottom
                let b = Rect.boundsOf (Array.toList pts)
                let paint = Paint.linearV b [| { Offset = 0.0f; Color = faded (0.55f * a) m.Fill }; { Offset = 1.0f; Color = faded (0.04f * a) m.Fill } |]
                polygon pts paint None None
            | PolyMark when g.Length >= 6 -> polygon (Poly.points g 2) (Solid c) None None
            | LabelMark when m.Text <> "" && g.Length >= 2 ->
                let size = m.Size
                let w = Axes.textWidthAt size m.Text + 16.0f
                let text = { TextStyle.defaultStyle th.Font with SizePx = size; Color = c; Align = m.Align; Wrap = true }
                let left = match m.Align with TextAlign.Left -> g.[0] | TextAlign.Right -> g.[0] - w | _ -> g.[0] - w * 0.5f
                Scene.Transform(Mat3x2.translation left (g.[1] - size * 0.8f), Scene.Clip(Rect.create 0.0f 0.0f w (size * 1.6f), Scene.Text(m.Text, text)))
            | _ -> Empty

    /// The card of a hover: a title and a row for each mark, kept inside the chart.
    let card (th: Theme) (size: Vec2) (at: Vec2) (title: string) (rows: (Color * string * string)[]) : Scene =
        let px = th.TextPx
        let lh = px * 1.6f
        let titleW = Axes.textWidth th title
        let rowW = rows |> Array.fold (fun m (_, n, v) -> max m (Axes.textWidth th n + Axes.textWidth th v + 34.0f)) 0.0f
        let w = max titleW rowW + 24.0f
        let h = (if title = "" then 0.0f else lh) + float32 rows.Length * lh + 14.0f
        let x = if at.X + 14.0f + w > size.X - 4.0f then max 4.0f (at.X - 14.0f - w) else at.X + 14.0f
        let y = max 4.0f (min (size.Y - h - 4.0f) (at.Y - h * 0.5f))
        let top = if title = "" then 0.0f else lh
        Group [ Shape(Shapes.rectFull (Rect.create x y w h, CornerRadius.all 7.0f, Solid th.Tip, Some(Stroke.solid (Color.withAlpha 0.5f th.Axis) 1.0f), Some(Shadow.simple 0.0f 6.0f 16.0f (Color.withAlpha 0.45f Color.Black))))
                (if title = "" then Empty else Parts.text th px th.Muted TextAlign.Left (x + 12.0f) (y + 7.0f) (w - 16.0f) title)
                Group [ for (i, (c, n, v)) in Array.indexed rows ->
                            let ry = y + 7.0f + top + float32 i * lh
                            Group [ Shape(Shapes.roundedRect (Rect.create (x + 12.0f) (ry + px * 0.35f) 9.0f 9.0f) (CornerRadius.all 3.0f) (Solid c))
                                    Parts.text th px th.Text TextAlign.Left (x + 28.0f) ry (w - 24.0f) n
                                    Parts.text th px th.Text TextAlign.Right (x + 8.0f) ry (w - 20.0f) v ] ] ]
