namespace FSharp.Graphics.Charts

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene

/// The colours and the font of a chart.
type Theme =
    { Font: FontId
      Background: Color
      Plot: Color
      Grid: Color
      Axis: Color
      Text: Color
      Muted: Color
      /// The colours of the series, in order.
      Palette: Color[]
      Up: Color
      Down: Color
      Tip: Color
      TextPx: float32 }

module Theme =
    let private hex (h: int) = Color.hex (uint32 h)
    /// Slate with the colours of the scene gallery.
    let dark (font: FontId) : Theme =
        { Font = font; Background = hex 0x0F172A; Plot = hex 0x111C33; Grid = Color.withAlpha 0.16f (hex 0x94A3B8); Axis = hex 0x475569
          Text = hex 0xE2E8F0; Muted = hex 0x94A3B8
          Palette = [| hex 0x3B82F6; hex 0x22C55E; hex 0xF59E0B; hex 0xA78BFA; hex 0xEC4899; hex 0x06B6D4 |]
          Up = hex 0x22C55E; Down = hex 0xEF4444; Tip = hex 0x1E293B; TextPx = 12.0f }

    /// Eight series colours in an order that stays apart for the common forms of colour blindness, on the dark surface (checked with a validator of lightness, chroma, separation
    /// between neighbours and contrast, 2026-12-25).
    let vivid (font: FontId) : Theme =
        { dark font with Palette = [| hex 0x338CED; hex 0xE76624; hex 0x00A888; hex 0xD28E05; hex 0xE24D8B; hex 0x0AAC23; hex 0x9887EF; hex 0xEB6263 |] }

    /// The same eight hues stepped for a white page (reports, mail, print).  Four of them are below 3:1 against white: keep labels or a table with such a chart.
    let light (font: FontId) : Theme =
        { Font = font; Background = hex 0xFFFFFF; Plot = hex 0xFFFFFF; Grid = hex 0xE7E7E7; Axis = hex 0xBDBDBD
          Text = hex 0x191919; Muted = hex 0x666666
          Palette = [| hex 0x257DE0; hex 0xF47230; hex 0x00B894; hex 0xF2A600; hex 0xEE7FAC; hex 0x008A17; hex 0x6A4CE2; hex 0xEC4647 |]
          Up = hex 0x0AAC23; Down = hex 0xDC3C3D; Tip = hex 0xFFFFFF; TextPx = 12.0f }

/// The drawing of one chart: the plot rectangle inside the margins, and the scales that map data to it.
type Frame = { Size: Vec2; Plot: Rect; X: Scale; Y: Scale }

module Frame =
    /// A plot inside margins (left, top, right, bottom) of a chart of this size, showing [x0, x1] x [y0, y1]: y grows upwards.  The plot sits on whole pixels, so grid lines and the cells of
    /// a density map are sharp.
    let create (w: float32) (h: float32) (left: float32) (top: float32) (right: float32) (bottom: float32) (x0: float, x1: float) (y0: float, y1: float) : Frame =
        let plot = Rect.create (MathF.Round left) (MathF.Round top) (MathF.Round (max 1.0f (w - left - right))) (MathF.Round (max 1.0f (h - top - bottom)))
        { Size = Vec2.create w h
          Plot = plot
          X = Linear.create x0 x1 plot.X (plot.X + plot.W)
          Y = Linear.create y0 y1 (plot.Y + plot.H) plot.Y }

    let contains (f: Frame) (x: float32) (y: float32) : bool =
        x >= f.Plot.X && x <= f.Plot.X + f.Plot.W && y >= f.Plot.Y && y <= f.Plot.Y + f.Plot.H

/// The pieces every chart is made of; they build scenes and know nothing about the data.
module Parts =
    let box (x: float32) (y: float32) (w: float32) (h: float32) (c: Color) : Scene = Shape(Shapes.rectSimple x y w h (Solid c))
    let polygon (pts: Vec2[]) (c: Color) : Scene = if pts.Length < 3 then Empty else Shape(Path(PolygonSdf pts, Solid c, None, None))
    let dot (x: float32) (y: float32) (r: float32) (c: Color) : Scene = Shape(Shapes.circle (Vec2.create x y) r (Solid c))

    /// One line of text in a box `w` wide, aligned inside it (the box is a clip region, which is what wraps and aligns the text).  Give it room: text that does not fit wraps.
    let text (th: Theme) (size: float32) (color: Color) (align: TextAlign) (x: float32) (y: float32) (w: float32) (s: string) : Scene =
        let style = { TextStyle.defaultStyle th.Font with SizePx = size; Color = color; Align = align; Wrap = true }
        Scene.Transform(Mat3x2.translation x y, Scene.Clip(Rect.create 0.0f 0.0f w (size * 1.6f), Scene.Text(s, style)))

    let private itemWidth (th: Theme) (name: string) : float32 = 22.0f + float32 name.Length * th.TextPx * 0.58f

    /// The width of a legend, to place it against the right edge.
    let legendWidth (th: Theme) (items: (string * Color) list) : float32 =
        items |> List.sumBy (fun (name, _) -> itemWidth th name + 14.0f)

    /// Swatches and names, from `x`, `y` to the right.
    let legend (th: Theme) (x: float32) (y: float32) (items: (string * Color) list) : Scene =
        let mutable at = x
        Group [ for (name, c) in items do
                    let w = itemWidth th name
                    let here = at
                    at <- at + w + 14.0f
                    yield Group [ box here (y + 4.0f) 10.0f 10.0f c
                                  text th th.TextPx th.Text TextAlign.Left (here + 16.0f) y (w + 40.0f) name ] ]

    /// The crosshair: the two lines through the pointer, a ring on each `mark` (x, y, colour) and a card with `lines` (text, colour) beside it, kept inside the plot.
    let crosshair (th: Theme) (f: Frame) (x: float32) (y: float32) (marks: (float32 * float32 * Color) list) (lines: (string * Color) list) : Scene =
        let p = f.Plot
        let chars = lines |> List.fold (fun m (s, _) -> max m s.Length) 0
        let w = float32 chars * th.TextPx * 0.6f + 22.0f
        let lh = th.TextPx * 1.5f
        let h = float32 lines.Length * lh + 12.0f
        let cx = if x + 16.0f + w > p.X + p.W then x - 16.0f - w else x + 16.0f
        let cy = max p.Y (min (p.Y + p.H - h) (y - h * 0.5f))
        let line = Color.withAlpha 0.55f th.Muted
        Group [ box (MathF.Round x) p.Y 1.0f p.H line
                box p.X (MathF.Round y) p.W 1.0f line
                Group [ for (mx, my, c) in marks do
                            yield dot mx my 5.0f th.Background
                            yield dot mx my 3.5f c ]
                (if lines.IsEmpty then Empty
                 else
                    Group [ Shape(Shapes.roundedRect (Rect.create cx cy w h) (CornerRadius.all 6.0f) (Solid th.Tip))
                            Group [ for (i, (s, c)) in List.indexed lines ->
                                        text th th.TextPx c TextAlign.Left (cx + 10.0f) (cy + 6.0f + float32 i * lh) (w - 10.0f) s ] ]) ]

    /// The chart as one picture for assistive technology, with a name and a description of what it shows.
    let describe (id: string) (name: string) (description: string) (scene: Scene) : Scene =
        Semantic({ Semantics.create id Role.Image name with Description = description }, scene)
