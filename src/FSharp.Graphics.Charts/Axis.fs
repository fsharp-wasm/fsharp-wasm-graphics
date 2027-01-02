namespace FSharp.Graphics.Charts

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene

/// The visible form of a scale along one edge of a plot: its grid lines, and labels that are measured and keep apart.
module Axis =
    [<RequireQualifiedAccess>]
    type Side =
        | Left
        | Right
        | Bottom
        | Top

    /// One mark of an axis: where it stands along the edge (a pixel), its text ("" for a line without one) and whether it is a major one.
    [<Struct>]
    type Mark = { At: float32; Text: string; Major: bool }

    /// How the labels along a horizontal edge stand so that they keep apart: level or slanted by 45°, and one in how many of them.
    [<Struct>]
    type Setting = { Slanted: bool; Every: int }

    let level : Setting = { Slanted = false; Every = 1 }

    /// The text engine where there is no font to ask: every character as wide as an average glyph, on the wide side.
    let estimate : ITextEngine =
        { new ITextEngine with
            member _.Layout(text, style, _) =
                { Glyphs = [||]; Width = float32 text.Length * style.SizePx * 0.58f; Height = style.SizePx * style.LineHeight } }

    /// The width of a text at the size of the theme, as the engine sets it.
    let width (engine: ITextEngine) (th: Theme) (s: string) : float32 =
        engine.Layout(s, { TextStyle.defaultStyle th.Font with SizePx = th.TextPx }, 0.0f).Width

    let widest (engine: ITextEngine) (th: Theme) (texts: string[]) : float32 = texts |> Array.fold (fun m s -> max m (width engine th s)) 0.0f

    let private shortened (engine: ITextEngine) (th: Theme) (room: float32) (cut: int -> string) (s: string) : string =
        if width engine th s <= room then s
        else
            let mutable n = s.Length - 1
            while n > 0 && width engine th (cut n) > room do n <- n - 1
            if n > 0 then cut n else ""

    /// `s` if it fits in `room` pixels, else as much of its beginning as does, ended by an ellipsis.
    let fit (engine: ITextEngine) (th: Theme) (room: float32) (s: string) : string =
        shortened engine th room (fun n -> s.Substring(0, n) + "…") s

    /// The same, but cut in the middle: names that begin alike differ at their end ("Warehouse Lusaka 7").
    let fitMiddle (engine: ITextEngine) (th: Theme) (room: float32) (s: string) : string =
        shortened engine th room (fun n -> s.Substring(0, n / 2) + "…" + s.Substring(s.Length - (n - n / 2))) s

    /// The setting of labels up to `widest` wide on marks `slot` pixels apart: level where they have room; else slanted, where `slant` allows that (names, which are all wanted);
    /// else one in several (numbers, whose neighbours say the rest).
    let setting (th: Theme) (slant: bool) (slot: float32) (widest: float32) : Setting =
        let every (need: float32) = max 1 (int (MathF.Ceiling(need / max 1.0f slot)))
        if widest + 8.0f <= slot then level
        elif slant then { Slanted = true; Every = every (th.TextPx * 1.8f) }
        else { Slanted = false; Every = every (widest + 8.0f) }

    /// A slanted label is cut beyond this, so that long names do not eat the plot.
    let private longest = 120.0f

    /// How far a slanted label reaches to the left of its mark: what a plot has to leave free before its first one.
    let reach (s: Setting) (widest: float32) : float32 = if s.Slanted then min longest widest * 0.7072f + 6.0f else 0.0f

    /// The room the labels of this setting take below a plot.
    let depth (th: Theme) (s: Setting) (widest: float32) : float32 =
        let flat = th.TextPx * 2.4f
        if s.Slanted then max flat ((min longest widest + th.TextPx * 1.4f) * 0.7072f + 10.0f) else flat

    /// The grid lines (across the plot, when `grid`) and the labels of the marks on one side of `plot`.  `box` is the room of one label: its width below or above the plot, and the
    /// least width beside it.  Marks with a text are counted for `Setting.Every`.
    let scene (engine: ITextEngine) (th: Theme) (plot: Rect) (side: Side) (grid: bool) (s: Setting) (box: float32) (marks: Mark[]) : Scene =
        let muted (align: TextAlign) (x: float32) (y: float32) (w: float32) (text: string) = Parts.text th th.TextPx th.Muted align x y w text
        let beside (align: TextAlign) (at: float32) (text: string) =
            let w = max box (width engine th text + 4.0f)
            let x = if align = TextAlign.Right then plot.X - 8.0f - w else plot.X + plot.W + 8.0f
            muted align x (at - th.TextPx * 0.8f) w text
        let along (y: float32) (at: float32) (text: string) =
            if s.Slanted then
                // ends under its mark and runs down to the left
                let pivot = Vec2.create at (y + th.TextPx * 0.5f)
                Scene.rotate -45.0f pivot (muted TextAlign.Right (at - longest) (pivot.Y - th.TextPx * 0.8f) longest (fitMiddle engine th longest text))
            else muted TextAlign.Center (at - box * 0.5f) y box (fit engine th box text)
        let mutable labelled = 0
        Group [ for m in marks do
                    if grid then
                        let colour = if m.Major then th.Grid else Color.withAlpha 0.4f th.Grid
                        yield (match side with
                               | Side.Bottom
                               | Side.Top -> Parts.box m.At plot.Y 1.0f plot.H colour
                               | _ -> Parts.box plot.X m.At plot.W 1.0f colour)
                    if m.Text <> "" then
                        if labelled % s.Every = 0 then
                            yield (match side with
                                   | Side.Left -> beside TextAlign.Right m.At m.Text
                                   | Side.Right -> beside TextAlign.Left m.At m.Text
                                   | Side.Bottom -> along (plot.Y + plot.H + 6.0f) m.At m.Text
                                   | Side.Top -> along (plot.Y - th.TextPx * 1.8f) m.At m.Text)
                        labelled <- labelled + 1 ]
