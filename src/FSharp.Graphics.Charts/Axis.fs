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

    /// What months and days of the week are written with: any beginning of three letters or more counts ("Sep", "Sept", "Mon").
    let private periodWords =
        [| "january"; "february"; "march"; "april"; "may"; "june"; "july"; "august"; "september"; "october"; "november"; "december"
           "monday"; "tuesday"; "wednesday"; "thursday"; "friday"; "saturday"; "sunday" |]

    /// A part of the name of a period: a number, a numbered unit ("Q3", "H1", "W12", "FY27"), a month or a day.
    let private periodPart (part: string) : bool =
        let lower = part.ToLowerInvariant()
        let word = lower.TrimEnd [| '0' .. '9' |]
        if word.Length < lower.Length || word = "fy" then Array.contains word [| ""; "q"; "h"; "w"; "cw"; "fy" |]
        else word.Length >= 3 && periodWords |> Array.exists (fun w -> w.StartsWith(word, StringComparison.Ordinal))

    let private period (label: string) : bool =
        let parts = label.Split([| ' '; '-'; '–'; '/'; '.'; ':'; ','; '\'' |], StringSplitOptions.RemoveEmptyEntries)
        parts.Length > 0 && Array.forall periodPart parts

    /// Whether the names along an axis are a sequence (periods and numbers, in English): one that is left out is said by its neighbours.  Otherwise they are names of their own.
    let sequence (texts: string[]) : bool = texts.Length > 0 && Array.forall period texts

    /// The setting of labels up to `widest` wide on marks `slot` pixels apart: level where they have room; else slanted, where `slant` allows that (names, which are all wanted);
    /// else one in several (a sequence, whose neighbours say the rest).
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

    /// How numbers along a horizontal edge `extent` long stand: level, one in several where the closest two of them would meet.
    let numbers (engine: ITextEngine) (th: Theme) (extent: float32) (marks: Mark[]) : Setting =
        let labelled = marks |> Array.filter (fun m -> m.Text <> "")
        let slot = if labelled.Length < 2 then extent else Array.init (labelled.Length - 1) (fun i -> abs (labelled.[i + 1].At - labelled.[i].At)) |> Array.min
        setting th false slot (widest engine th (labelled |> Array.map (fun m -> m.Text)))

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

    /// The names of the slots along the bottom of `plot`, one every `slot` pixels from its left edge.  `room` is what is free below the plot (`depth` says what a setting takes): where
    /// level names would meet they are slanted if they are no `sequence` and that fits in it, else one in several is written.
    let names (engine: ITextEngine) (th: Theme) (plot: Rect) (room: float32) (slot: float32) (texts: string[]) : Scene =
        let widest = widest engine th texts
        let s = setting th (not (sequence texts) && depth th { Slanted = true; Every = 1 } widest <= room) slot widest
        let marks = texts |> Array.mapi (fun i text -> { At = plot.X + slot * (float32 i + 0.5f); Text = text; Major = true })
        scene engine th plot Side.Bottom false s (slot * float32 (if s.Slanted then 1 else s.Every)) marks

    /// The background of a plot, its grid, its tick labels and its two axes, for a chart whose both scales are numbers.  `xLabel` and `yLabel` are given the step and the value.
    let frame (engine: ITextEngine) (th: Theme) (f: Frame) (xLabel: float -> float -> string) (yLabel: float -> float -> string) : Scene =
        let p = f.Plot
        let marks (scale: Scale) (length: float32) (apart: float32) (label: float -> float -> string) : Mark[] =
            let step = Ticks.step scale.D0 scale.D1 (max 2 (int (length / apart)))
            Ticks.values scale.D0 scale.D1 step |> Array.map (fun v -> { At = Scale.map scale v; Text = label step v; Major = true })
        let xs = marks f.X p.W 96.0f xLabel
        let ys = marks f.Y p.H 44.0f yLabel
        let lines (side: Side) (marks: Mark[]) = scene engine th p side true level 0.0f (marks |> Array.map (fun m -> { m with At = MathF.Round m.At; Text = "" }))
        Group [ Parts.box p.X p.Y p.W p.H th.Plot
                lines Side.Bottom xs
                lines Side.Left ys
                Parts.box p.X (p.Y + p.H) p.W 1.0f th.Axis
                Parts.box p.X p.Y 1.0f p.H th.Axis
                scene engine th p Side.Bottom false (numbers engine th p.W xs) 80.0f xs
                scene engine th p Side.Left false level 68.0f ys ]
