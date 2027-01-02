namespace FSharp.Graphics.Plot

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.Charts

/// What a layout needs besides the spec: the size of the chart, its colours, the names that the viewer has switched off in the legend (series, or the slices of a pie) and the names of
/// the data that are selected (`Mark.Ties`), which the drawing keeps lit and no layout reads.
/// `Text` measures the labels of the axes: the host's engine where it has one (`{ view with Text = engine }`), else an average glyph.
type View = { Size: Vec2; Theme: Theme; Hidden: string[]; Selected: string[]; Text: ITextEngine }

module View =
    let make (w: float32) (h: float32) (theme: Theme) : View = { Size = Vec2.create w h; Theme = theme; Hidden = [||]; Selected = [||]; Text = Axis.estimate }
    let isHidden (v: View) (name: string) : bool = Array.contains name v.Hidden
    let private flip (name: string) (names: string[]) : string[] =
        if Array.contains name names then names |> Array.filter (fun n -> n <> name) else Array.append names [| name |]
    /// Nothing about the layout would differ: the same size, the same names switched off, and the same theme and text
    /// engine (by reference: they are made once and kept).
    let same (a: View) (b: View) : bool = a.Size = b.Size && obj.ReferenceEquals(a.Theme, b.Theme) && obj.ReferenceEquals(a.Text, b.Text) && a.Hidden = b.Hidden
    /// The view with `name` switched off, or on again when it was off.
    let toggle (v: View) (name: string) : View = { v with Hidden = flip name v.Hidden }
    /// The view with `name` of the data selected, or no longer.
    let select (v: View) (name: string) : View = { v with Selected = flip name v.Selected }

/// One entry of the legend and the box it occupies, which is what a click on it hits.
type LegendItem = { Name: string; Color: Color; On: bool; Box: Rect }

/// What every chart says about itself, whatever made it: its titles, what it tells assistive technology, how its marks look and how they move.
type Head =
    { Title: string
      Subtitle: string
      Says: string
      Style: Style
      Motion: Motion }

module Head =
    let empty : Head = { Title = ""; Subtitle = ""; Says = ""; Style = Style.standard; Motion = Motion.standard }

/// What the pointer picks.
type Pick =
    /// The mark under it (or nearest to it).
    | Nearest
    /// Every mark of the category it is over: the categories run across the plot.
    | Across
    /// The same, the categories running down the plot.
    | Down
    /// A chart made of charts: each panel picks for itself among the marks whose keys begin with its `Key`.
    | Panels of Panel[]

and Panel = { Area: Rect; Key: string; Plot: Rect; Pick: Pick }

/// A chart laid out for one view: where the plot is, the marks it is made of (the target of the next tween), what stands behind them (`Chrome`, drawn from the domains
/// that the tween is at), what stands in front of them (`Front`: the labels of the annotations, which a bar must not cover), and the legend.
type Plan =
    { Head: Head
      View: View
      Plot: Rect
      Legend: LegendItem[]
      Target: Keyframe
      Chrome: float[] -> Scene
      Front: float[] -> Scene
      Pick: Pick }

/// Numbers as text.
module Fmt =
    let private trim (s: string) : string = if s.Contains "." then s.TrimEnd('0').TrimEnd('.') else s

    let private finite (v: float) : bool = v - v = 0.0

    /// A value in a card or on a mark: 12, 3.5, 12 400, 1.25M.  The unit is chosen by what the number is after rounding: 999 999.5 is `1M`, not `1 000 000`.
    let value (v: float) : string =
        let a = abs v
        if not (finite v) then Format.fixedPoint 0 v
        elif a >= 999995000.0 then trim (Format.fixedPoint 2 (v / 1.0e9)) + "G"
        elif a >= 999999.5 then trim (Format.fixedPoint 2 (v / 1.0e6)) + "M"
        elif a >= 1.0e4 then Format.grouped v
        elif a >= 100.0 then trim (Format.fixedPoint 1 v)
        elif a >= 1.0 then trim (Format.fixedPoint 2 v)
        elif a = 0.0 then "0"
        else trim (Format.fixedPoint 3 v)

    /// A percent with one decimal, without a zero that says nothing: 12.5%, 12%.  What is not a number is not a percent.
    let percent (v: float) : string =
        let t = Format.fixedPoint 1 v
        if finite v then trim t + "%" else t

/// What a chart of a spec says about itself.
module Describe =
    let private kind (k: ChartKind) =
        match k with
        | LineChart -> "line" | AreaChart -> "area" | BarChart -> "bar" | ScatterChart -> "scatter" | BubbleChart -> "bubble" | WaterfallChart -> "waterfall"
        | PieChart -> "pie" | DonutChart -> "donut" | PolarChart -> "polar area" | RadarChart -> "radar" | GaugeChart -> "gauge" | FunnelChart -> "funnel" | TreemapChart -> "treemap"

    /// Its kinds, series and ranges.
    let spec (spec: Spec) : string =
        let one (s: Series) =
            let ys = s.Ys |> Array.filter (fun v -> not (Double.IsNaN v))
            if ys.Length = 0 then s.Name + " (" + kind s.Kind + ", no values)"
            else s.Name + " (" + kind s.Kind + ", " + string ys.Length + " values from " + Fmt.value (Array.min ys) + " to " + Fmt.value (Array.max ys) + ")"
        String.Join("; ", spec.Series |> Array.map one) + (if spec.Categories.Length > 0 then ". Categories: " + String.Join(", ", spec.Categories) else "")

    let head (s: Spec) : Head = { Title = s.Title; Subtitle = s.Subtitle; Says = spec s; Style = s.Style; Motion = s.Motion }

/// The frame around a chart: its titles and its legend, and the room they leave.
module Page =
    let private pad = 14.0f

    /// The colour of the `i`-th series or slice.
    let colour (th: Theme) (i: int) : Color = th.Palette.[i % th.Palette.Length]

    let private itemWidth (th: Theme) (name: string) : float32 = 18.0f + Axes.textWidth th name + 18.0f

    /// The area that is left for the chart (its plot and its axis labels) and the legend items with their boxes.
    let frame (th: Theme) (title: string) (subtitle: string) (at: LegendAt) (size: Vec2) (items: (string * Color * bool)[]) : Rect * LegendItem[] =
        let px = th.TextPx
        let head = (if title <> "" then px * 2.0f else 0.0f) + (if subtitle <> "" then px * 1.6f else 0.0f) + (if title <> "" || subtitle <> "" then 6.0f else 0.0f)
        let rowH = px * 2.0f
        // what has no name has nothing to say in a legend
        let items = items |> Array.filter (fun (n, _, _) -> n <> "")
        match at with
        | LegendRight when items.Length > 0 ->
            let w = items |> Array.fold (fun m (n, _, _) -> max m (itemWidth th n)) 0.0f
            let boxes = items |> Array.mapi (fun i (n, c, on) -> { Name = n; Color = c; On = on; Box = Rect.create (size.X - pad - w) (pad + head + float32 i * rowH) w rowH })
            (Rect.create pad (pad + head) (max 40.0f (size.X - pad * 2.0f - w - 8.0f)) (max 40.0f (size.Y - pad * 2.0f - head)), boxes)
        | (LegendTop | LegendBottom) when items.Length > 0 ->
            // rows of items, centred, as many as the width asks for
            let room = max 80.0f (size.X - pad * 2.0f)
            let widths = items |> Array.map (fun (n, _, _) -> itemWidth th n)
            let rowOf = Array.zeroCreate<int> items.Length
            let mutable row = 0
            let mutable used = 0.0f
            for i in 0 .. items.Length - 1 do
                if used > 0.0f && used + widths.[i] > room then
                    row <- row + 1
                    used <- 0.0f
                rowOf.[i] <- row
                used <- used + widths.[i]
            let rows = row + 1
            let rowWidth (r: int) = Array.fold2 (fun s k w -> if k = r then s + w else s) 0.0f rowOf widths
            let top = (at = LegendTop)
            let y0 = if top then pad + head else size.Y - pad - float32 rows * rowH
            let cursor = Array.init rows (fun r -> (size.X - rowWidth r) * 0.5f)
            let boxes =
                items |> Array.mapi (fun i (n, c, on) ->
                    let r = rowOf.[i]
                    let x = cursor.[r]
                    cursor.[r] <- x + widths.[i]
                    { Name = n; Color = c; On = on; Box = Rect.create x (y0 + float32 r * rowH) widths.[i] rowH })
            let used = float32 rows * rowH + 4.0f
            let inner =
                if top then Rect.create pad (pad + head + used) (size.X - pad * 2.0f) (max 40.0f (size.Y - pad * 2.0f - head - used))
                else Rect.create pad (pad + head) (size.X - pad * 2.0f) (max 40.0f (size.Y - pad * 2.0f - head - used))
            (inner, boxes)
        | _ -> (Rect.create pad (pad + head) (max 40.0f (size.X - pad * 2.0f)) (max 40.0f (size.Y - pad * 2.0f - head)), [||])

    /// The room of a chart of this spec.
    let layout (th: Theme) (spec: Spec) (size: Vec2) (items: (string * Color * bool)[]) : Rect * LegendItem[] = frame th spec.Title spec.Subtitle spec.Legend size items

    let heading (th: Theme) (title: string) (subtitle: string) (size: Vec2) : Scene =
        let px = th.TextPx
        Group [ (if title = "" then Empty else Parts.text th (px * 1.35f) th.Text TextAlign.Left pad pad (size.X - pad * 2.0f) title)
                (if subtitle = "" then Empty
                 else Parts.text th px th.Muted TextAlign.Left pad (pad + (if title = "" then 0.0f else px * 2.0f)) (size.X - pad * 2.0f) subtitle) ]

    /// The legend; an item that is switched off is dimmed and struck through.
    let legend (th: Theme) (items: LegendItem[]) : Scene =
        Group [ for it in items ->
                    let b = it.Box
                    let c = if it.On then it.Color else Color.withAlpha 0.35f th.Muted
                    let ink = if it.On then th.Text else Color.withAlpha 0.6f th.Muted
                    Group [ Shape(Shapes.roundedRect (Rect.create (b.X + 4.0f) (b.Y + b.H * 0.5f - 5.0f) 10.0f 10.0f) (CornerRadius.all 3.0f) (Solid c))
                            Parts.text th th.TextPx ink TextAlign.Left (b.X + 20.0f) (b.Y + b.H * 0.5f - th.TextPx * 0.8f) (b.W - 18.0f) it.Name
                            (if it.On then Empty else Parts.box (b.X + 20.0f) (b.Y + b.H * 0.5f) (Axes.textWidth th it.Name) 1.0f ink) ] ]
