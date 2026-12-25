namespace FSharp.Graphics.Figures

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Charts
open FSharp.Graphics.Plot

/// Values on a grid and across many measures: heatmap, calendar, parallel coordinates.  Magnitude is one hue, from the colour of the plot to the first colour of the palette.
module Grid =

    let private extent (values: float seq) : float * float =
        let mutable lo = Double.PositiveInfinity
        let mutable hi = Double.NegativeInfinity
        for v in values do
            if Kit.finite v then
                lo <- min lo v
                hi <- max hi v
        if lo > hi then (0.0, 0.0) else (lo, hi)

    let private share (lo: float, hi: float) (v: float) = if hi > lo then float32 ((v - lo) / (hi - lo)) else 1.0f

    let private shade (th: Theme) (t: float32) : Color = Color.lerp th.Plot (Kit.colour th 0) (0.18f + 0.82f * t)

    /// A heatmap: a cell for every row and column, `values.[row].[column]`; a cell without a value stays empty.  Cells tie to their row and their column.
    let heatmap (title: string) (rows: string[]) (columns: string[]) (values: float[][]) : Figure =
        let range = extent (values |> Seq.concat)
        let says = "Heatmap of " + string rows.Length + " rows and " + string columns.Length + " columns, values from " + Fmt.value (fst range) + " to " + Fmt.value (snd range)
        Figure.make (fun view ->
            let th = view.Theme
            Kit.plan (Kit.head title says) [||] view (fun room ->
                let margin = min 140.0f (12.0f + (rows |> Array.fold (fun m s -> max m (Axes.textWidth th s)) 0.0f))
                let foot = th.TextPx * 2.0f
                let w = max 1.0f ((room.W - margin) / float32 (max 1 columns.Length))
                let h = max 1.0f ((room.H - foot) / float32 (max 1 rows.Length))
                let left = room.X + margin
                let cells =
                    [| for r in 0 .. rows.Length - 1 do
                         for c in 0 .. columns.Length - 1 do
                             if r < values.Length && c < values.[r].Length && Kit.finite values.[r].[c] then
                                 let v = values.[r].[c]
                                 let box = Rect.create (left + float32 c * w + 1.0f) (room.Y + float32 r * h + 1.0f) (max 0.5f (w - 2.0f)) (max 0.5f (h - 2.0f))
                                 let fill = shade th (share range v)
                                 yield { Kit.rect ("cell/" + rows.[r] + "/" + columns.[c]) box fill with
                                            Origin = [| box.X + box.W * 0.5f; box.Y + box.H * 0.5f; 0.0f; 0.0f |]; Ties = [| rows.[r]; columns.[c] |]
                                            Tip = Kit.tip (rows.[r] + " · " + columns.[c]) rows.[r] (Fmt.value v); Order = r + c }
                                 // the value in the cell where it fits
                                 let text = Fmt.value v
                                 if Axes.textWidth th text + 6.0f <= w && th.TextPx + 4.0f <= h then
                                     yield { Kit.label ("value/" + rows.[r] + "/" + columns.[c]) (Vec2.create (box.X + box.W * 0.5f) (box.Y + box.H * 0.5f)) th.TextPx (Kit.ink fill) text with
                                                Ties = [| rows.[r]; columns.[c] |]; Order = r + c } |]
                let names =
                    [| for r in 0 .. rows.Length - 1 do
                         if h >= th.TextPx then
                             let name = Kit.fit th (margin - 4.0f) rows.[r]
                             let p = Vec2.create (left - 6.0f) (room.Y + (float32 r + 0.5f) * h)
                             yield { Kit.label ("row/" + rows.[r]) p th.TextPx th.Muted name with Ties = [| rows.[r] |]; Align = TextAlign.Right }
                       // every how many columns a name stands, so that the names do not run into each other
                       let widest = columns |> Array.fold (fun m s -> max m (Axes.textWidth th s)) 0.0f
                       let every = max 1 (int (MathF.Ceiling((widest + 6.0f) / w)))
                       for c in 0 .. every .. columns.Length - 1 do
                           let p = Vec2.create (left + (float32 c + 0.5f) * w) (room.Y + float32 rows.Length * h + th.TextPx)
                           yield { Kit.label ("col/" + columns.[c]) p th.TextPx th.Muted columns.[c] with Ties = [| columns.[c] |] } |]
                Kit.drawing (Array.append cells names)))

    let private months = [| "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" |]

    /// A calendar: a cell for every day, the weeks as columns, Monday at the top, one band a year.  `days` are counts of days since 1970-01-01.
    let calendar (title: string) (days: int[]) (values: float[]) : Figure =
        let n = min days.Length values.Length
        let range = extent (Seq.truncate n values)
        let dated =
            Array.init n (fun i ->
                let y, m, d = Time.civil (int64 days.[i])
                (days.[i], values.[i], y, m, d))
        let years = dated |> Array.map (fun (_, _, y, _, _) -> y) |> Array.distinct |> Array.sort
        let says = "Calendar of " + string n + " days, values from " + Fmt.value (fst range) + " to " + Fmt.value (snd range)
        // 1970-01-01 was a Thursday
        let weekday (day: int) = (((day + 3) % 7) + 7) % 7
        Figure.make (fun view ->
            let th = view.Theme
            Kit.plan (Kit.head title says) [||] view (fun room ->
                let margin = Axes.textWidth th "0000" + 10.0f
                let head = th.TextPx * 1.6f
                let bandH = room.H / float32 (max 1 years.Length)
                let cell = max 1.0f (min ((room.W - margin) / 54.0f) ((bandH - head - 6.0f) / 7.0f))
                let marks =
                    years |> Array.mapi (fun row year ->
                        let own = dated |> Array.filter (fun (_, _, y, _, _) -> y = year)
                        // the day count of the first of January of this year
                        let day0, _, _, m0, d0 = own |> Array.minBy (fun (day, _, _, _, _) -> day)
                        let ofMonth = [| 0; 31; 59; 90; 120; 151; 181; 212; 243; 273; 304; 334 |]
                        let leap = year % 4 = 0 && (year % 100 <> 0 || year % 400 = 0)
                        let january = day0 - (ofMonth.[m0 - 1] + (if leap && m0 > 2 then 1 else 0) + d0 - 1)
                        let top = room.Y + float32 row * bandH + head
                        let week (day: int) = (day - january + weekday january) / 7
                        let cells =
                            own |> Array.choose (fun (day, v, _, m, d) ->
                                if not (Kit.finite v) then None
                                else
                                    let r = Rect.create (room.X + margin + float32 (week day) * cell + 1.0f) (top + float32 (weekday day) * cell + 1.0f) (max 0.5f (cell - 2.0f)) (max 0.5f (cell - 2.0f))
                                    let date = string year + "-" + (if m < 10 then "0" else "") + string m + "-" + (if d < 10 then "0" else "") + string d
                                    Some { Kit.rect ("day/" + date) r (shade th (share range v)) with
                                              Origin = [| r.X + r.W * 0.5f; r.Y + r.H * 0.5f; 0.0f; 0.0f |]; Ties = [| string year; months.[m - 1] + " " + string year; date |]
                                              Tip = Kit.tip date "value" (Fmt.value v); Order = week day })
                        let labels =
                            [| yield Kit.label ("year/" + string year) (Vec2.create (room.X + margin * 0.5f) (top + cell * 3.5f)) th.TextPx th.Muted (string year)
                               for m in 0 .. 11 do
                                   let first = january + ofMonth.[m] + (if leap && m > 1 then 1 else 0)
                                   if Axes.textWidth th months.[m] < cell * 4.0f then
                                       let p = Vec2.create (room.X + margin + (float32 (week first) + 1.5f) * cell) (top - head * 0.5f)
                                       yield Kit.label ("month/" + string year + "/" + string m) p th.TextPx th.Muted months.[m] |]
                        Array.append cells labels)
                    |> Array.concat
                Kit.drawing marks))

    /// Parallel coordinates: an axis for every measure, a line for every item through its values, `items.[i].[measure]`.  A line ties to its item and to its group; the groups are
    /// the legend.
    let parallel' (title: string) (measures: string[]) (names: string[]) (groups: string[]) (items: float[][]) : Figure =
        let ranges = Array.init measures.Length (fun k -> extent (items |> Seq.choose (fun it -> if k < it.Length then Some it.[k] else None)))
        let kinds = groups |> Array.distinct
        let says = "Parallel coordinates of " + string items.Length + " items over " + String.Join(", ", measures)
        Figure.make (fun view ->
            let th = view.Theme
            Kit.plan (Kit.head title says) (Kit.items view kinds) view (fun room ->
                let head = th.TextPx * 2.8f
                let foot = th.TextPx * 1.6f
                let inset = 40.0f
                let x k = room.X + inset + (room.W - 2.0f * inset) * (if measures.Length < 2 then 0.5f else float32 k / float32 (measures.Length - 1))
                let y k v = room.Y + head + (room.H - head - foot) * (1.0f - share ranges.[k] v)
                let lines =
                    [| for i in 0 .. items.Length - 1 do
                         let group = if i < groups.Length then groups.[i] else ""
                         if group = "" || not (View.isHidden view group) then
                             let name = if i < names.Length then names.[i] else string (i + 1)
                             let points = [| for k in 0 .. min measures.Length items.[i].Length - 1 do if Kit.finite items.[i].[k] then yield Vec2.create (x k) (y k items.[i].[k]) |]
                             if points.Length > 1 then
                                 let colour = Kit.colour th (max 0 (Array.IndexOf(kinds, group)))
                                 let values = String.Join(" · ", Array.init (min measures.Length items.[i].Length) (fun k -> measures.[k] + " " + Fmt.value items.[i].[k]))
                                 yield { Kit.line ("item/" + name) points 1.5f (Color.withAlpha 0.7f colour) with
                                            Ties = (if group = "" then [| name |] else [| name; group |]); Tip = Kit.tip name group values; Order = i % 20 } |]
                let axes =
                    [| for k in 0 .. measures.Length - 1 do
                         let lo, hi = ranges.[k]
                         let px = x k
                         yield Kit.line ("axis/" + measures.[k]) [| Vec2.create px (room.Y + head); Vec2.create px (room.Y + room.H - foot) |] 1.0f th.Axis
                         yield Kit.label ("axis-name/" + measures.[k]) (Vec2.create px (room.Y + th.TextPx * 0.6f)) th.TextPx th.Text measures.[k]
                         yield Kit.label ("axis-max/" + measures.[k]) (Vec2.create px (room.Y + head - th.TextPx * 0.6f)) (th.TextPx * 0.85f) th.Muted (Fmt.value hi)
                         yield Kit.label ("axis-min/" + measures.[k]) (Vec2.create px (room.Y + room.H - foot * 0.5f)) (th.TextPx * 0.85f) th.Muted (Fmt.value lo) |]
                Kit.drawing (Array.append axes lines)))
