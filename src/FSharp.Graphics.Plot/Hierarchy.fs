namespace FSharp.Graphics.Plot

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.Charts

/// Charts that divide an area: the funnel and the treemap.
module Hierarchy =

    let private finite (v: float) = not (Double.IsNaN v || Double.IsInfinity v)
    let private positive (v: float) = if finite v && v > 0.0 then v else 0.0

    // ---- squarified treemap ---------------------------------------------------------------------------------------------------------------

    /// The worst aspect ratio of a row of areas laid along a side of this length (Bruls, Huizing and van Wijk).
    let private worst (row: float[]) (side: float) : float =
        let s = Array.sum row
        if s <= 0.0 || side <= 0.0 then Double.PositiveInfinity
        else max (side * side * Array.max row / (s * s)) (s * s / (side * side * Array.min row))

    /// Rectangles with the areas proportional to `values`, filling `r`, as squarish as can be; the rectangle of `values.[i]` is at `i` (a value of nothing gets an empty one).
    let squarify (values: float[]) (r: Rect) : Rect[] =
        let n = values.Length
        let out = Array.create n (Rect.create r.X r.Y 0.0f 0.0f)
        let order = Array.init n id |> Array.filter (fun i -> values.[i] > 0.0) |> Array.sortBy (fun i -> -values.[i])
        let total = order |> Array.sumBy (fun i -> values.[i])
        if total > 0.0 && r.W > 0.0f && r.H > 0.0f then
            let scale = float r.W * float r.H / total
            let areas = order |> Array.map (fun i -> values.[i] * scale)
            let mutable x = float r.X
            let mutable y = float r.Y
            let mutable w = float r.W
            let mutable h = float r.H
            let mutable i = 0
            while i < areas.Length do
                let side = min w h
                let mutable j = i + 1
                while j < areas.Length && worst (Array.sub areas i (j - i + 1)) side <= worst (Array.sub areas i (j - i)) side do j <- j + 1
                let row = Array.sub areas i (j - i)
                let sum = Array.sum row
                if w >= h then
                    // a column on the left, as wide as its areas ask for
                    let cw = if h > 0.0 then sum / h else 0.0
                    let mutable cy = y
                    for k in 0 .. row.Length - 1 do
                        let rh = if cw > 0.0 then row.[k] / cw else 0.0
                        out.[order.[i + k]] <- Rect.create (float32 x) (float32 cy) (float32 cw) (float32 rh)
                        cy <- cy + rh
                    x <- x + cw
                    w <- w - cw
                else
                    let rh = if w > 0.0 then sum / w else 0.0
                    let mutable cx = x
                    for k in 0 .. row.Length - 1 do
                        let cw = if rh > 0.0 then row.[k] / rh else 0.0
                        out.[order.[i + k]] <- Rect.create (float32 cx) (float32 y) (float32 cw) (float32 rh)
                        cx <- cx + cw
                    y <- y + rh
                    h <- h - rh
                i <- j
        out

    let private inset (r: Rect) (d: float32) : Rect = Rect.create (r.X + d) (r.Y + d) (max 0.0f (r.W - d * 2.0f)) (max 0.0f (r.H - d * 2.0f))

    /// Each series is a group; its values are the leaves, named by the categories.
    let treemap (spec: Spec) (view: View) (all: (int * Series)[]) : Plan =
        let th = view.Theme
        let shown = all |> Array.filter (fun (_, s) -> not (View.isHidden view s.Name))
        let items = all |> Array.map (fun (i, s) -> (s.Name, (match s.Color with Some c -> c | None -> Page.colour th i), not (View.isHidden view s.Name)))
        let (inner, legend) = Page.layout th spec view.Size items
        let grouped = shown.Length > 1
        let groupSum (s: Series) = s.Ys |> Array.sumBy positive
        let groupRects = squarify (shown |> Array.map (fun (_, s) -> groupSum s)) inner
        let marks = ResizeArray<Mark>()
        let head = th.TextPx * 1.7f
        shown |> Array.iteri (fun g (idx, s) ->
            let color = match s.Color with Some c -> c | None -> Page.colour th idx
            let box = groupRects.[g]
            if box.W > 2.0f && box.H > 2.0f then
                let body = if grouped && box.H > head * 2.0f then Rect.create box.X (box.Y + head) box.W (box.H - head) else box
                if grouped && box.H > head * 2.0f then
                    marks.Add { Mark.make ("tm/" + s.Name) LabelMark [| box.X + box.W * 0.5f; box.Y + head * 0.5f + 1.0f |] th.Text with Size = th.TextPx; Text = Axes.fit th (box.W - 8.0f) s.Name; Order = g }
                let leaves = squarify (s.Ys |> Array.map positive) (inset body 1.5f)
                let hi = max 1 (s.Ys.Length - 1)
                for i in 0 .. s.Ys.Length - 1 do
                    let r = leaves.[i]
                    let v = positive s.Ys.[i]
                    if v > 0.0 && r.W > 1.0f && r.H > 1.0f then
                        let name = Cartesian.catName spec i
                        let fill = Color.lerp color th.Background (0.1f + 0.38f * float32 i / float32 hi)
                        let cx = r.X + r.W * 0.5f
                        let cy = r.Y + r.H * 0.5f
                        let tip = { Title = s.Name; Name = name; Value = Fmt.value v + " · " + Fmt.percent (v / groupSum s * 100.0) }
                        let m = { Mark.make ("tm/" + s.Name + "/" + name) RectMark [| r.X; r.Y; r.W; r.H |] fill with Origin = [| cx; cy; 0.0f; 0.0f |]; Order = g * 4 + i }
                        marks.Add { m with Tip = tip }
                        let text = Axes.fit th (r.W - 8.0f) name
                        if r.H > th.TextPx * 2.6f && r.W > 36.0f && text <> "" then
                            let ink = Radial.ink th fill
                            marks.Add { Mark.make ("tm/" + s.Name + "/" + name + "/label") LabelMark [| cx; cy - th.TextPx * 0.5f |] ink with Size = th.TextPx; Text = text; Order = g * 4 + i; Origin = [| cx; cy |] }
                            marks.Add { Mark.make ("tm/" + s.Name + "/" + name + "/value") LabelMark [| cx; cy + th.TextPx * 0.95f |] (Color.withAlpha 0.8f ink) with Size = th.TextPx * 0.9f; Text = Fmt.value v; Order = g * 4 + i; Origin = [| cx; cy |] })
        { Head = Describe.head spec; View = view; Plot = inner; Legend = legend
          Target = { Marks = marks.ToArray(); Domains = [||] }
          Chrome = (fun _ -> Empty); Front = (fun _ -> Empty); Pick = Nearest }

    // ---- funnel ---------------------------------------------------------------------------------------------------------------------------

    /// Stages from top to bottom, each as wide as its value; the first series, the stages named by the categories.
    let funnel (spec: Spec) (view: View) (s: Series) : Plan =
        let th = view.Theme
        let name i = Cartesian.catName spec i
        let items = Array.init s.Ys.Length (fun i -> (name i, Page.colour th i, not (View.isHidden view (name i))))
        let (inner, legend) = Page.layout th spec view.Size items
        let stages = [| for i in 0 .. s.Ys.Length - 1 do if not (View.isHidden view (name i)) && positive s.Ys.[i] > 0.0 then yield i |]
        let top = if stages.Length = 0 then 1.0 else stages |> Array.fold (fun m i -> max m s.Ys.[i]) 0.0
        let first = if stages.Length = 0 then 1.0 else s.Ys.[stages.[0]]
        let n = stages.Length
        let gap = 3.0f
        let h = if n = 0 then 0.0f else (inner.H - gap * float32 (n - 1)) / float32 n
        let cx = inner.X + inner.W * 0.5f
        let widthOf (v: float) = inner.W * 0.92f * float32 (v / top)
        let marks = ResizeArray<Mark>()
        stages |> Array.iteri (fun k i ->
            let v = s.Ys.[i]
            let next = if k + 1 < n then s.Ys.[stages.[k + 1]] else v * 0.8
            let wTop = widthOf v * 0.5f
            let wBot = widthOf next * 0.5f
            let y0 = inner.Y + float32 k * (h + gap)
            let y1 = y0 + h
            let geo = [| cx - wTop; y0; cx + wTop; y0; cx + wBot; y1; cx - wBot; y1 |]
            let origin = [| cx; y0; cx; y0; cx; y1; cx; y1 |]
            let color = Page.colour th i
            let tip = { Title = s.Name; Name = name i; Value = Fmt.value v + " · " + Fmt.percent (v / first * 100.0) }
            marks.Add { Mark.make ("funnel/" + name i) PolyMark geo color with Origin = origin; Order = k; Tip = tip }
            let text = name i + "  " + Fmt.value v
            marks.Add { Mark.make ("funnel/" + name i + "/label") LabelMark [| cx; (y0 + y1) * 0.5f |] (Radial.ink th color) with Size = th.TextPx; Text = Axes.fit th (wBot * 2.0f - 8.0f) text; Order = k; Origin = [| cx; (y0 + y1) * 0.5f |] })
        { Head = Describe.head spec; View = view; Plot = inner; Legend = legend
          Target = { Marks = marks.ToArray(); Domains = [||] }
          Chrome = (fun _ -> Empty); Front = (fun _ -> Empty); Pick = Nearest }
