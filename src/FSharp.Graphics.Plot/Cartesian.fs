namespace FSharp.Graphics.Plot

open System
open System.Collections.Generic
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.Charts

/// The marks of a chart with axes: lines and areas (straight, smooth or stepped, stacked or not), bars (grouped, stacked, in a percent, lying down), scatter and bubble plots, waterfalls.
module internal Cartesian =

    /// One series in data space: its points (x, the end of the segment and the start of it), and what it needs to be drawn.
    type Layer =
        { Ser: Series
          Index: int
          /// 1 the value axis, 2 the secondary one
          Axis: int
          Color: Color
          X: float[]
          Lo: float[]
          Hi: float[]
          Raw: float[]
          Colors: Color[]
          Slot: int
          Slots: int }

    let private isBars (k: ChartKind) = (k = BarChart)
    let private isLines (k: ChartKind) = (k = LineChart || k = AreaChart || k = ScatterChart || k = BubbleChart)
    let private finite (v: float) = not (Double.IsNaN v || Double.IsInfinity v)

    let catName (spec: Spec) (i: int) : string = if i < spec.Categories.Length then spec.Categories.[i] else string (i + 1)

    // ---- from series to layers ------------------------------------------------------------------------------------------------------------

    let private layers (th: Theme) (spec: Spec) (shown: (int * Series)[]) (nCats: int) (numericX: bool) : Layer[] =
        // the slot of each bar series: its own when the bars are side by side, its group's when they are stacked
        let barSeries = shown |> Array.filter (fun (_, s) -> isBars s.Kind)
        let groups = ResizeArray<string>()
        for (_, s) in barSeries do
            let g = if spec.Stacking = Grouped then s.Name else s.Group
            if not (groups.Contains g) then groups.Add g
        let slotOf (s: Series) = groups.IndexOf(if spec.Stacking = Grouped then s.Name else s.Group)
        // running tops of the stacks, by category: positive and negative apart
        let tops = Dictionary<string, float[]>()
        let stack (key: string) (sign: int) : float[] =
            let k = key + (if sign >= 0 then "+" else "-")
            match tops.TryGetValue k with
            | true, a -> a
            | _ ->
                let a = Array.zeroCreate<float> (max 1 nCats)
                tops.[k] <- a
                a
        // the total of a stack in a category (what a percent chart divides by)
        let totals = Dictionary<string, float[]>()
        let total (key: string) : float[] =
            match totals.TryGetValue key with
            | true, a -> a
            | _ ->
                let a = Array.zeroCreate<float> (max 1 nCats)
                for (_, s) in shown do
                    let same = (if isBars s.Kind then "bar|" + s.Group + "|" + string s.OnSecondary else "area|" + s.Group + "|" + string s.OnSecondary) = key
                    if same then
                        for c in 0 .. min nCats s.Ys.Length - 1 do
                            if finite s.Ys.[c] then a.[c] <- a.[c] + abs s.Ys.[c]
                totals.[key] <- a
                a
        [| for (i, s) in shown do
            let axis = if s.OnSecondary then 2 else 1
            let color = match s.Color with Some c -> c | None -> Page.colour th i
            let n = s.Ys.Length
            let xAt (c: int) = if s.Xs.Length > c then s.Xs.[c] else float c + 0.5
            // each point: x, base, end, original value
            let pts = ResizeArray<struct (float * float * float * float * Color)>()
            match s.Kind with
            | BarChart | AreaChart when spec.Stacking <> Grouped ->
                let key = (if isBars s.Kind then "bar|" else "area|") + s.Group + "|" + string s.OnSecondary
                let sums = total key
                for c in 0 .. n - 1 do
                    let v = s.Ys.[c]
                    if finite v then
                        let v' = if spec.Stacking = Percent then (if sums.[c] = 0.0 then 0.0 else v / sums.[c] * 100.0) else v
                        let t = stack key (if v' >= 0.0 then 1 else -1)
                        let lo = t.[c]
                        t.[c] <- lo + v'
                        pts.Add(struct (xAt c, lo, lo + v', v, color))
            | BarChart | AreaChart | LineChart | ScatterChart | BubbleChart ->
                for c in 0 .. n - 1 do
                    let v = s.Ys.[c]
                    if finite v then pts.Add(struct (xAt c, 0.0, v, v, color))
            | WaterfallChart ->
                let mutable run = 0.0
                for c in 0 .. n - 1 do
                    let v = s.Ys.[c]
                    if finite v then
                        if c < s.Totals.Length && s.Totals.[c] then pts.Add(struct (xAt c, 0.0, run, run, Page.colour th 0))
                        else
                            pts.Add(struct (xAt c, run, run + v, v, (if v >= 0.0 then th.Up else th.Down)))
                            run <- run + v
            | _ -> ()
            if pts.Count > 0 then
                yield { Ser = s; Index = i; Axis = axis; Color = color
                        X = [| for struct (x, _, _, _, _) in pts -> x |]
                        Lo = [| for struct (_, l, _, _, _) in pts -> l |]
                        Hi = [| for struct (_, _, h, _, _) in pts -> h |]
                        Raw = [| for struct (_, _, _, r, _) in pts -> r |]
                        Colors = [| for struct (_, _, _, _, c) in pts -> c |]
                        Slot = (if isBars s.Kind then slotOf s else 0)
                        Slots = max 1 groups.Count } |]

    // ---- domains --------------------------------------------------------------------------------------------------------------------------

    let private extent (ls: Layer[]) (log: bool) (zero: bool) : float * float =
        let mutable lo = Double.PositiveInfinity
        let mutable hi = Double.NegativeInfinity
        for l in ls do
            let reachesZero = zero || l.Ser.Kind = BarChart || l.Ser.Kind = AreaChart || l.Ser.Kind = WaterfallChart
            for i in 0 .. l.Hi.Length - 1 do
                for v in [ l.Lo.[i]; l.Hi.[i] ] do
                    if not log || v > 0.0 then
                        lo <- min lo v
                        hi <- max hi v
            if reachesZero && not log then
                lo <- min lo 0.0
                hi <- max hi 0.0
        if lo > hi then (0.0, 1.0) else (lo, hi)

    let private withLimits (mn: float option) (mx: float option) (lo: float, hi: float) : float * float =
        ((match mn with Some v -> v | None -> lo), (match mx with Some v -> v | None -> hi))

    // ---- curves ---------------------------------------------------------------------------------------------------------------------------

    /// The points of a curve through (xs, ys): a monotone cubic is sampled eight times per interval, a step is two points per sample.
    let curve (c: Curve) (xs: float32[]) (ys: float32[]) : float32[] * float32[] =
        let n = xs.Length
        if n < 2 then (xs, ys)
        else
            match c with
            | Straight -> (xs, ys)
            | Stepped ->
                let ox = Array.zeroCreate<float32> (2 * n - 1)
                let oy = Array.zeroCreate<float32> (2 * n - 1)
                ox.[0] <- xs.[0]
                oy.[0] <- ys.[0]
                for i in 1 .. n - 1 do
                    ox.[2 * i - 1] <- xs.[i]
                    oy.[2 * i - 1] <- ys.[i - 1]
                    ox.[2 * i] <- xs.[i]
                    oy.[2 * i] <- ys.[i]
                (ox, oy)
            | Smooth ->
                let d = Array.init (n - 1) (fun k -> let dx = xs.[k + 1] - xs.[k] in if dx = 0.0f then 0.0f else (ys.[k + 1] - ys.[k]) / dx)
                let m = Array.zeroCreate<float32> n
                m.[0] <- d.[0]
                m.[n - 1] <- d.[n - 2]
                for k in 1 .. n - 2 do
                    m.[k] <- if d.[k - 1] * d.[k] > 0.0f then (d.[k - 1] + d.[k]) * 0.5f else 0.0f
                for k in 0 .. n - 2 do
                    if d.[k] = 0.0f then
                        m.[k] <- 0.0f
                        m.[k + 1] <- 0.0f
                    else
                        let a = m.[k] / d.[k]
                        let b = m.[k + 1] / d.[k]
                        let s = a * a + b * b
                        if s > 9.0f then
                            let t = 3.0f / MathF.Sqrt s
                            m.[k] <- t * a * d.[k]
                            m.[k + 1] <- t * b * d.[k]
                let steps = 8
                let ox = ResizeArray<float32>()
                let oy = ResizeArray<float32>()
                for k in 0 .. n - 2 do
                    let h = xs.[k + 1] - xs.[k]
                    for j in 0 .. steps - 1 do
                        let u = float32 j / float32 steps
                        let u2 = u * u
                        let u3 = u2 * u
                        ox.Add(xs.[k] + u * h)
                        oy.Add((2.0f * u3 - 3.0f * u2 + 1.0f) * ys.[k] + (u3 - 2.0f * u2 + u) * h * m.[k] + (-2.0f * u3 + 3.0f * u2) * ys.[k + 1] + (u3 - u2) * h * m.[k + 1])
                ox.Add xs.[n - 1]
                oy.Add ys.[n - 1]
                (ox.ToArray(), oy.ToArray())

    // ---- marks ----------------------------------------------------------------------------------------------------------------------------

    let private interleave (xs: float32[]) (ys: float32[]) : float32[] =
        let g = Array.zeroCreate<float32> (xs.Length * 2)
        for i in 0 .. xs.Length - 1 do
            g.[2 * i] <- xs.[i]
            g.[2 * i + 1] <- ys.[i]
        g

    /// The baseline of an axis: zero when the domain holds it, else the near end.
    let private baseline (sp: Space) (a: int) : float =
        let lo = sp.Domains.[2 * a]
        let hi = sp.Domains.[2 * a + 1]
        if sp.Scales.[a] = LogScale then lo else max (min lo hi) (min (max lo hi) 0.0)

    let private marks (th: Theme) (spec: Spec) (sp: Space) (ls: Layer[]) (nCats: int) (numericX: bool) : Mark[] =
        let out = ResizeArray<Mark>()
        let maxSize = ls |> Array.fold (fun m l -> if l.Ser.Kind = BubbleChart then Array.fold max m l.Ser.Sizes else m) 0.0
        let rMax = (min sp.Plot.W sp.Plot.H) / 11.0f
        let title (l: Layer) (c: int) (x: float) = if numericX then Fmt.value x else catName spec c
        for l in ls do
            let s = l.Ser
            let a = l.Axis
            let name = s.Name
            let n = l.X.Length
            let b = baseline sp a
            let at (c: int) = Math.Min(c, max 0 (nCats - 1))
            match s.Kind with
            | BarChart | WaterfallChart ->
                let gap = float spec.Style.Gap
                let slotW = (1.0 - gap) / float l.Slots
                for k in 0 .. n - 1 do
                    let c = int (Math.Floor l.X.[k])
                    let c0 = float c + gap * 0.5 + float l.Slot * slotW + slotW * 0.06
                    let c1 = float c + gap * 0.5 + float (l.Slot + 1) * slotW - slotW * 0.06
                    let geo = Space.box sp a c0 c1 l.Lo.[k] l.Hi.[k]
                    let origin = Space.box sp a c0 c1 b b
                    let value = if spec.Stacking = Percent && s.Kind = BarChart then Fmt.percent (l.Hi.[k] - l.Lo.[k]) else Fmt.value l.Raw.[k]
                    let key = "bar/" + name + "/" + catName spec c
                    out.Add { Mark.make key RectMark geo l.Colors.[k] with Origin = origin; Order = c; Cluster = c; Tip = { Title = catName spec c; Name = name; Value = value } }
                    if s.Labels then
                        let top = if sp.Horizontal then Vec2.create (geo.[0] + geo.[2] + 6.0f + Axes.textWidth th value * 0.5f) (geo.[1] + geo.[3] * 0.5f) else Vec2.create (geo.[0] + geo.[2] * 0.5f) (geo.[1] - 9.0f)
                        let from = if sp.Horizontal then Vec2.create (origin.[0] + 6.0f) (origin.[1] + origin.[3] * 0.5f) else Vec2.create (origin.[0] + origin.[2] * 0.5f) (origin.[1] - 9.0f)
                        out.Add { Mark.make (key + "/label") LabelMark [| top.X; top.Y |] th.Text with Origin = [| from.X; from.Y |]; Size = th.TextPx; Text = value; Order = c; Cluster = -1 }
                if s.Kind = WaterfallChart then
                    for k in 0 .. n - 2 do
                        let c = int (Math.Floor l.X.[k])
                        let run = l.Hi.[k]
                        let c1 = float c + gap * 0.5 + slotW * 0.94
                        let c2 = float (c + 1) + gap * 0.5 + slotW * 0.06
                        let p = Space.point sp a c1 run
                        let q = Space.point sp a c2 run
                        out.Add { Mark.make ("bar/" + name + "/link/" + catName spec c) LineMark [| p.X; p.Y; q.X; q.Y |] th.Muted with Size = 1.0f; Order = c + 1; Alpha = 0.7f }
            | LineChart | AreaChart ->
                let pts = [| for k in 0 .. n - 1 -> Space.point sp a l.X.[k] l.Hi.[k] |]
                let ordered = if numericX then Array.sortBy (fun (p: Vec2) -> p.X) pts else pts
                let xs = ordered |> Array.map (fun p -> p.X)
                let ys = ordered |> Array.map (fun p -> p.Y)
                let (cx, cy) = curve s.Curve xs ys
                let floor = Space.along sp a b
                let key = "line/" + name
                if s.Kind = AreaChart then
                    let bases = [| for k in 0 .. n - 1 -> Space.point sp a l.X.[k] l.Lo.[k] |]
                    let (_, by) = curve s.Curve xs (if numericX then (bases |> Array.sortBy (fun p -> p.X) |> Array.map (fun p -> p.Y)) else (bases |> Array.map (fun p -> p.Y)))
                    let geo = Array.zeroCreate<float32> (cx.Length * 3)
                    let origin = Array.zeroCreate<float32> (cx.Length * 3)
                    for i in 0 .. cx.Length - 1 do
                        geo.[3 * i] <- cx.[i]
                        geo.[3 * i + 1] <- cy.[i]
                        geo.[3 * i + 2] <- by.[i]
                        origin.[3 * i] <- cx.[i]
                        origin.[3 * i + 1] <- by.[i]
                        origin.[3 * i + 2] <- by.[i]
                    out.Add { Mark.make (key + "/area") BandMark geo l.Color with Origin = origin }
                let geo = interleave cx cy
                let origin = interleave cx (Array.create cx.Length floor)
                out.Add { Mark.make key LineMark geo l.Color with Origin = origin; Size = s.Width }
                let dotted = n <= 120
                for k in 0 .. n - 1 do
                    let p = pts.[k]
                    let c = if numericX then k else int (Math.Floor l.X.[k])
                    let dotKey = "pt/" + name + "/" + (if numericX then string k else catName spec c)
                    let value = Fmt.value l.Raw.[k]
                    let dot = { Mark.make dotKey DotMark [| p.X; p.Y; 3.6f |] l.Color with Origin = [| p.X; floor; 0.0f |]; Order = k; Cluster = k; Alpha = (if dotted then 1.0f else 0.0f) }
                    out.Add { dot with Tip = { Title = title l c l.X.[k]; Name = name; Value = value } }
                    if s.Labels then
                        out.Add { Mark.make (dotKey + "/label") LabelMark [| p.X; p.Y - 11.0f |] th.Text with Origin = [| p.X; floor |]; Size = th.TextPx; Text = value; Order = k }
            | ScatterChart | BubbleChart ->
                for k in 0 .. n - 1 do
                    let p = Space.point sp a l.X.[k] l.Hi.[k]
                    let size = if s.Kind = BubbleChart && k < s.Sizes.Length && maxSize > 0.0 then 4.0f + (rMax - 4.0f) * float32 (Math.Sqrt(max 0.0 s.Sizes.[k] / maxSize)) else s.Width * 1.8f
                    let key = "pt/" + name + "/" + string k
                    let value = Fmt.value l.Hi.[k] + (if s.Kind = BubbleChart && k < s.Sizes.Length then " · " + Fmt.value s.Sizes.[k] else "")
                    let dot = { Mark.make key DotMark [| p.X; p.Y; size |] l.Color with Origin = [| p.X; p.Y; 0.0f |]; Alpha = 0.78f; Order = k }
                    out.Add { dot with Tip = { Title = Fmt.value l.X.[k]; Name = name; Value = value } }
            | _ -> ()
        out.ToArray()

    // ---- the plan -------------------------------------------------------------------------------------------------------------------------

    let plan (spec: Spec) (view: View) : Plan =
        let th = view.Theme
        let shown = spec.Series |> Array.indexed |> Array.filter (fun (_, s) -> isBars s.Kind || isLines s.Kind || s.Kind = WaterfallChart) |> Array.filter (fun (_, s) -> not (View.isHidden view s.Name))
        let all = spec.Series |> Array.indexed |> Array.filter (fun (_, s) -> isBars s.Kind || isLines s.Kind || s.Kind = WaterfallChart)
        let numericX = shown |> Array.exists (fun (_, s) -> isLines s.Kind && s.Xs.Length > 0) || spec.X.Scale <> LinearScale
        let nCats = max spec.Categories.Length (shown |> Array.fold (fun m (_, s) -> max m s.Ys.Length) 0)
        let ls = layers th spec shown nCats numericX
        let hasY2 = all |> Array.exists (fun (_, s) -> s.OnSecondary)
        let on (a: int) = ls |> Array.filter (fun l -> l.Axis = a)
        let yDomain (a: int) (ax: AxisSpec) =
            let (lo, hi) = extent (on a) (ax.Scale = LogScale) ax.IncludeZero
            let (lo, hi) = Axes.nice ax.Scale lo hi 5
            withLimits ax.Min ax.Max (lo, hi)
        let (y0, y1) = yDomain 1 spec.Y
        let (z0, z1) = if hasY2 then yDomain 2 spec.Y2 else (0.0, 1.0)
        let (x0, x1) =
            if numericX then
                let xs = ls |> Array.collect (fun l -> if isLines l.Ser.Kind then l.X else [||])
                let lo = if xs.Length = 0 then 0.0 else Array.min xs
                let hi = if xs.Length = 0 then 1.0 else Array.max xs
                let pad = if ls |> Array.exists (fun l -> l.Ser.Kind = ScatterChart || l.Ser.Kind = BubbleChart) then (if hi = lo then 1.0 else (hi - lo) * 0.06) else 0.0
                withLimits spec.X.Min spec.X.Max (lo - pad, hi + pad)
            else (0.0, float (max 1 nCats))
        let domains = [| x0; x1; y0; y1; z0; z1 |]
        let scales = [| (if numericX then spec.X.Scale else LinearScale); spec.Y.Scale; spec.Y2.Scale |]
        let items = all |> Array.map (fun (i, s) -> (s.Name, (match s.Color with Some c -> c | None -> Page.colour th i), not (View.isHidden view s.Name)))
        let (inner, legend) = Page.layout th spec view.Size items
        let m = Axes.margins view.Text th spec spec.Categories numericX hasY2 domains scales inner.W
        let plot =
            Rect.create (MathF.Round(inner.X + m.[0])) (MathF.Round(inner.Y + m.[3])) (MathF.Round(max 40.0f (inner.W - m.[0] - m.[1]))) (MathF.Round(max 40.0f (inner.H - m.[2] - m.[3])))
        let horizontal = spec.Horizontal && not numericX
        let sp = { Plot = plot; Horizontal = horizontal; Scales = scales; Domains = domains }
        { Head = Describe.head spec
          View = view
          Plot = plot
          Legend = legend
          Target = { Marks = marks th spec sp ls nCats numericX; Domains = domains }
          Chrome = (fun d -> Axes.chrome view.Text th spec spec.Categories numericX hasY2 { sp with Domains = d })
          Front = (fun d -> Axes.front th spec numericX { sp with Domains = d })
          Pick = (if numericX then Nearest elif horizontal then Down else Across) }
