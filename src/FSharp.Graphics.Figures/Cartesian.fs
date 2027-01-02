namespace FSharp.Graphics.Figures

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Charts
open FSharp.Graphics.Plot

/// What a layer draws with: the space of the chart, its colour, the theme and its name (which its keys, ties and legend entry carry).
type Ink =
    { Space: Space
      Colour: Color
      Theme: Theme
      Name: string }

/// One layer of a cartesian chart: what it spans (so that the axes hold it) and what it draws.  Layers are independent of each other and of the chart they end up in: a histogram
/// and its density, candles and their moving average, points and the line fitted through them are each two layers in one frame.  Category `i` covers [i, i + 1], its middle at i + 0.5.
type Layer =
    { Name: string
      Color: Color option
      /// What it covers along x; None: the categories.
      X: (float * float) option
      Y: float * float
      Draw: Ink -> Mark[] }

/// The layers there are.  A layer of your own is one more record.
module Layer =

    let private extent (values: float seq) : float * float =
        let mutable lo = Double.PositiveInfinity
        let mutable hi = Double.NegativeInfinity
        for v in values do
            if Kit.finite v then
                lo <- min lo v
                hi <- max hi v
        if lo > hi then (0.0, 1.0) else (lo, hi)

    let private withZero (lo: float, hi: float) = (min lo 0.0, max hi 0.0)

    let private make (name: string) (x: (float * float) option) (y: float * float) (draw: Ink -> Mark[]) : Layer =
        { Name = name; Color = None; X = x; Y = y; Draw = draw }

    let color (c: Color) (layer: Layer) : Layer = { layer with Color = Some c }

    let private point (ink: Ink) (x: float) (y: float) = Space.point ink.Space 1 x y
    let private base' (ink: Ink) = Space.along ink.Space 1 (max ink.Space.Domains.[2] (min ink.Space.Domains.[3] 0.0))
    let private key (ink: Ink) (kind: string) (i: int) = kind + "/" + ink.Name + "/" + string i
    let private named (ink: Ink) (title: string) (value: string) (m: Mark) = { m with Ties = [| ink.Name |]; Tip = Kit.tip title ink.Name value }

    let private pointsOf (ink: Ink) (xs: float[]) (ys: float[]) : Vec2[] =
        [| for i in 0 .. min xs.Length ys.Length - 1 do
             if Kit.finite xs.[i] && Kit.finite ys.[i] then yield point ink xs.[i] ys.[i] |]

    /// The x of the middle of category i.
    let private middles (n: int) : float[] = Array.init n (fun i -> float i + 0.5)

    let private lineMarks (ink: Ink) (kind: string) (points: Vec2[]) (width: float32) (colour: Color) : Mark[] =
        if points.Length < 2 then [||]
        else [| { Kit.line (kind + "/" + ink.Name) points width colour with Ties = [| ink.Name |] } |]

    /// A line through the points (x, y), in the order given.
    let line (name: string) (xs: float[]) (ys: float[]) : Layer =
        make name (Some(extent xs)) (extent ys) (fun ink -> lineMarks ink "line" (pointsOf ink xs ys) 2.0f ink.Colour)

    /// A line over the categories.
    let trend (name: string) (ys: float[]) : Layer =
        make name None (extent ys) (fun ink -> lineMarks ink "line" (pointsOf ink (middles ys.Length) ys) 2.0f ink.Colour)

    /// The mean of the last `window` values at each category (fewer at the start).
    let movingAverage (name: string) (window: int) (ys: float[]) : Layer =
        let w = max 1 window
        let means =
            Array.init ys.Length (fun i ->
                let from = max 0 (i - w + 1)
                let mutable sum = 0.0
                let mutable k = 0
                for j in from .. i do
                    if Kit.finite ys.[j] then
                        sum <- sum + ys.[j]
                        k <- k + 1
                if k = 0 then nan else sum / float k)
        trend name means

    let points (name: string) (xs: float[]) (ys: float[]) : Layer =
        make name (Some(extent xs)) (extent ys) (fun ink ->
            [| for i in 0 .. min xs.Length ys.Length - 1 do
                 if Kit.finite xs.[i] && Kit.finite ys.[i] then
                     yield Kit.dot (key ink "pt" i) (point ink xs.[i] ys.[i]) 4.0f (Color.withAlpha 0.8f ink.Colour)
                     |> named ink (Fmt.value xs.[i]) (Fmt.value ys.[i]) |])

    /// The line of least squares through the points, with the share of the variance it explains in its card.
    let regression (name: string) (xs: float[]) (ys: float[]) : Layer =
        let slope, intercept, r2 = Stats.fit xs ys
        let lo, hi = extent xs
        let ends = [| lo; hi |]
        let fitted = ends |> Array.map (fun x -> intercept + slope * x)
        make name (Some(lo, hi)) (extent fitted) (fun ink ->
            lineMarks ink "fit" (pointsOf ink ends fitted) 2.0f ink.Colour
            |> Array.map (named ink ("r² = " + Format.fixedPoint 3 r2) ("y = " + Fmt.value slope + " x + " + Fmt.value intercept)))

    /// The area between two curves: a range, a confidence band.
    let band (name: string) (xs: float[]) (low: float[]) (high: float[]) : Layer =
        make name (Some(extent xs)) (extent (Seq.append low high)) (fun ink ->
            let n = min xs.Length (min low.Length high.Length)
            let geo = Array.zeroCreate<float32> (n * 3)
            for i in 0 .. n - 1 do
                let top = point ink xs.[i] high.[i]
                geo.[3 * i] <- top.X
                geo.[3 * i + 1] <- top.Y
                geo.[3 * i + 2] <- (point ink xs.[i] low.[i]).Y
            if n < 2 then [||]
            else
                let flatten = Array.mapi (fun j v -> if j % 3 = 1 then geo.[j + 1] else v) geo
                [| { Mark.make ("band/" + ink.Name) BandMark geo ink.Colour with Origin = flatten; Ties = [| ink.Name |] } |])

    /// A level across the whole chart (a target, a limit).
    let rule (name: string) (value: float) : Layer =
        make name None (value, value) (fun ink ->
            let p = ink.Space.Plot
            let y = (point ink 0.0 value).Y
            [| Kit.line ("rule/" + ink.Name) [| Vec2.create p.X y; Vec2.create (p.X + p.W) y |] 1.5f ink.Colour |> named ink name (Fmt.value value) |])

    /// The counts of the finite values in `bins` equal bins (0: by Sturges' rule).
    let histogram (name: string) (bins: int) (values: float[]) : Layer =
        let samples = values |> Array.map float32
        let h = Histogram.OfArray(samples, samples.Length, bins)
        make name (Some(h.Lo, h.Hi)) (0.0, float h.Max) (fun ink ->
            [| for i in 0 .. h.Bins - 1 do
                 let box = Space.box ink.Space 1 (h.Edge i) (h.Edge(i + 1)) 0.0 (float h.Counts.[i])
                 let r = Rect.create (box.[0] + 1.0f) box.[1] (max 0.5f (box.[2] - 2.0f)) box.[3]
                 yield { Kit.rect (key ink "bin" i) r ink.Colour with Origin = [| r.X; base' ink; r.W; 0.0f |]; Order = i }
                       |> named ink (Fmt.value (h.Edge i) + " – " + Fmt.value (h.Edge(i + 1))) (string h.Counts.[i]) |])

    /// The kernel density of the values (Silverman's width), times `scale`: the count of the values times the width of a bin lays it over their histogram.
    let density (name: string) (scale: float) (values: float[]) : Layer =
        let samples = values |> Array.map float32
        let sorted = Stats.sorted samples samples.Length
        let h = Stats.bandwidth sorted
        let lo, hi = if sorted.Length = 0 then (0.0, 1.0) else (float sorted.[0] - 2.0 * h, float sorted.[sorted.Length - 1] + 2.0 * h)
        let at = Array.init 121 (fun i -> lo + (hi - lo) * float i / 120.0)
        let ys = Stats.density sorted h at |> Array.map (fun v -> v * scale)
        make name (Some(lo, hi)) (withZero (extent ys)) (fun ink -> lineMarks ink "density" (pointsOf ink at ys) 2.0f ink.Colour)

    let private numbers (v: float[]) : float32[] = v |> Array.map float32

    /// A box for the samples of every category: median, quartiles, whiskers to the last value within 1.5 times the box, and what lies beyond them.
    let boxes (name: string) (samples: float[][]) : Layer =
        let stats = samples |> Array.map (fun s -> Stats.box (numbers s) s.Length)
        make name None (extent (samples |> Seq.concat)) (fun ink ->
            [| for i in 0 .. stats.Length - 1 do
                 let b = stats.[i]
                 if b.Count > 0 then
                     let c = float i + 0.5
                     let y v = (point ink c v).Y
                     let x v = (point ink v 0.0).X
                     let body = Space.box ink.Space 1 (float i + 0.25) (float i + 0.75) b.Q1 b.Q3
                     let r = Rect.create body.[0] body.[1] body.[2] (max 1.0f body.[3])
                     let middle = y b.Median
                     let value = "median " + Fmt.value b.Median + " · " + Fmt.value b.Q1 + " – " + Fmt.value b.Q3 + " · n " + string b.Count
                     let stroke (tag: string) (from: Vec2) (towards: Vec2) (width: float32) (colour: Color) =
                         { Kit.line (key ink tag i) [| from; towards |] width colour with Order = i; Ties = [| ink.Name |] }
                     let mid = x c
                     let cap = (x (float i + 0.62) - x (float i + 0.38)) * 0.5f
                     yield stroke "low" (Vec2.create mid (y b.LowWhisker)) (Vec2.create mid (y b.Q1)) 1.5f ink.Colour
                     yield stroke "high" (Vec2.create mid (y b.Q3)) (Vec2.create mid (y b.HighWhisker)) 1.5f ink.Colour
                     yield stroke "cap0" (Vec2.create (mid - cap) (y b.LowWhisker)) (Vec2.create (mid + cap) (y b.LowWhisker)) 1.5f ink.Colour
                     yield stroke "cap1" (Vec2.create (mid - cap) (y b.HighWhisker)) (Vec2.create (mid + cap) (y b.HighWhisker)) 1.5f ink.Colour
                     yield { Kit.rect (key ink "box" i) r (Color.withAlpha 0.55f ink.Colour) with Origin = [| r.X; middle; r.W; 0.0f |]; Order = i; Cluster = i }
                           |> named ink (string (i + 1)) value
                     yield stroke "median" (Vec2.create r.X middle) (Vec2.create (r.X + r.W) middle) 2.5f ink.Theme.Text
                     for k in 0 .. b.Outliers.Length - 1 do
                         yield { Kit.dot (key ink ("out" + string i) k) (point ink c b.Outliers.[k]) 2.5f ink.Colour with Order = i; Ties = [| ink.Name |] } |])

    /// The outline of the density of every category's samples, mirrored: where the values are dense, the shape is wide.
    let violins (name: string) (samples: float[][]) : Layer =
        let shapes =
            samples |> Array.map (fun s ->
                let sorted = Stats.sorted (numbers s) s.Length
                if sorted.Length = 0 then ([||], [||], 0.0)
                else
                    let h = Stats.bandwidth sorted
                    let lo = float sorted.[0] - h
                    let hi = float sorted.[sorted.Length - 1] + h
                    let at = Array.init 41 (fun i -> lo + (hi - lo) * float i / 40.0)
                    (at, Stats.density sorted h at, Stats.quantile sorted 0.5))
        let widest = shapes |> Array.fold (fun m (_, d, _) -> Array.fold max m d) 0.0
        make name None (extent (shapes |> Seq.collect (fun (at, _, _) -> at))) (fun ink ->
            [| for i in 0 .. shapes.Length - 1 do
                 let at, d, median = shapes.[i]
                 if at.Length > 0 && widest > 0.0 then
                     let c = float i + 0.5
                     let side (sign: float) = Array.init at.Length (fun k -> point ink (c + sign * 0.45 * d.[k] / widest) at.[k])
                     let outline = Array.append (side 1.0) (Array.rev (side -1.0))
                     let spine = Array.append (Array.init at.Length (fun k -> point ink c at.[k])) (Array.init at.Length (fun k -> point ink c at.[at.Length - 1 - k]))
                     yield { Mark.make (key ink "violin" i) PolyMark (Kit.flat outline) (Color.withAlpha 0.65f ink.Colour) with Origin = Kit.flat spine; Order = i; Cluster = i }
                           |> named ink (string (i + 1)) ("median " + Fmt.value median + " · n " + string samples.[i].Length)
                     yield { Kit.dot (key ink "median" i) (point ink c median) 3.0f ink.Theme.Text with Order = i; Ties = [| ink.Name |] } |])

    /// Every sample of every category as a point, set side by side where they would cover each other (a swarm).  Deterministic.
    let swarm (name: string) (samples: float[][]) : Layer =
        make name None (extent (samples |> Seq.concat)) (fun ink ->
            let radius = 2.8f
            [| for i in 0 .. samples.Length - 1 do
                 let middle = (point ink (float i + 0.5) 0.0).X
                 let room = Space.band ink.Space * 0.45f
                 let placed = ResizeArray<Vec2>()
                 let ordered = samples.[i] |> Array.filter Kit.finite |> Array.sort
                 for k in 0 .. ordered.Length - 1 do
                     let y = (point ink 0.0 ordered.[k]).Y
                     let near = placed |> Seq.filter (fun p -> abs (p.Y - y) < 2.0f * radius) |> Array.ofSeq
                     let fits (x: float32) = near |> Array.forall (fun p -> Vec2.distance p (Vec2.create x y) >= 2.0f * radius - 0.01f)
                     // the nearest free place to the middle, right and left in turn
                     let mutable x = middle
                     let mutable step = 1
                     while not (fits x) && float32 step * radius * 0.5f < room do
                         let off = float32 ((step + 1) / 2) * radius
                         x <- if step % 2 = 1 then middle + off else middle - off
                         step <- step + 1
                     placed.Add(Vec2.create x y)
                     yield { Kit.dot (key ink ("sw" + string i) k) (Vec2.create x y) radius (Color.withAlpha 0.85f ink.Colour) with Order = i }
                           |> named ink (string (i + 1)) (Fmt.value ordered.[k]) |])

    /// Candles: open, high, low and close of every category; up in the theme's up colour, down in its down colour.
    let candles (name: string) (opens: float[]) (highs: float[]) (lows: float[]) (closes: float[]) : Layer =
        let n = min opens.Length (min highs.Length (min lows.Length closes.Length))
        make name None (extent (Seq.append lows highs)) (fun ink ->
            [| for i in 0 .. n - 1 do
                 let o, h, l, c = opens.[i], highs.[i], lows.[i], closes.[i]
                 if Kit.finite o && Kit.finite h && Kit.finite l && Kit.finite c then
                     let colour = if c >= o then ink.Theme.Up else ink.Theme.Down
                     let body = Space.box ink.Space 1 (float i + 0.18) (float i + 0.82) (min o c) (max o c)
                     let r = Rect.create body.[0] body.[1] body.[2] (max 1.0f body.[3])
                     let mid = float i + 0.5
                     yield { Kit.line (key ink "wick" i) [| point ink mid l; point ink mid h |] 1.0f colour with Order = i; Ties = [| ink.Name |] }
                     yield { Kit.rect (key ink "candle" i) r colour with Origin = [| r.X; r.Y + r.H * 0.5f; r.W; 0.0f |]; Order = i; Cluster = i }
                           |> named ink (string (i + 1)) ("O " + Fmt.value o + "  H " + Fmt.value h + "  L " + Fmt.value l + "  C " + Fmt.value c) |])

    /// A low and a high value per category as two dots joined (a dumbbell: before and after, minimum and maximum).
    let dumbbells (name: string) (from: float[]) (towards: float[]) : Layer =
        let n = min from.Length towards.Length
        make name None (extent (Seq.append from towards)) (fun ink ->
            [| for i in 0 .. n - 1 do
                 if Kit.finite from.[i] && Kit.finite towards.[i] then
                     let a = point ink (float i + 0.5) from.[i]
                     let b = point ink (float i + 0.5) towards.[i]
                     let value = Fmt.value from.[i] + " → " + Fmt.value towards.[i]
                     yield { Kit.line (key ink "bar" i) [| a; b |] 2.0f (Color.withAlpha 0.6f ink.Theme.Muted) with Order = i; Ties = [| ink.Name |] }
                     yield { Kit.dot (key ink "from" i) a 4.5f ink.Theme.Muted with Order = i; Cluster = i } |> named ink (string (i + 1)) value
                     yield { Kit.dot (key ink "to" i) b 5.5f ink.Colour with Order = i; Cluster = i } |> named ink (string (i + 1)) value |])

    /// Series stacked around a middle line, so that the whole reads as one stream (a stream graph).  One layer a series, to be given to the chart together.
    let stream (names: string[]) (series: float[][]) : Layer list =
        let n = series |> Array.fold (fun m s -> max m s.Length) 0
        let value (s: int) (i: int) = if i < series.[s].Length then Kit.positive series.[s].[i] else 0.0
        let total i = Seq.sum (Seq.init series.Length (fun s -> value s i))
        let top = if n = 0 then 1.0 else Seq.max (Seq.init n total)
        [ for s in 0 .. series.Length - 1 ->
            let name = if s < names.Length then names.[s] else "series " + string (s + 1)
            make name None (-top * 0.5, top * 0.5) (fun ink ->
                let geo = Array.zeroCreate<float32> (n * 3)
                for i in 0 .. n - 1 do
                    let under = (Seq.sum (Seq.init s (fun k -> value k i))) - total i * 0.5
                    let upper = point ink (float i + 0.5) (under + value s i)
                    geo.[3 * i] <- upper.X
                    geo.[3 * i + 1] <- upper.Y
                    geo.[3 * i + 2] <- (point ink (float i + 0.5) under).Y
                if n < 2 then [||]
                else
                    let middle = (point ink 0.0 0.0).Y
                    let origin = Array.mapi (fun j v -> if j % 3 = 0 then v else middle) geo
                    let points = Array.init (n * 2) (fun j ->
                        if j < n then Vec2.create geo.[3 * j] geo.[3 * j + 1] else Vec2.create geo.[3 * (2 * n - 1 - j)] geo.[3 * (2 * n - 1 - j) + 2])
                    [| { Mark.make ("stream/" + ink.Name) PolyMark (Kit.flat points) ink.Colour with Origin = Kit.flat (points |> Array.map (fun p -> Vec2.create p.X middle)) }
                       |> named ink name (Fmt.value (Array.sum (Array.filter Kit.finite series.[s]))) |]) ]

/// A cartesian chart of layers.
module Chart =

    type T =
        { Title: string
          XTitle: string
          YTitle: string
          /// The names along x; [||]: x is a number.
          Categories: string[]
          Layers: Layer list }

    let create (title: string) : T = { Title = title; XTitle = ""; YTitle = ""; Categories = [||]; Layers = [] }
    let categories (names: seq<string>) (c: T) : T = { c with Categories = Array.ofSeq names }
    let axes (x: string) (y: string) (c: T) : T = { c with XTitle = x; YTitle = y }
    let add (layer: Layer) (c: T) : T = { c with Layers = c.Layers @ [ layer ] }
    let addAll (layers: Layer list) (c: T) : T = { c with Layers = c.Layers @ layers }

    let figure (c: T) : Figure =
        let layers = Array.ofList c.Layers
        let names = layers |> Array.map (fun l -> l.Name)
        let says =
            "Chart of " + String.Join(", ", names)
            + (if c.Categories.Length > 0 then " over " + string c.Categories.Length + " categories" else "")
        let spec =
            { Spec.empty with
                Title = c.Title
                X = { AxisSpec.none with Title = c.XTitle }
                Y = { AxisSpec.none with Title = c.YTitle }
                Categories = c.Categories }
        Figure.make (fun view ->
            let th = view.Theme
            let entries =
                if layers.Length < 2 then [||]
                else
                    layers |> Array.mapi (fun i l ->
                        (l.Name, (match l.Color with Some v -> v | None -> Kit.colour th i), not (View.isHidden view l.Name)))
            Kit.plan (Kit.head c.Title says) entries view (fun room ->
                    let shown = layers |> Array.indexed |> Array.filter (fun (_, l) -> not (View.isHidden view l.Name))
                    let numeric = c.Categories.Length = 0
                    let x0, x1 =
                        if not numeric then (0.0, float c.Categories.Length)
                        else
                            let spans = shown |> Array.choose (fun (_, l) -> l.X)
                            if spans.Length = 0 then (0.0, 1.0)
                            else
                                let lo = spans |> Array.map fst |> Array.min
                                let hi = spans |> Array.map snd |> Array.max
                                let pad = if hi = lo then 1.0 else (hi - lo) * 0.03
                                (lo - pad, hi + pad)
                    let y0, y1 =
                        if shown.Length = 0 then (0.0, 1.0)
                        else
                            Axes.nice LinearScale (shown |> Array.map (fun (_, l) -> fst l.Y) |> Array.min) (shown |> Array.map (fun (_, l) -> snd l.Y) |> Array.max) 5
                    let domains = [| x0; x1; y0; y1; 0.0; 1.0 |]
                    let scales = [| LinearScale; LinearScale; LinearScale |]
                    let m = Axes.margins view.Text th spec c.Categories numeric false domains scales room.W
                    let plot =
                        Rect.create (MathF.Round(room.X + m.[0])) (MathF.Round(room.Y + m.[3]))
                            (MathF.Round(max 40.0f (room.W - m.[0] - m.[1]))) (MathF.Round(max 40.0f (room.H - m.[2] - m.[3])))
                    let space = { Plot = plot; Horizontal = false; Scales = scales; Domains = domains }
                    let marks =
                        shown |> Array.collect (fun (i, l) ->
                            let colour = match l.Color with Some v -> v | None -> Kit.colour th i
                            l.Draw { Space = space; Colour = colour; Theme = th; Name = l.Name })
                    // a tip that only numbers its category says its name instead
                    let marks =
                        if numeric then marks
                        else
                            marks |> Array.map (fun m ->
                                if m.Cluster >= 0 && m.Cluster < c.Categories.Length then { m with Tip = { m.Tip with Title = c.Categories.[m.Cluster] } } else m)
                    { Marks = marks
                      Domains = domains
                      Chrome = fun d -> Axes.chrome view.Text th spec c.Categories numeric false { space with Domains = d }
                      Front = fun _ -> FSharp.Graphics.Scene.Empty
                      Pick = if numeric then Nearest else Across }))
