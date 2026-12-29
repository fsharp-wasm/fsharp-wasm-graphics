namespace FSharp.Graphics.Figures

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.Plot
open FSharp.Graphics.Diagrams
open FSharp.Wasm.Frame

/// Where the nodes of a graph go (in any units: the figure fits them into its room) and how a link runs between two places.  A layout of your own is one more of these records.
type GraphLayout =
    { Place: Network -> Vec2[]
      Route: Vec2 -> Vec2 -> Vec2[]
      /// The two axes are scaled alike (a circle stays one).
      Uniform: bool
      /// How far the routes rise above the places, as a share of their width: that much room is kept free for them.
      Above: float32
      /// A place may be nudged when two nodes would cover each other (its exact position says nothing).
      Loose: bool }

/// The layouts.  Every one is a function of the network alone, so the same graph is laid out the same way every time, and a change of layout moves the same nodes to their new places.
module Layouts =

    let private straight (a: Vec2) (b: Vec2) = [| a; b |]

    let private of' (place: Network -> Vec2[]) : GraphLayout = { Place = place; Route = straight; Uniform = false; Above = 0.0f; Loose = false }

    /// One cell of the quadtree the repulsion is approximated with (Barnes and Hut).
    type private Cell = { X: float32; Y: float32; Count: float32; Side: float32; Parts: Cell[]; Items: int[] }

    let rec private cell (xs: float32[]) (ys: float32[]) (items: int[]) (x0: float32) (y0: float32) (side: float32) (depth: int) : Cell =
        let mutable sx = 0.0f
        let mutable sy = 0.0f
        for i in items do
            sx <- sx + xs.[i]
            sy <- sy + ys.[i]
        let n = float32 items.Length
        let whole = { X = sx / n; Y = sy / n; Count = n; Side = side; Parts = [||]; Items = items }
        if items.Length <= 4 || depth >= 16 then whole
        else
            let half = side * 0.5f
            let parts =
                [| for q in 0 .. 3 do
                     let right = q % 2 = 1
                     let low = q / 2 = 1
                     let inside = items |> Array.filter (fun i -> (xs.[i] >= x0 + half) = right && (ys.[i] >= y0 + half) = low)
                     if inside.Length > 0 then
                         yield cell xs ys inside (if right then x0 + half else x0) (if low then y0 + half else y0) half (depth + 1) |]
            { whole with Parts = parts; Items = [||] }

    /// Force-directed (Fruchterman and Reingold, the repulsion in O(n log n)): links pull, nodes push each other apart, a little gravity keeps the parts together.
    let force : GraphLayout =
        { of' (fun n ->
            let count = Network.nodes n
            // start on the spiral of a sunflower: spread, and no two at one place
            let xs = Array.init count (fun i -> MathF.Sqrt(float32 i + 0.5f) * MathF.Cos(float32 i * 2.3999632f))
            let ys = Array.init count (fun i -> MathF.Sqrt(float32 i + 0.5f) * MathF.Sin(float32 i * 2.3999632f))
            let dx = Array.zeroCreate<float32> count
            let dy = Array.zeroCreate<float32> count
            let rounds = if count > 1500 then 150 else 300
            let start = 0.1f * MathF.Sqrt(float32 (max 1 count)) + 0.5f
            let mutable heat = start
            let rec push (i: int) (c: Cell) =
                let ex = xs.[i] - c.X
                let ey = ys.[i] - c.Y
                let d2 = ex * ex + ey * ey
                if c.Parts.Length > 0 && c.Side * c.Side < 0.81f * d2 then
                    dx.[i] <- dx.[i] + c.Count * ex / d2
                    dy.[i] <- dy.[i] + c.Count * ey / d2
                elif c.Parts.Length > 0 then
                    for p in c.Parts do push i p
                else
                    for j in c.Items do
                        if j <> i then
                            let ex = xs.[i] - xs.[j]
                            let ey = ys.[i] - ys.[j]
                            let d2 = max 0.0001f (ex * ex + ey * ey)
                            dx.[i] <- dx.[i] + ex / d2
                            dy.[i] <- dy.[i] + ey / d2
            for _ in 1 .. (if count < 2 then 0 else rounds) do
                let x0 = Array.min xs
                let y0 = Array.min ys
                let side = max (Array.max xs - x0) (Array.max ys - y0) + 0.001f
                let tree = cell xs ys (Array.init count id) x0 y0 side 0
                for i in 0 .. count - 1 do
                    dx.[i] <- -0.08f * xs.[i]
                    dy.[i] <- -0.08f * ys.[i]
                    push i tree
                for e in 0 .. Network.edges n - 1 do
                    let a = n.From.[e]
                    let b = n.To.[e]
                    let ex = xs.[a] - xs.[b]
                    let ey = ys.[a] - ys.[b]
                    let d = MathF.Sqrt(ex * ex + ey * ey)
                    dx.[a] <- dx.[a] - ex * d
                    dy.[a] <- dy.[a] - ey * d
                    dx.[b] <- dx.[b] + ex * d
                    dy.[b] <- dy.[b] + ey * d
                for i in 0 .. count - 1 do
                    let d = MathF.Sqrt(dx.[i] * dx.[i] + dy.[i] * dy.[i])
                    if d > 0.0f then
                        xs.[i] <- xs.[i] + dx.[i] / d * min d heat
                        ys.[i] <- ys.[i] + dy.[i] / d * min d heat
                heat <- max 0.01f (heat - start / float32 rounds)
            Array.init count (fun i -> Vec2.create xs.[i] ys.[i])) with Uniform = true; Loose = true }

    /// Around a circle, the members of a community next to each other.
    let circular : GraphLayout =
        { of' (fun n ->
            let count = Network.nodes n
            let community = Network.communities n
            let slot = Array.zeroCreate<int> count
            Array.init count id |> Array.sortBy (fun v -> community.[v], v) |> Array.iteri (fun k v -> slot.[v] <- k)
            Array.init count (fun v -> Kit.polar 0.0f 0.0f 1.0f (float32 slot.[v] / float32 count * MathF.PI * 2.0f - MathF.PI * 0.5f))) with Uniform = true }

    let grid : GraphLayout =
        of' (fun n ->
            let across = max 1 (int (MathF.Ceiling(MathF.Sqrt(float32 (Network.nodes n)))))
            Array.init (Network.nodes n) (fun v -> Vec2.create (float32 (v % across)) (float32 (v / across))))

    /// The spanning forest as slots: every leaf takes the next one, a parent stands over the middle of its first and last child.  Answers the slot and the depth of every node, and
    /// how many slots there are.
    let private slots (n: Network) : float32[] * int[] * int =
        let count = Network.nodes n
        let parent = Network.forest n
        let children = Array.init count (fun _ -> ResizeArray<int>())
        for v in 0 .. count - 1 do
            if parent.[v] >= 0 then children.[parent.[v]].Add v
        let slot = Array.zeroCreate<float32> count
        let depth = Array.zeroCreate<int> count
        let mutable next = 0
        let rec walk (v: int) (d: int) =
            depth.[v] <- d
            let c = children.[v]
            if c.Count = 0 then
                slot.[v] <- float32 next
                next <- next + 1
            else
                for u in c do walk u (d + 1)
                slot.[v] <- (slot.[c.[0]] + slot.[c.[c.Count - 1]]) * 0.5f
        for v in 0 .. count - 1 do
            if parent.[v] < 0 then walk v 0
        slot, depth, next

    /// A tree from the top down (of a graph that is not a tree: its spanning forest, the other links drawn across).
    let tree : GraphLayout =
        { of' (fun n ->
            let slot, depth, _ = slots n
            Array.init (Network.nodes n) (fun v -> Vec2.create slot.[v] (float32 depth.[v]))) with
            Route = fun a b ->
                if a.Y = b.Y then [| a; b |]
                else
                    let mid = (a.Y + b.Y) * 0.5f
                    Kit.cubic a (Vec2.create a.X mid) (Vec2.create b.X mid) b 16 }

    /// The same tree around its root: the depth is the radius.
    let radial : GraphLayout =
        { of' (fun n ->
            let slot, depth, leaves = slots n
            let roots = depth |> Array.filter (fun d -> d = 0) |> Array.length
            Array.init (Network.nodes n) (fun v ->
                let r = float32 depth.[v] + (if roots > 1 then 0.6f else 0.0f)
                Kit.polar 0.0f 0.0f r (slot.[v] / float32 (max 1 leaves) * MathF.PI * 2.0f - MathF.PI * 0.5f))) with Uniform = true; Loose = true }

    let private layeredOf (direction: Direction) : GraphLayout =
        of' (fun n ->
            let boxes = Array.init (Network.nodes n) (fun v -> ({ Id = v; W = 40.0f; H = 24.0f } : Box))
            let links = Array.init (Network.edges n) (fun e -> ({ From = n.From.[e]; To = n.To.[e] } : Link))
            let placed = (Layered.layout direction Spacing.standard boxes links).Boxes
            let out = Array.create (Network.nodes n) Vec2.zero
            for b in placed do out.[b.Id] <- Vec2.create (b.Rect.X + b.Rect.W * 0.5f) (b.Rect.Y + b.Rect.H * 0.5f)
            out)

    /// In layers along the links, with few crossings (Sugiyama, `FSharp.Graphics.Diagrams`), from the top down.
    let layered : GraphLayout = layeredOf TopDown
    /// The same from left to right.
    let layeredAcross : GraphLayout = layeredOf LeftRight

    /// On one line, every link an arc over it.
    let arc : GraphLayout =
        { Place = fun n -> Array.init (Network.nodes n) (fun v -> Vec2.create (float32 v) 0.0f)
          Route = fun a b ->
            let cx = (a.X + b.X) * 0.5f
            let r = abs (b.X - a.X) * 0.5f
            let from = if a.X < b.X then MathF.PI else 0.0f
            let turn = if a.X < b.X then 1.0f else -1.0f
            Array.init 25 (fun i ->
                let t = from + turn * MathF.PI * float32 i / 24.0f
                Vec2.create (cx + MathF.Cos t * r) (a.Y + MathF.Sin t * r))
          Uniform = true
          Above = 0.5f
          Loose = false }

/// A node-link diagram as a figure, described by pipes:
///
///     Graph.create net |> Graph.layout Layouts.tree |> Graph.groups Graph.communities |> Graph.sizes Graph.pageRank |> Graph.arrows |> Graph.figure
///
/// Pointing at a node lights it, its links and its neighbours; a legend entry switches a group off; a selection is the same names in every other figure of the same data.
type Graph =
    { Network: Network
      Title: string
      Layout: GraphLayout
      /// The group of every node, by name: its colour and its legend entry.  [||]: one colour, no legend.
      Groups: Network -> string[]
      /// What the area of every node says.  [||]: all the same.
      Sizes: Network -> float[]
      Arrows: bool
      /// Names beside the nodes; None: when there are few enough to read (up to 60).
      Labels: bool option }

module Graph =

    let create (network: Network) : Graph =
        { Network = network; Title = ""; Layout = Layouts.force; Groups = (fun _ -> [||]); Sizes = (fun _ -> [||]); Arrows = false; Labels = None }

    let title (t: string) (g: Graph) : Graph = { g with Title = t }
    let layout (l: GraphLayout) (g: Graph) : Graph = { g with Layout = l }
    let groups (f: Network -> string[]) (g: Graph) : Graph = { g with Groups = f }
    let sizes (f: Network -> float[]) (g: Graph) : Graph = { g with Sizes = f }
    let arrows (g: Graph) : Graph = { g with Arrows = true }
    let labels (show: bool) (g: Graph) : Graph = { g with Labels = Some show }

    // ready measures, from the data layer
    let private numbered (word: string) (ids: int[]) = ids |> Array.map (fun c -> word + " " + string (c + 1))
    let communities (n: Network) : string[] = numbered "community" (Network.communities n)
    let components (n: Network) : string[] = numbered "part" (Network.components n)
    let degree (n: Network) : float[] =
        let into, out = Network.degrees n
        Array.init into.Length (fun v -> float (into.[v] + out.[v]))
    let pageRank (n: Network) : float[] = Network.pageRank 0.85 60 n
    let betweenness (n: Network) : float[] = Network.betweenness false n

    /// The places fitted into `room`, a margin of `pad` around them.
    let private fitted (layout: GraphLayout) (room: Rect) (pad: float32) (places: Vec2[]) : Vec2 -> Vec2 =
        if places.Length = 0 then id
        else
            let xs = places |> Array.map (fun p -> p.X)
            let ys = places |> Array.map (fun p -> p.Y)
            let x0 = Array.min xs
            let w = Array.max xs - x0
            let y0 = Array.min ys - layout.Above * w
            let h = Array.max ys - y0
            let across = max 1.0f (room.W - 2.0f * pad)
            let down = max 1.0f (room.H - 2.0f * pad)
            let sx = if w > 0.0f then across / w else Single.MaxValue
            let sy = if h > 0.0f then down / h else Single.MaxValue
            let both = min sx sy
            let sx, sy = if layout.Uniform then both, both else sx, sy
            let sx = if w > 0.0f then sx else 0.0f
            let sy = if h > 0.0f then sy else 0.0f
            let left = room.X + (room.W - w * sx) * 0.5f
            let top = room.Y + (room.H - h * sy) * 0.5f
            fun p -> Vec2.create (left + (p.X - x0) * sx) (top + (p.Y - y0) * sy)

    /// Nodes that cover each other pushed apart, each half of the way, a few rounds; they stay in the room.  Up to a few hundred nodes, beyond that they are small dots anyway.
    let private apart (room: Rect) (radius: int -> float32) (at: Vec2[]) : unit =
        if at.Length <= 600 then
            let within (p: Vec2) (r: float32) =
                Vec2.create (min (room.X + room.W - r) (max (room.X + r) p.X)) (min (room.Y + room.H - r) (max (room.Y + r) p.Y))
            let mutable moved = true
            let mutable round = 0
            while moved && round < 40 do
                moved <- false
                round <- round + 1
                for i in 0 .. at.Length - 1 do
                    for j in i + 1 .. at.Length - 1 do
                        let need = radius i + radius j + 6.0f
                        let dx = at.[j].X - at.[i].X
                        let dy = at.[j].Y - at.[i].Y
                        let d = MathF.Sqrt(dx * dx + dy * dy)
                        if d < need - 0.5f then
                            moved <- true
                            // two at one place part sideways
                            let ux, uy = if d > 0.01f then dx / d, dy / d else 1.0f, 0.0f
                            let step = (need - d) * 0.5f
                            at.[i] <- within (Vec2.create (at.[i].X - ux * step) (at.[i].Y - uy * step)) (radius i)
                            at.[j] <- within (Vec2.create (at.[j].X + ux * step) (at.[j].Y + uy * step)) (radius j)

    let figure (g: Graph) : Figure =
        let n = g.Network
        // worked out once for the figure, whatever the size it is drawn at
        let mutable worked : (Vec2[] * string[] * float[]) voption = ValueNone
        let data () =
            match worked with
            | ValueSome w -> w
            | ValueNone ->
                let w = (g.Layout.Place n, g.Groups n, g.Sizes n)
                worked <- ValueSome w
                w
        Figure.make (fun view ->
            let th = view.Theme
            let places, groups, sizes = data ()
            let names = Array.distinct groups
            let says =
                "Graph of " + string (Network.nodes n) + " nodes and " + string (Network.edges n) + " links"
                + (if names.Length > 1 then " in " + string names.Length + " groups" else "")
            Kit.plan (Kit.head g.Title says) (Kit.items view names) view (fun room ->
                let count = Network.nodes n
                let shown v = groups.Length = 0 || not (View.isHidden view groups.[v])
                let most = if sizes.Length = 0 then 0.0 else Array.max sizes
                let base' = if count > 200 then 3.5f elif count > 60 then 5.0f else 7.0f
                let radius v = if most > 0.0 then base' * 0.6f + base' * 1.6f * float32 (Math.Sqrt(Kit.positive sizes.[v] / most)) else base'
                let labelled = defaultArg g.Labels (count <= 60)
                let pad = (if most > 0.0 then base' * 2.2f else base') + (if labelled then th.TextPx * 1.6f else 4.0f)
                let toRoom = fitted g.Layout room pad places
                let at = places |> Array.map toRoom
                if g.Layout.Loose then apart room radius at
                let fill v = Kit.colour th (if names.Length = 0 then 0 else Array.IndexOf(names, groups.[v]))
                let into, out = Network.degrees n
                let edges = ResizeArray<Mark>()
                let heads = ResizeArray<Mark>()
                let heaviest = if Network.edges n = 0 then 1.0 else max 1.0e-12 (Array.max (n.Weights |> Array.map abs))
                let lightest = if Network.edges n = 0 then 1.0 else Array.min (n.Weights |> Array.map abs)
                for e in 0 .. Network.edges n - 1 do
                    let a = n.From.[e]
                    let b = n.To.[e]
                    if a <> b && shown a && shown b then
                        let points = g.Layout.Route at.[a] at.[b]
                        let ties = [| n.Names.[a]; n.Names.[b] |]
                        let key = "edge/" + n.Names.[a] + ">" + n.Names.[b] + "#" + string e
                        let width = if lightest = heaviest then 1.2f else 0.8f + 3.2f * float32 (abs n.Weights.[e] / heaviest)
                        let tip = Kit.tip "link" (n.Names.[a] + " → " + n.Names.[b]) (Fmt.value n.Weights.[e])
                        // with an arrow the line ends where the head starts, outside the node
                        let points =
                            if not g.Arrows then points
                            else
                                let tip' = points.[points.Length - 1]
                                let prev = points.[points.Length - 2]
                                let d = Vec2.distance prev tip'
                                if d < 1.0f then points
                                else
                                    let ux = (tip'.X - prev.X) / d
                                    let uy = (tip'.Y - prev.Y) / d
                                    let back = radius b + 1.0f
                                    let point = Vec2.create (tip'.X - ux * back) (tip'.Y - uy * back)
                                    let arrow = Diagram.head point (Vec2.create ux uy) (7.0f + width)
                                    heads.Add { Kit.polygon (key + "/head") arrow at.[a] (Color.withAlpha 0.9f th.Muted) with Ties = ties; Order = e }
                                    let stem = Array.copy points
                                    stem.[stem.Length - 1] <- Vec2.create (point.X - ux * 5.0f) (point.Y - uy * 5.0f)
                                    stem
                        edges.Add { Kit.line key points width (Color.withAlpha 0.45f th.Muted) with Ties = ties; Tip = tip; Order = e }
                let nodes =
                    [| for v in 0 .. count - 1 do
                         if shown v then
                             let name = n.Names.[v]
                             let value =
                                 string into.[v] + " in · " + string out.[v] + " out"
                                 + (if sizes.Length > 0 then " · " + Fmt.value sizes.[v] else "")
                             let about = if groups.Length = 0 then "links" else groups.[v]
                             yield { Kit.dot ("node/" + name) at.[v] (radius v) (fill v) with Ties = [| name |]; Tip = Kit.tip name about value; Order = v } |]
                let texts =
                    if not labelled then [||]
                    else
                        let size = th.TextPx * 0.9f
                        let spots v : Kit.Spot list =
                            let p = at.[v]
                            let r = radius v
                            [ { At = Vec2.create p.X (p.Y + r + size * 0.75f); Align = TextAlign.Center }
                              { At = Vec2.create (p.X + r + 4.0f) p.Y; Align = TextAlign.Left }
                              { At = Vec2.create (p.X - r - 4.0f) p.Y; Align = TextAlign.Right }
                              { At = Vec2.create p.X (p.Y - r - size * 0.75f); Align = TextAlign.Center }
                              { At = Vec2.create p.X (p.Y + r + size * 2.0f); Align = TextAlign.Center } ]
                        let dots = [ for v in 0 .. count - 1 do if shown v then yield let r = radius v * 0.85f in Rect.create (at.[v].X - r) (at.[v].Y - r) (2.0f * r) (2.0f * r) ]
                        Array.init count id
                        |> Array.filter shown
                        |> Array.sortBy (fun v -> -(radius v), v)
                        |> Array.map (fun v ->
                            let name = n.Names.[v]
                            spots v, [ { Kit.label ("name/" + name) at.[v] size th.Text name with Ties = [| name |]; Order = v } ])
                        |> Kit.declutter room dots edges
                Kit.drawing (Array.concat [ edges.ToArray(); heads.ToArray(); nodes; texts ])))
