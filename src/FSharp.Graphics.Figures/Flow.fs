namespace FSharp.Graphics.Figures

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Plot
open FSharp.Wasm.Frame

/// Weighted graphs as quantities: what flows from where to where (sankey), between whom (chord), and every pair at once (matrix).
module Flow =

    let private says (what: string) (n: Network) : string =
        what + " of " + string (Network.nodes n) + " nodes and " + string (Network.edges n) + " flows, " + Fmt.value (n.Weights |> Array.sumBy Kit.positive) + " in all"

    /// What comes into and goes out of every node, over the edges that are counted.
    let private through (n: Network) (counted: int -> bool) : float[] * float[] =
        let into = Array.zeroCreate<float> (Network.nodes n)
        let out = Array.zeroCreate<float> (Network.nodes n)
        for e in 0 .. Network.edges n - 1 do
            if counted e then
                let w = Kit.positive n.Weights.[e]
                out.[n.From.[e]] <- out.[n.From.[e]] + w
                into.[n.To.[e]] <- into.[n.To.[e]] + w
        into, out

    /// A sankey diagram: the nodes in columns along the flow, as high as what passes through them, the flows as bands as thick as their weight.  A flow that closes a cycle cannot
    /// run forward and is left out (the description says how many).
    let sankey (title: string) (n: Network) : Figure =
        let back = Network.backEdges n
        let dropped = back |> Array.filter id |> Array.length
        let counted e = not back.[e] && Kit.positive n.Weights.[e] > 0.0
        let layers =
            let layer = Network.layers n
            let last = if layer.Length = 0 then 0 else Array.max layer
            let into, out = through n counted
            // what nothing leaves stands at the end
            Array.init layer.Length (fun v -> if out.[v] = 0.0 && into.[v] > 0.0 then last else layer.[v])
        Figure.make (fun view ->
            let th = view.Theme
            let text = says "Sankey diagram" n + (if dropped > 0 then ", " + string dropped + " that close a cycle not drawn" else "")
            Kit.plan (Kit.head title text) [||] view (fun room ->
                let count = Network.nodes n
                let into, out = through n counted
                let value = Array.init count (fun v -> max into.[v] out.[v])
                let columns = if count = 0 then 1 else Array.max layers + 1
                let wide = 14.0f
                let gap = 10.0f
                let members = Array.init columns (fun c -> Array.init count id |> Array.filter (fun v -> layers.[v] = c && value.[v] > 0.0))
                let scale =
                    members
                    |> Array.fold (fun m vs ->
                        let sum = vs |> Array.sumBy (fun v -> value.[v])
                        if sum <= 0.0 then m else min m (float (max 1.0f (room.H - gap * float32 (vs.Length - 1))) / sum)) Double.MaxValue
                let scale = if scale = Double.MaxValue then 0.0 else scale
                let high v = float32 (value.[v] * scale)
                let x v = room.X + float32 layers.[v] * (room.W - wide) / float32 (max 1 (columns - 1))
                let top = Array.zeroCreate<float32> count
                let stack (vs: int[]) =
                    let total = (vs |> Array.sumBy high) + gap * float32 (max 0 (vs.Length - 1))
                    let mutable y = room.Y + (room.H - total) * 0.5f
                    for v in vs do
                        top.[v] <- y
                        y <- y + high v + gap
                for vs in members do stack vs
                // order each column by the weighted middle of its neighbours, a few sweeps each way
                for sweep in 0 .. 5 do
                    let order = if sweep % 2 = 0 then [| 0 .. columns - 1 |] else [| columns - 1 .. -1 .. 0 |]
                    for c in order do
                        let weight = Array.zeroCreate<float> count
                        let sum = Array.zeroCreate<float> count
                        for e in 0 .. Network.edges n - 1 do
                            if counted e then
                                let a = n.From.[e]
                                let b = n.To.[e]
                                let v, u = if sweep % 2 = 0 then b, a else a, b
                                weight.[v] <- weight.[v] + n.Weights.[e]
                                sum.[v] <- sum.[v] + n.Weights.[e] * float (top.[u] + high u * 0.5f)
                        let middle v = if weight.[v] > 0.0 then sum.[v] / weight.[v] else float (top.[v] + high v * 0.5f)
                        members.[c] <- members.[c] |> Array.sortBy (fun v -> middle v, v)
                        stack members.[c]
                // where every flow leaves its source and enters its target: in the order of the other end, so that bands cross as little as they can
                let edges = Array.init (Network.edges n) id |> Array.filter counted
                let leave = Array.zeroCreate<float32> (Network.edges n)
                let enter = Array.zeroCreate<float32> (Network.edges n)
                let slot (place: float32[]) (ends: int -> int) (other: int -> int) =
                    let used = Array.zeroCreate<float32> count
                    for e in edges |> Array.sortBy (fun e -> top.[other e], e) do
                        place.[e] <- top.[ends e] + used.[ends e]
                        used.[ends e] <- used.[ends e] + float32 (n.Weights.[e] * scale)
                slot leave (fun e -> n.From.[e]) (fun e -> n.To.[e])
                slot enter (fun e -> n.To.[e]) (fun e -> n.From.[e])
                let bands =
                    [| for e in edges do
                         let a = n.From.[e]
                         let b = n.To.[e]
                         let thick = float32 (n.Weights.[e] * scale)
                         let x0 = x a + wide
                         let x1 = x b
                         let mid = (x0 + x1) * 0.5f
                         let curve (y0: float32) (y1: float32) = Kit.cubic (Vec2.create x0 y0) (Vec2.create mid y0) (Vec2.create mid y1) (Vec2.create x1 y1) 20
                         let upper = curve leave.[e] enter.[e]
                         let lower = curve (leave.[e] + thick) (enter.[e] + thick) |> Array.rev
                         let outline = Array.append upper lower
                         // the band unrolls from its source
                         let origin = Vec2.create x0 (leave.[e] + thick * 0.5f)
                         yield { Kit.polygon ("flow/" + n.Names.[a] + ">" + n.Names.[b] + "#" + string e) outline origin (Color.withAlpha 0.42f (Kit.colour th a)) with
                                    Ties = [| n.Names.[a]; n.Names.[b] |]; Tip = Kit.tip "flow" (n.Names.[a] + " → " + n.Names.[b]) (Fmt.value n.Weights.[e]); Order = layers.[a] } |]
                let nodes =
                    [| for v in 0 .. count - 1 do
                         if value.[v] > 0.0 then
                             let name = n.Names.[v]
                             let r = Rect.create (x v) top.[v] wide (max 1.0f (high v))
                             yield { Kit.rect ("node/" + name) r (Kit.colour th v) with
                                        Origin = [| r.X; r.Y; r.W; 0.0f |]; Ties = [| name |]; Tip = Kit.tip name "through" (Fmt.value value.[v]); Order = layers.[v] }
                    |]
                // the name is beside its node, towards the middle of the picture first; where that is taken, on the other side or above
                let names =
                    Array.init count id
                    |> Array.filter (fun v -> value.[v] > 0.0)
                    |> Array.sortBy (fun v -> -value.[v], v)
                    |> Array.map (fun v ->
                        let middle = top.[v] + high v * 0.5f
                        let right : Kit.Spot = { At = Vec2.create (x v + wide + 6.0f) middle; Align = TextAlign.Left }
                        let left : Kit.Spot = { At = Vec2.create (x v - 6.0f) middle; Align = TextAlign.Right }
                        let above : Kit.Spot = { At = Vec2.create (x v + wide * 0.5f) (top.[v] - th.TextPx * 0.7f); Align = TextAlign.Center }
                        let lower : Kit.Spot = { right with At = Vec2.create right.At.X (middle + th.TextPx * 1.3f) }
                        let spots = if layers.[v] * 2 < columns - 1 then [ right; left; above; lower ] else [ left; right; above; lower ]
                        let name = n.Names.[v]
                        let full = { Kit.label ("name/" + name) (Vec2.create (x v) middle) th.TextPx th.Text (name + "  " + Fmt.value value.[v]) with Ties = [| name |]; Order = layers.[v] }
                        spots, [ full; { full with Text = name } ])
                    |> Kit.declutter room [ for v in 0 .. count - 1 -> Rect.create (x v) top.[v] wide (high v) ] bands
                Kit.drawing (Array.concat [ bands; nodes; names ])))

    /// A chord diagram: the nodes around a circle, each as wide as what goes out of it and comes in, and every flow a ribbon between its two places.
    let chord (title: string) (n: Network) : Figure =
        Figure.make (fun view ->
            let th = view.Theme
            Kit.plan (Kit.head title (says "Chord diagram" n)) [||] view (fun room ->
                let count = Network.nodes n
                let counted e = Kit.positive n.Weights.[e] > 0.0
                let into, out = through n counted
                let value = Array.init count (fun v -> into.[v] + out.[v])
                let total = Array.sum value
                let cx = room.X + room.W * 0.5f
                let cy = room.Y + room.H * 0.5f
                let r = max 20.0f (min room.W room.H * 0.5f - th.TextPx * 2.6f)
                let inner = r - 12.0f
                let gap = if count = 0 then 0.0f else min 0.03f (MathF.PI / float32 count)
                let unit = if total > 0.0 then float (MathF.PI * 2.0f - gap * float32 count) / total else 0.0
                let start = Array.zeroCreate<float32> count
                let mutable a = -MathF.PI * 0.5f
                for v in 0 .. count - 1 do
                    start.[v] <- a
                    a <- a + float32 (value.[v] * unit) + gap
                let cursor = Array.copy start
                let take (v: int) (w: float) : float32 * float32 =
                    let from = cursor.[v]
                    cursor.[v] <- from + float32 (w * unit)
                    from, cursor.[v]
                let centre = Vec2.create cx cy
                let around (a0: float32) (a1: float32) =
                    let steps = max 2 (int (MathF.Ceiling(abs (a1 - a0) * inner / 6.0f)))
                    Array.init (steps + 1) (fun i -> Kit.polar cx cy inner (a0 + (a1 - a0) * float32 i / float32 steps))
                let ribbons =
                    [| for e in 0 .. Network.edges n - 1 do
                         if counted e then
                             let s = n.From.[e]
                             let t = n.To.[e]
                             let s0, s1 = take s n.Weights.[e]
                             let t0, t1 = take t n.Weights.[e]
                             let bend (p: Vec2) (q: Vec2) = Kit.cubic p centre centre q 24
                             let outline =
                                 Array.concat
                                     [ around s0 s1
                                       bend (Kit.polar cx cy inner s1) (Kit.polar cx cy inner t0)
                                       around t0 t1
                                       bend (Kit.polar cx cy inner t1) (Kit.polar cx cy inner s0) ]
                             yield { Kit.polygon ("ribbon/" + n.Names.[s] + ">" + n.Names.[t] + "#" + string e) outline (Kit.polar cx cy inner s0) (Color.withAlpha 0.5f (Kit.colour th s)) with
                                        Ties = [| n.Names.[s]; n.Names.[t] |]; Tip = Kit.tip "flow" (n.Names.[s] + " → " + n.Names.[t]) (Fmt.value n.Weights.[e]); Order = s } |]
                let arcs =
                    [| for v in 0 .. count - 1 do
                         if value.[v] > 0.0 then
                             let name = n.Names.[v]
                             let a0 = start.[v]
                             let a1 = a0 + float32 (value.[v] * unit)
                             yield { Mark.make ("node/" + name) ArcMark [| cx; cy; inner + 2.0f; r; a0; a1 |] (Kit.colour th v) with
                                        Origin = [| cx; cy; inner + 2.0f; r; a0; a0 |]; Ties = [| name |]
                                        Tip = Kit.tip name "out · in" (Fmt.value out.[v] + " · " + Fmt.value into.[v]); Order = v }
                             let mid = (a0 + a1) * 0.5f
                             let side = MathF.Cos mid
                             let p = Kit.polar cx cy (r + th.TextPx) mid
                             let p = Vec2.create (p.X + side * Axes.textWidth th name * 0.5f) p.Y
                             yield { Kit.label ("name/" + name) p th.TextPx th.Text name with Ties = [| name |]; Order = v } |]
                Kit.drawing (Array.append ribbons arcs)))

    /// The adjacency matrix: a row for where a flow starts, a column for where it ends, a cell as strong as the weight (one hue).  The nodes are in the order of their communities,
    /// so that the groups stand out as blocks along the diagonal.  It stays readable where a node-link picture of the same graph is a knot.
    let matrix (title: string) (n: Network) : Figure =
        let community = Network.communities n
        let order = Array.init (Network.nodes n) id |> Array.sortBy (fun v -> community.[v], v)
        Figure.make (fun view ->
            let th = view.Theme
            Kit.plan (Kit.head title (says "Adjacency matrix" n)) [||] view (fun room ->
                let count = Network.nodes n
                let longest = n.Names |> Array.fold (fun m s -> max m (Axes.textWidth th s)) 0.0f
                let margin = min 110.0f (longest + 12.0f)
                let side = max 1.0f (min (room.W - margin) (room.H - margin) / float32 (max 1 count))
                let left = room.X + margin + max 0.0f ((room.W - margin - side * float32 count) * 0.5f)
                let top = room.Y + margin
                let row = Array.zeroCreate<int> count
                order |> Array.iteri (fun k v -> row.[v] <- k)
                // the weights of the same pair add up
                let sums = Collections.Generic.Dictionary<int, float>()
                for e in 0 .. Network.edges n - 1 do
                    let k = n.From.[e] * count + n.To.[e]
                    let w = Kit.positive n.Weights.[e]
                    sums.[k] <- (match sums.TryGetValue k with | true, v -> v + w | _ -> w)
                let most = sums.Values |> Seq.fold max 0.0
                let cells =
                    [| for a in order do
                         for b in order do
                             match sums.TryGetValue(a * count + b) with
                             | true, w when w > 0.0 ->
                                 let r = Rect.create (left + float32 row.[b] * side + 0.5f) (top + float32 row.[a] * side + 0.5f) (max 0.5f (side - 1.0f)) (max 0.5f (side - 1.0f))
                                 let fill = Color.lerp th.Plot (Kit.colour th 0) (0.25f + 0.75f * float32 (w / most))
                                 yield { Kit.rect ("cell/" + n.Names.[a] + ">" + n.Names.[b]) r fill with
                                            Origin = [| r.X + r.W * 0.5f; r.Y + r.H * 0.5f; 0.0f; 0.0f |]; Ties = [| n.Names.[a]; n.Names.[b] |]
                                            Tip = Kit.tip "flow" (n.Names.[a] + " → " + n.Names.[b]) (Fmt.value w); Order = row.[a] + row.[b] }
                             | _ -> () |]
                let rows, columns =
                    if side < th.TextPx then [||], [||]
                    else
                        order |> Array.map (fun v ->
                            let name = Kit.fit th (margin - 4.0f) n.Names.[v]
                            let at = float32 row.[v] * side + side * 0.5f
                            { Kit.label ("row/" + n.Names.[v]) (Vec2.create (left - 6.0f) (top + at)) th.TextPx th.Muted name with Ties = [| n.Names.[v] |]; Align = TextAlign.Right }),
                        // a column is named above it, or one line higher where its neighbour stands there
                        order |> Array.map (fun v ->
                            let x = left + float32 row.[v] * side + side * 0.5f
                            let spots : Kit.Spot list = [ for line in [ 1.0f; 2.4f ] -> { At = Vec2.create x (top - line * th.TextPx); Align = TextAlign.Center } ]
                            let name = Kit.fit th (2.0f * side) n.Names.[v]
                            spots, [ { Kit.label ("col/" + n.Names.[v]) spots.Head.At th.TextPx th.Muted name with Ties = [| n.Names.[v] |] } ])
                        |> Kit.declutter room Seq.empty Seq.empty
                Kit.drawing (Array.concat [ cells; rows; columns ])))
