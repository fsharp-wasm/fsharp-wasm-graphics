namespace FSharp.Graphics.Figures

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Charts
open FSharp.Graphics.Plot
open FSharp.Wasm.Frame

/// Parts of parts: a `Hierarchy` of the data layer and a value for every leaf, as a sunburst, an icicle, a nested treemap or packed circles.  Each branch keeps its colour, every mark
/// is tied to the path down to it (pointing at one lights the way from the top; selecting a branch lights everything under it), and the same key in another of these figures moves
/// there, so a sunburst turns into a treemap.
module Tree =

    /// What every shape reads: the value of every node, its path, the branch it belongs to and the depth of the tree.
    type private Parts =
        { Tree: Hierarchy
          /// the values of the leaves before leaf i
          Before: float[]
          Value: float[]
          Path: string[]
          Ties: string[][]
          Branch: int[]
          Depth: int }

    let private read (tree: Hierarchy) (values: float[]) : Parts =
        let before = Array.zeroCreate<float> (tree.Leaves + 1)
        for i in 0 .. tree.Leaves - 1 do
            before.[i + 1] <- before.[i] + (if i < values.Length then Kit.positive values.[i] else 0.0)
        let count = tree.Nodes.Length
        let path = Array.create count ""
        let ties : string[][] = Array.create count [||]
        let branch = Array.create count 0
        // a node is made after its parent
        for k in 1 .. count - 1 do
            let node = tree.Nodes.[k]
            let up = node.Parent
            path.[k] <- (if up = 0 then node.Label else path.[up] + " / " + node.Label)
            ties.[k] <- Array.append ties.[up] [| path.[k] |]
            branch.[k] <- (if up = 0 then Array.IndexOf(tree.Nodes.[0].Children, k) else branch.[up])
        { Tree = tree
          Before = before
          Value = tree.Nodes |> Array.map (fun n -> before.[n.Hi] - before.[n.Lo])
          Path = path; Ties = ties; Branch = branch
          Depth = tree.Nodes |> Array.fold (fun m n -> max m (n.Level + 1)) 0 }

    let private fill (th: Theme) (p: Parts) (k: int) : Color =
        Color.lerp (Kit.colour th p.Branch.[k]) th.Background (min 0.55f (0.2f * float32 p.Tree.Nodes.[k].Level))

    let private about (p: Parts) (k: int) : Tip =
        let total = p.Value.[0]
        Kit.tip p.Path.[k] p.Tree.Nodes.[k].Label (Fmt.value p.Value.[k] + (if total > 0.0 then " · " + Fmt.percent (p.Value.[k] / total * 100.0) else ""))

    /// The nodes that are drawn (the root and what is worth nothing are not).
    let private visible (p: Parts) : int[] = Array.init p.Tree.Nodes.Length id |> Array.filter (fun k -> k > 0 && p.Value.[k] > 0.0)

    let private shape (p: Parts) (k: int) (m: Mark) : Mark = { m with Ties = p.Ties.[k]; Tip = about p k; Order = p.Tree.Nodes.[k].Level * 4 }

    let private caption (th: Theme) (p: Parts) (k: int) (on: Color) (at: Vec2) (room: float32) : Mark[] =
        let text = Kit.fit th room p.Tree.Nodes.[k].Label
        // a stub of two or three letters says less than nothing
        if text = "" || (text.EndsWith "…" && text.Length < 5) then [||]
        else [| { Kit.label ("h/" + p.Path.[k] + "/label") at th.TextPx (Kit.ink on) text with Ties = p.Ties.[k]; Order = p.Tree.Nodes.[k].Level * 4; Origin = [| at.X; at.Y |] } |]

    let private figureOf (kind: string) (title: string) (tree: Hierarchy) (values: float[]) (draw: View -> Rect -> Parts -> Mark[]) : Figure =
        let parts = read tree values
        let says = kind + " of " + string tree.Leaves + " leaves, " + Fmt.value parts.Value.[0] + " in all"
        Figure.make (fun view -> Kit.plan (Kit.head title says) [||] view (fun room -> Kit.drawing (draw view room parts)))

    /// Rings around the whole: every level one ring further out, every node as wide as its share.
    let sunburst (title: string) (tree: Hierarchy) (values: float[]) : Figure =
        figureOf "Sunburst" title tree values (fun view room p ->
            let th = view.Theme
            let cx = room.X + room.W * 0.5f
            let cy = room.Y + room.H * 0.5f
            let r = max 20.0f (min room.W room.H * 0.5f - 4.0f)
            let hole = r * 0.22f
            let ring = (r - hole) / float32 (max 1 p.Depth)
            let total = p.Value.[0]
            let angle (v: float) = -MathF.PI * 0.5f + MathF.PI * 2.0f * float32 (v / total)
            [| if total > 0.0 then
                 for k in visible p do
                     let node = p.Tree.Nodes.[k]
                     let a0 = angle p.Before.[node.Lo]
                     let a1 = angle p.Before.[node.Hi]
                     let rIn = hole + ring * float32 node.Level
                     let rOut = rIn + ring - 1.0f
                     yield shape p k { Mark.make ("h/" + p.Path.[k]) ArcMark [| cx; cy; rIn; rOut; a0; a1 |] (fill th p k) with Origin = [| cx; cy; rIn; rIn; a0; a1 |] }
                     let mid = (rIn + rOut) * 0.5f
                     let across = (a1 - a0) * mid
                     if across > th.TextPx * 2.5f && ring > th.TextPx * 1.3f then
                         yield! caption th p k (fill th p k) (Kit.polar cx cy mid ((a0 + a1) * 0.5f)) (min across (ring * 1.6f))
                 yield Kit.label "h/total" (Vec2.create cx cy) (th.TextPx * 1.4f) th.Text (Fmt.value total) |])

    /// The same as columns from left to right: the root at the left, every node as high as its share.
    let icicle (title: string) (tree: Hierarchy) (values: float[]) : Figure =
        figureOf "Icicle" title tree values (fun view room p ->
            let th = view.Theme
            let wide = room.W / float32 (max 1 p.Depth)
            let total = p.Value.[0]
            [| if total > 0.0 then
                 for k in visible p do
                     let node = p.Tree.Nodes.[k]
                     let y0 = room.Y + room.H * float32 (p.Before.[node.Lo] / total)
                     let y1 = room.Y + room.H * float32 (p.Before.[node.Hi] / total)
                     let r = Rect.create (room.X + wide * float32 node.Level) y0 (max 1.0f (wide - 1.0f)) (max 0.5f (y1 - y0 - 1.0f))
                     yield shape p k { Kit.rect ("h/" + p.Path.[k]) r (fill th p k) with Origin = [| r.X; r.Y; 0.0f; r.H |] }
                     if r.H > th.TextPx * 1.4f then yield! caption th p k (fill th p k) (Vec2.create (r.X + r.W * 0.5f) (r.Y + r.H * 0.5f)) (r.W - 8.0f) |])

    /// Rectangles inside rectangles (squarified), a branch with its name above its parts.
    let treemap (title: string) (tree: Hierarchy) (values: float[]) : Figure =
        figureOf "Treemap" title tree values (fun view room p ->
            let th = view.Theme
            let out = ResizeArray<Mark>()
            let head = th.TextPx * 1.5f
            let rec divide (k: int) (area: Rect) =
                let children = p.Tree.Nodes.[k].Children
                let boxes = Hierarchy.squarify (children |> Array.map (fun c -> p.Value.[c])) area
                for i in 0 .. children.Length - 1 do
                    let c = children.[i]
                    let b = boxes.[i]
                    if b.W > 2.0f && b.H > 2.0f then
                        let r = Rect.create (b.X + 1.0f) (b.Y + 1.0f) (b.W - 2.0f) (b.H - 2.0f)
                        let branch = p.Tree.Nodes.[c].Children.Length > 0
                        // a block is darker than the parts in it: a part that is faded shows the block behind it, and must not look brighter than the one that is lit
                        let colour =
                            if branch then Color.lerp (Kit.colour th p.Branch.[c]) th.Background (0.7f - 0.08f * float32 p.Tree.Nodes.[c].Level)
                            else fill th p c
                        out.Add(shape p c { Kit.rect ("h/" + p.Path.[c]) r colour with Origin = [| r.X + r.W * 0.5f; r.Y + r.H * 0.5f; 0.0f; 0.0f |] })
                        if branch && r.H > head * 2.0f && r.W > 24.0f then
                            out.AddRange(caption th p c colour (Vec2.create (r.X + r.W * 0.5f) (r.Y + head * 0.5f + 1.0f)) (r.W - 8.0f))
                            divide c (Rect.create (r.X + 2.0f) (r.Y + head) (r.W - 4.0f) (r.H - head - 2.0f))
                        elif branch then divide c r
                        elif r.H > th.TextPx * 1.5f then out.AddRange(caption th p c colour (Vec2.create (r.X + r.W * 0.5f) (r.Y + r.H * 0.5f)) (r.W - 6.0f))
            divide 0 room
            out.ToArray())

    /// Circles of these radii placed without overlap, the largest first, each where it touches two others nearest to the middle.
    let private pack (radii: float[]) : (float * float)[] * float =
        let n = radii.Length
        let order = Array.init n id |> Array.sortBy (fun i -> -radii.[i], i)
        let x = Array.zeroCreate<float> n
        let y = Array.zeroCreate<float> n
        let placed = ResizeArray<int>()
        let free (i: int) (px: float) (py: float) =
            placed.TrueForAll(fun j ->
                let d = radii.[i] + radii.[j] - 1.0e-6
                (px - x.[j]) * (px - x.[j]) + (py - y.[j]) * (py - y.[j]) >= d * d)
        for i in order do
            if placed.Count = 1 then x.[i] <- radii.[placed.[0]] + radii.[i]
            elif placed.Count > 1 then
                let mutable best = Double.MaxValue
                let consider (px: float) (py: float) =
                    let d = px * px + py * py
                    if d < best && free i px py then
                        best <- d
                        x.[i] <- px
                        y.[i] <- py
                // the places that touch two of the circles that are there
                for a in 0 .. placed.Count - 1 do
                    let j = placed.[a]
                    for b in a + 1 .. placed.Count - 1 do
                        let k = placed.[b]
                        let r1 = radii.[j] + radii.[i]
                        let r2 = radii.[k] + radii.[i]
                        let dx = x.[k] - x.[j]
                        let dy = y.[k] - y.[j]
                        let d = sqrt (dx * dx + dy * dy)
                        if d > 0.0 && d <= r1 + r2 then
                            let along = (r1 * r1 - r2 * r2 + d * d) / (2.0 * d)
                            let off = sqrt (max 0.0 (r1 * r1 - along * along))
                            let mx = x.[j] + along * dx / d
                            let my = y.[j] + along * dy / d
                            consider (mx - off * dy / d) (my + off * dx / d)
                            consider (mx + off * dy / d) (my - off * dx / d)
                if best = Double.MaxValue then
                    let right = placed |> Seq.map (fun j -> x.[j] + radii.[j]) |> Seq.max
                    x.[i] <- right + radii.[i]
                    y.[i] <- 0.0
            placed.Add i
        if n = 0 then [||], 0.0
        else
            let mx = (Array.init n (fun i -> x.[i] - radii.[i]) |> Array.min) * 0.5 + (Array.init n (fun i -> x.[i] + radii.[i]) |> Array.max) * 0.5
            let my = (Array.init n (fun i -> y.[i] - radii.[i]) |> Array.min) * 0.5 + (Array.init n (fun i -> y.[i] + radii.[i]) |> Array.max) * 0.5
            let centred = Array.init n (fun i -> (x.[i] - mx, y.[i] - my))
            let around = Array.init n (fun i -> let (cx, cy) = centred.[i] in sqrt (cx * cx + cy * cy) + radii.[i]) |> Array.max
            centred, around

    /// Circles inside circles: the area of a leaf is its value.
    let circles (title: string) (tree: Hierarchy) (values: float[]) : Figure =
        figureOf "Packed circles" title tree values (fun view room p ->
            let th = view.Theme
            let count = p.Tree.Nodes.Length
            let radius = Array.zeroCreate<float> count
            let offset : (float * float)[] = Array.create count (0.0, 0.0)
            let pad = (sqrt p.Value.[0]) * 0.02
            // the children first (a node is made after its parent), so their radii are known when the parent packs them
            for k in count - 1 .. -1 .. 0 do
                let children = p.Tree.Nodes.[k].Children |> Array.filter (fun c -> p.Value.[c] > 0.0)
                if children.Length = 0 then radius.[k] <- sqrt p.Value.[k]
                else
                    let places, around = pack (children |> Array.map (fun c -> radius.[c] + pad * 0.5))
                    children |> Array.iteri (fun i c -> offset.[c] <- places.[i])
                    radius.[k] <- around + pad
            let scale = if radius.[0] > 0.0 then float (min room.W room.H) * 0.5 / radius.[0] else 0.0
            let centre = Array.create count (Vec2.create (room.X + room.W * 0.5f) (room.Y + room.H * 0.5f))
            for k in 1 .. count - 1 do
                let up = p.Tree.Nodes.[k].Parent
                let (dx, dy) = offset.[k]
                centre.[k] <- Vec2.create (centre.[up].X + float32 (dx * scale)) (centre.[up].Y + float32 (dy * scale))
            [| for k in visible p do
                 let r = float32 (radius.[k] * scale)
                 let branch = p.Tree.Nodes.[k].Children.Length > 0
                 let colour = if branch then Color.withAlpha 0.22f (Kit.colour th p.Branch.[k]) else fill th p k
                 yield shape p k (Kit.dot ("h/" + p.Path.[k]) centre.[k] r colour)
                 if not branch && r * 2.0f > th.TextPx * 2.4f then yield! caption th p k colour centre.[k] (r * 1.8f) |]
            |> fun circles ->
                // the branches are named at their top, over everything inside them
                let names =
                    [| for k in p.Tree.Nodes.[0].Children do
                         let r = float32 (radius.[k] * scale)
                         if p.Value.[k] > 0.0 && p.Tree.Nodes.[k].Children.Length > 0 && r > th.TextPx * 2.0f then
                             let at = Vec2.create centre.[k].X (centre.[k].Y - r + th.TextPx * 0.8f)
                             yield { Kit.label ("h/" + p.Path.[k] + "/label") at th.TextPx th.Text p.Tree.Nodes.[k].Label with Ties = p.Ties.[k]; Origin = [| at.X; at.Y |] } |]
                Array.append circles names)
