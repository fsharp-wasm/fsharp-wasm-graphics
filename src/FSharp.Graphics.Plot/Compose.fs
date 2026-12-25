namespace FSharp.Graphics.Plot

open System
open FSharp.Math
open FSharp.Graphics.Scene

/// Anything that lays itself out as marks: a chart of a `Spec`, a graph, a flow, a grid of others.  Whatever it is, it moves, is hovered, lit, selected, switched off in its legend,
/// described and exported in the same way.  A plotter knows a figure by reference: keep the one you made until the data changes.
type Figure = { Layout: View -> Plan }

/// Figures, and figures made of figures.  The parts keep what they are (their own scales, their own way of being picked) and share what a chart has: they move together, one legend click
/// switches a name off in all of them, and the marks of the same data light up across them.
module Figure =

    /// A figure of a layout of your own.
    let make (layout: View -> Plan) : Figure = { Layout = layout }

    /// A chart of a spec as a figure.
    let ofSpec (spec: Spec) : Figure = { Layout = fun view -> Plot.plan view spec }

    let private move (dx: float32) (dy: float32) (r: Rect) : Rect = Rect.create (r.X + dx) (r.Y + dy) r.W r.H

    let rec private moved (dx: float32) (dy: float32) (key: string) (pick: Pick) : Pick =
        match pick with
        | Panels panels -> Panels(panels |> Array.map (fun c -> { Area = move dx dy c.Area; Key = key + c.Key; Plot = move dx dy c.Plot; Pick = moved dx dy key c.Pick }))
        | other -> other

    /// The figures in rows of `columns`, under one title: small multiples, or a dashboard.  The marks are drawn with the style of the first.
    let grid (title: string) (columns: int) (figures: Figure list) : Figure =
        make (fun view ->
            let th = view.Theme
            let cells = Array.ofList figures
            let across = max 1 (min columns cells.Length)
            let down = max 1 ((cells.Length + across - 1) / across)
            let top = if title = "" then 0.0f else th.TextPx * 2.6f
            let w = view.Size.X / float32 across
            let h = (view.Size.Y - top) / float32 down
            let parts =
                cells |> Array.mapi (fun i f ->
                    let x = float32 (i % across) * w
                    let y = top + float32 (i / across) * h
                    let p = f.Layout { view with Size = Vec2.create w h }
                    (x, y, "p" + string i + "/", p))
            let sizes = parts |> Array.map (fun (_, _, _, p) -> p.Target.Domains.Length)
            let starts = Array.init parts.Length (fun i -> Array.sum (Array.sub sizes 0 i))
            // what stands behind or in front of the marks of every part, at the domains the tween is at
            let each (of': Plan -> float[] -> Scene) (d: float[]) =
                [ for i in 0 .. parts.Length - 1 do
                    let (x, y, _, p) = parts.[i]
                    let own = if starts.[i] + sizes.[i] <= d.Length then Array.sub d starts.[i] sizes.[i] else p.Target.Domains
                    yield Scene.translate x y (of' p own) ]
            let marks =
                parts |> Array.mapi (fun i (x, y, key, p) ->
                    p.Target.Marks |> Array.map (fun m ->
                        { Mark.translate x y m with Key = key + m.Key; Cluster = (if m.Cluster < 0 then -1 else (i + 1) * 1000000 + m.Cluster) }))
            let legend = parts |> Array.collect (fun (x, y, _, p) -> p.Legend |> Array.map (fun it -> { it with Box = move x y it.Box }))
            let first = if parts.Length = 0 then Head.empty else (let (_, _, _, p) = parts.[0] in p.Head)
            { Head =
                { first with
                    Title = title; Subtitle = ""
                    Says = String.Join(". ", parts |> Array.map (fun (_, _, _, p) -> (if p.Head.Title = "" then "" else p.Head.Title + ": ") + p.Head.Says)) }
              View = view
              Plot = Rect.create 0.0f top view.Size.X (view.Size.Y - top)
              Legend = legend
              Target = { Marks = Array.concat marks; Domains = parts |> Array.collect (fun (_, _, _, p) -> p.Target.Domains) }
              Chrome = (fun d ->
                  Group(each (fun p own -> Group [ Page.heading th p.Head.Title p.Head.Subtitle p.View.Size; p.Chrome own ]) d))
              Front = (fun d -> Group(each (fun p own -> p.Front own) d))
              Pick =
                Panels(
                    parts |> Array.map (fun (x, y, key, p) ->
                        { Area = Rect.create x y w h; Key = key; Plot = move x y p.Plot; Pick = moved x y key p.Pick })) })
