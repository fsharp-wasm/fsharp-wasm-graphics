namespace FSharp.Graphics.Figures

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Charts
open FSharp.Graphics.Plot

/// A spot on a map, sized by its value.
type Place = { Name: string; At: LonLat; Value: float }

/// Something that goes from one place to another, both by name.
type Route = { From: string; To: string; Value: float }

/// Maps: areas filled by a value, places sized by one and flows between them, in any projection.  Every mark is tied to the names it is about, so a country or a city lights up
/// together with the same name in any other figure, and pointing at a place lights its flows.
module Atlas =

    type T =
        { Title: string
          Regions: Region[]
          Projection: Projection
          /// a value for a region, by name: one hue for the magnitude, or two where there are values on both sides of zero
          Values: (string * float)[]
          Places: Place[]
          Flows: Route[] }

    let create (title: string) (regions: Region[]) : T =
        { Title = title; Regions = regions; Projection = Projection.equalEarth; Values = [||]; Places = [||]; Flows = [||] }

    let projection (p: Projection) (a: T) : T = { a with Projection = p }
    let values (of': seq<string * float>) (a: T) : T = { a with Values = Array.ofSeq of' }
    let places (of': seq<Place>) (a: T) : T = { a with Places = Array.ofSeq of' }
    let flows (of': seq<Route>) (a: T) : T = { a with Flows = Array.ofSeq of' }

    /// The hole as a part of its outer ring: cut in along a slit from the nearest point, wound the other way round, so that one outline fills as the area with the hole.
    let private cut (outer: Vec2[]) (hole: Vec2[]) : Vec2[] =
        let area (ring: Vec2[]) =
            let mutable sum = 0.0f
            for i in 0 .. ring.Length - 1 do
                let p = ring.[i]
                let q = ring.[(i + 1) % ring.Length]
                sum <- sum + (p.X * q.Y - q.X * p.Y)
            sum
        let inward = if area outer * area hole > 0.0f then Array.rev hole else hole
        let mutable best = 0
        for i in 1 .. outer.Length - 1 do
            if Vec2.distance outer.[i] inward.[0] < Vec2.distance outer.[best] inward.[0] then best <- i
        [| yield! outer.[0 .. best]
           yield! inward
           yield inward.[0]
           yield! outer.[best .. outer.Length - 1] |]

    /// Projected and scaled into the room, keeping the shape.
    let private fit (room: Rect) (project: LonLat -> Vec2) (points: seq<LonLat>) : LonLat -> Vec2 =
        let mutable x0 = Single.PositiveInfinity
        let mutable y0 = Single.PositiveInfinity
        let mutable x1 = Single.NegativeInfinity
        let mutable y1 = Single.NegativeInfinity
        for p in points do
            let v = project p
            x0 <- min x0 v.X
            x1 <- max x1 v.X
            y0 <- min y0 v.Y
            y1 <- max y1 v.Y
        // nothing to show, or a single spot: the middle of the room
        let w = max 1.0f (x1 - x0)
        let h = max 1.0f (y1 - y0)
        let scale = min (room.W / w) (room.H / h)
        let cx = if x0 <= x1 then (x0 + x1) * 0.5f else 0.0f
        let cy = if y0 <= y1 then (y0 + y1) * 0.5f else 0.0f
        fun p ->
            let v = project p
            Vec2.create (room.X + room.W * 0.5f + (v.X - cx) * scale) (room.Y + room.H * 0.5f + (v.Y - cy) * scale)

    let private still (at: Vec2) (n: int) : float32[] = Kit.flat (Array.create n at)

    let private middle (points: Vec2[]) : Vec2 =
        let mutable x = 0.0f
        let mutable y = 0.0f
        for p in points do
            x <- x + p.X
            y <- y + p.Y
        let n = float32 (max 1 points.Length)
        Vec2.create (x / n) (y / n)

    /// The areas and their borders.
    let private areas (th: Theme) (screen: LonLat -> Vec2) (shade: string -> Color * string) (a: T) : Mark[] =
        let out = ResizeArray<Mark>()
        let borders = ResizeArray<Mark>()
        for region in a.Regions do
            let fill, value = shade region.Name
            for i in 0 .. region.Polygons.Length - 1 do
                let rings = region.Polygons.[i] |> Array.map (Array.map screen)
                let outline = rings |> Array.skip 1 |> Array.fold cut rings.[0]
                let key = "area/" + region.Name + "/" + string i
                out.Add
                    { Kit.polygon key outline (middle rings.[0]) fill with
                        Ties = [| region.Name |]; Tip = Kit.tip region.Name a.Title value }
                for r in 0 .. rings.Length - 1 do
                    let ring = rings.[r]
                    borders.Add
                        { Mark.make (key + "/border/" + string r) LineMark (Kit.flat (Array.append ring [| ring.[0] |])) th.Background with
                            Origin = still (middle ring) (ring.Length + 1); Size = 0.7f; Ties = [| region.Name |] }
        out.AddRange borders
        out.ToArray()

    /// How a region is filled and what its card says, and the range of the values for the key below the map.
    let private scale (th: Theme) (a: T) : (string -> Color * string) * (float * float) option =
        let known = a.Values |> Array.filter (fun (n, v) -> Kit.finite v && a.Regions |> Array.exists (fun r -> r.Name = n))
        let empty = Color.lerp th.Plot th.Muted 0.25f
        if known.Length = 0 then (fun _ -> empty, (if a.Values.Length = 0 then "" else "no data")), None
        else
            let range = Kit.extent (Seq.map snd known)
            let colour = Kit.ramp th range
            (fun name ->
                match known |> Array.tryFind (fun (n, _) -> n = name) with
                | Some(_, v) -> colour v, Fmt.value v
                | None -> empty, "no data"),
            Some range

    /// The key of the colours: five steps between the lowest and the highest value.
    let private key (th: Theme) (room: Rect) (lo: float, hi: float) : Mark[] =
        let colour = Kit.ramp th (lo, hi)
        let y = room.Y + room.H - th.TextPx
        let loText = Fmt.value lo
        let start = room.X + Axes.textWidth th loText + 8.0f
        let step = 18.0f
        [| yield { Kit.label "key/lo" (Vec2.create (start - 6.0f) (y + 4.0f)) th.TextPx th.Muted loText with Align = TextAlign.Right }
           for i in 0 .. 4 do
               yield Kit.rect ("key/" + string i) (Rect.create (start + float32 i * step) y (step - 2.0f) 8.0f) (colour (lo + (hi - lo) * float i / 4.0))
           yield { Kit.label "key/hi" (Vec2.create (start + 5.0f * step + 6.0f) (y + 4.0f)) th.TextPx th.Muted (Fmt.value hi) with Align = TextAlign.Left } |]

    /// Arcs from place to place, the wider the more goes; both directions between two places bend to their own side.
    let private lanes (th: Theme) (spot: string -> Vec2 option) (flows: Route[]) : Mark[] =
        let most = flows |> Array.fold (fun m f -> max m (Kit.positive f.Value)) 0.0
        flows
        |> Array.choose (fun f ->
            match spot f.From, spot f.To with
            | Some p, Some q when Kit.positive f.Value > 0.0 ->
                let d = Vec2.create (q.X - p.X) (q.Y - p.Y)
                let bend = Vec2.create (d.Y * 0.2f) (-d.X * 0.2f)
                let along (t: float32) = Vec2.create (p.X + d.X * t + bend.X) (p.Y + d.Y * t + bend.Y)
                let width = 1.0f + 5.0f * float32 (sqrt (f.Value / most))
                let title = f.From + " → " + f.To
                Some
                    { Kit.line ("flow/" + f.From + "/" + f.To) (Kit.cubic p (along (1.0f / 3.0f)) (along (2.0f / 3.0f)) q 24) width (Color.withAlpha 0.7f (Kit.colour th 2)) with
                        Ties = [| f.From; f.To |]; Tip = Kit.tip title title (Fmt.value f.Value); Order = 1 }
            | _ -> None)

    /// The places as dots, their area their value, the largest first so that the small ones lie on top; and their names where there is room.
    let private spots (th: Theme) (room: Rect) (screen: LonLat -> Vec2) (flows: Mark[]) (places: Place[]) : Mark[] =
        let most = places |> Array.fold (fun m p -> max m (Kit.positive p.Value)) 0.0
        let largest = max 7.0f (min room.W room.H * 0.045f)
        let sized =
            places
            |> Array.map (fun p ->
                let r = if most > 0.0 then max 3.0f (largest * float32 (sqrt (Kit.positive p.Value / most))) else 4.0f
                p, screen p.At, r)
            |> Array.sortByDescending (fun (_, _, r) -> r)
        let dots =
            sized
            |> Array.map (fun (p, at, r) ->
                { Kit.dot ("place/" + p.Name) at r (Color.withAlpha 0.85f (Kit.colour th 1)) with
                    Ties = [| p.Name |]; Tip = Kit.tip p.Name p.Name (Fmt.value p.Value); Order = 2 })
        let names =
            sized
            |> Array.map (fun (p, at, r) ->
                let spot (x: float32) (y: float32) (align: TextAlign) : Kit.Spot = { At = Vec2.create x y; Align = align }
                [ spot (at.X + r + 4.0f) at.Y TextAlign.Left
                  spot (at.X - r - 4.0f) at.Y TextAlign.Right
                  spot at.X (at.Y - r - th.TextPx * 0.7f) TextAlign.Center
                  spot at.X (at.Y + r + th.TextPx * 0.7f) TextAlign.Center ],
                // the value stands with the name, where there is room for both: under a finger there is no pointer to ask
                let full = { Kit.label ("place/" + p.Name + "/label") at th.TextPx th.Text (p.Name + "  " + Fmt.value p.Value) with Ties = [| p.Name |]; Order = 2 }
                [ full; { full with Text = p.Name } ])
        let taken = sized |> Array.map (fun (_, at, r) -> Rect.create (at.X - r) (at.Y - r) (2.0f * r) (2.0f * r))
        Array.append dots (Kit.declutter room taken flows names)

    let private count (n: int) (one: string) = string n + " " + one + (if n = 1 then "" else "s")

    let private says (a: T) : string =
        let named (name: string) = a.Places |> Array.exists (fun p -> p.Name = name)
        let lost = a.Values |> Array.filter (fun (n, _) -> not (a.Regions |> Array.exists (fun r -> r.Name = n)))
        let adrift = a.Flows |> Array.filter (fun f -> not (named f.From && named f.To))
        "Map of " + count a.Regions.Length "area"
        + (if a.Places.Length = 0 then "" else ", " + count a.Places.Length "place")
        + (if a.Flows.Length = 0 then "" else ", " + count a.Flows.Length "flow")
        + (if lost.Length = 0 then "" else "; " + count lost.Length "value" + " for no area of the map")
        + (if adrift.Length = 0 then "" else "; " + count adrift.Length "flow" + " without both places")

    let figure (a: T) : Figure =
        let says = says a
        // what the legend switches: the kinds of things that are on the map, when there is more than one
        let kinds =
            [| if a.Values.Length > 0 then yield "areas", 0
               if a.Places.Length > 0 then yield "places", 1
               if a.Flows.Length > 0 then yield "flows", 2 |]
        Figure.make (fun view ->
            let th = view.Theme
            let shown (kind: string) = not (View.isHidden view kind)
            let entries = if kinds.Length < 2 then [||] else kinds |> Array.map (fun (n, i) -> n, Kit.colour th i, shown n)
            Kit.plan (Kit.head a.Title says) entries view (fun room ->
                let shade, range = scale th a
                let range = if shown "areas" then range else None
                let foot = if range.IsSome then th.TextPx * 2.0f else 0.0f
                let land' = Rect.create room.X room.Y room.W (max 1.0f (room.H - foot))
                let extent =
                    seq {
                        for r in a.Regions do
                            for polygon in r.Polygons do yield! polygon.[0]
                        for p in a.Places -> p.At }
                let screen = fit land' a.Projection.Place extent
                let spot (name: string) = a.Places |> Array.tryFind (fun p -> p.Name = name) |> Option.map (fun p -> screen p.At)
                let shade = if shown "areas" then shade else fun _ -> Color.lerp th.Plot th.Muted 0.25f, ""
                let routes = if shown "flows" then lanes th spot a.Flows else [||]
                Kit.drawing
                    [| yield! areas th screen shade a
                       match range with
                       | Some r -> yield! key th room r
                       | None -> ()
                       yield! routes
                       if shown "places" then yield! spots th land' screen routes a.Places |]))
