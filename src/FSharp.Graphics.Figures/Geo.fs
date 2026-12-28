namespace FSharp.Graphics.Figures

open System
open FSharp.Math
open FSharp.Wasm.Data

/// A place on the globe, in degrees.
[<Struct>]
type LonLat = { Lon: float32; Lat: float32 }

/// A named area: its polygons, each an outer ring followed by its holes.
type Region = { Name: string; Polygons: LonLat[][][] }

/// How the globe is laid on a plane: y grows downwards, the unit is free (a figure fits what it shows into its room).  A projection of your own is one more record.
type Projection = { Name: string; Place: LonLat -> Vec2 }

module Projection =

    let private radians (degrees: float32) : float = float degrees * Math.PI / 180.0
    let private degrees (radians: float) : float32 = float32 (radians * 180.0 / Math.PI)

    /// Longitude and latitude as they are.
    let equirectangular : Projection = { Name = "equirectangular"; Place = fun p -> Vec2.create p.Lon (-p.Lat) }

    /// The one of the web maps: angles hold, areas grow towards the poles (which it cannot show: cut at 85 degrees).
    let mercator : Projection =
        { Name = "mercator"
          Place = fun p ->
            let lat = radians (max -85.05f (min 85.05f p.Lat))
            Vec2.create p.Lon (-(degrees (Math.Log(Math.Tan(Math.PI * 0.25 + lat * 0.5))))) }

    /// Areas hold (Šavrič, Patterson and Jenny, 2018): the one for values per area.
    let equalEarth : Projection =
        let a1, a2, a3, a4 = 1.340264, -0.081106, 0.000893, 0.003796
        let m = Math.Sqrt 3.0 / 2.0
        { Name = "equal earth"
          Place = fun p ->
            let t = Math.Asin(m * Math.Sin(radians p.Lat))
            let t2 = t * t
            let t6 = t2 * t2 * t2
            let x = radians p.Lon * Math.Cos t / (m * (a1 + 3.0 * a2 * t2 + t6 * (7.0 * a3 + 9.0 * a4 * t2)))
            let y = t * (a1 + a2 * t2 + t6 * (a3 + a4 * t2))
            Vec2.create (degrees x) (-(degrees y)) }

    /// The ones there are.
    let all : Projection[] = [| equalEarth; mercator; equirectangular |]

/// Areas from GeoJSON (RFC 7946) and TopoJSON.
module Geo =

    let at (lon: float32) (lat: float32) : LonLat = { Lon = lon; Lat = lat }

    let private items (v: Json option) : Json list = match v with Some(JArr l) -> l | _ -> []
    let private list (v: Json) : Json list = items (Some v)

    let private pair (v: Json) : (float * float) option =
        match v with
        | JArr(JNum x :: JNum y :: _) -> Some(x, y)
        | _ -> None

    /// The polygons of a geometry, given what a ring of it is made of.
    let private polygons (ring: Json -> LonLat[]) (kind: string) (coordinates: Json list) : LonLat[][][] =
        let polygon (rings: Json list) = rings |> List.map ring |> List.filter (fun r -> r.Length >= 3) |> Array.ofList
        match kind with
        | "Polygon" -> [| polygon coordinates |]
        | "MultiPolygon" -> coordinates |> List.map (list >> polygon) |> Array.ofList
        | _ -> [||]
        |> Array.filter (fun p -> p.Length > 0)

    let private name (i: int) (feature: Json) : string =
        match Json.field "properties" feature |> Option.bind (Json.field "name") |> Json.asString with
        | Some n -> n
        | None ->
            match Json.field "id" feature with
            | Some(JStr s) -> s
            | Some(JNum n) -> string (int n)
            | _ -> "#" + string i

    let private geojson (root: Json) : Region[] =
        let ring (v: Json) : LonLat[] =
            list v |> List.choose pair |> List.map (fun (x, y) -> at (float32 x) (float32 y)) |> Array.ofList
        let features =
            match Json.field "type" root |> Json.asString with
            | Some "FeatureCollection" -> items (Json.field "features" root)
            | _ -> [ root ]
        features
        |> List.mapi (fun i f ->
            let g = match Json.field "geometry" f with Some g -> g | None -> f
            let kind = defaultArg (Json.field "type" g |> Json.asString) ""
            { Name = name i f; Polygons = polygons ring kind (items (Json.field "coordinates" g)) })
        |> Array.ofList

    /// A topology keeps every border once, as an arc; a ring names its arcs (`~i`: arc i backwards), and quantised arcs are steps on a grid.
    let private topojson (layer: string) (root: Json) : Result<Region[], string> =
        let scale, move =
            match Json.field "transform" root with
            | Some t ->
                (match Json.field "scale" t |> items with [ JNum x; JNum y ] -> Some(x, y) | _ -> None),
                (match Json.field "translate" t |> items with [ JNum x; JNum y ] -> (x, y) | _ -> (0.0, 0.0))
            | None -> None, (0.0, 0.0)
        let arcs : LonLat[][] =
            items (Json.field "arcs" root)
            |> List.map (fun arc ->
                let steps = list arc |> List.choose pair |> Array.ofList
                match scale with
                | None -> steps |> Array.map (fun (x, y) -> at (float32 x) (float32 y))
                | Some(sx, sy) ->
                    let mutable x = 0.0
                    let mutable y = 0.0
                    steps |> Array.map (fun (dx, dy) ->
                        x <- x + dx
                        y <- y + dy
                        at (float32 (x * sx + fst move)) (float32 (y * sy + snd move))))
            |> Array.ofList
        let ring (v: Json) : LonLat[] =
            let points = ResizeArray<LonLat>()
            for index in list v do
                match index with
                | JNum n ->
                    let i = int n
                    let k = if i < 0 then -i - 1 else i
                    if k < arcs.Length then
                        let arc = if i < 0 then Array.rev arcs.[k] else arcs.[k]
                        // an arc starts where the one before it ended
                        for j in (if points.Count = 0 then 0 else 1) .. arc.Length - 1 do points.Add arc.[j]
                | _ -> ()
            points.ToArray()
        match Json.field "objects" root with
        | Some(JObj objects) ->
            match objects |> List.tryFind (fun (n, _) -> layer = "" || n = layer) with
            | Some(_, o) ->
                let geometries =
                    match Json.field "geometries" o with
                    | Some(JArr l) -> l
                    | _ -> [ o ]
                geometries
                |> List.mapi (fun i g ->
                    let kind = defaultArg (Json.field "type" g |> Json.asString) ""
                    { Name = name i g; Polygons = polygons ring kind (items (Json.field "arcs" g)) })
                |> Array.ofList
                |> Ok
            | None -> Error("the topology has no object " + layer)
        | _ -> Error "the topology has no objects"

    /// The longitudes of a ring as one walk round the globe: no step is longer than half of it.  A ring around a pole does not come back to where it began and is closed over the pole.
    let private unwrapped (ring: LonLat[]) : LonLat[] =
        let out = Array.copy ring
        for i in 1 .. out.Length - 1 do
            let mutable lon = out.[i].Lon
            while lon - out.[i - 1].Lon > 180.0f do lon <- lon - 360.0f
            while out.[i - 1].Lon - lon > 180.0f do lon <- lon + 360.0f
            out.[i] <- { out.[i] with Lon = lon }
        let first = out.[0]
        let last = out.[out.Length - 1]
        if abs (last.Lon - first.Lon) <= 180.0f then out
        else
            let pole = if Array.sumBy (fun p -> p.Lat) out < 0.0f then -90.0f else 90.0f
            Array.append out [| at last.Lon pole; at first.Lon pole |]

    /// The part of a ring on the `side` of a meridian (1: west of it, -1: east), after Sutherland and Hodgman.
    let private beside (side: float32) (meridian: float32) (ring: LonLat[]) : LonLat[] =
        let inside (p: LonLat) = (meridian - p.Lon) * side >= 0.0f
        let out = ResizeArray<LonLat>()
        for i in 0 .. ring.Length - 1 do
            let a = ring.[i]
            let b = ring.[(i + 1) % ring.Length]
            if inside a then out.Add a
            if inside a <> inside b then
                out.Add(at meridian (a.Lat + (meridian - a.Lon) / (b.Lon - a.Lon) * (b.Lat - a.Lat)))
        out.ToArray()

    let private onMap (p: LonLat) = abs p.Lon <= 180.001f

    /// A ring of the globe as the pieces a flat map shows: one that steps across the 180th meridian would otherwise draw a line round the whole world.
    let private pieces (ring: LonLat[]) : LonLat[][] =
        let walk = unwrapped ring
        if Array.forall onMap walk then [| walk |]
        else
            [| -360.0f; 0.0f; 360.0f |]
            |> Array.map (fun turn -> walk |> Array.map (fun p -> { p with Lon = p.Lon + turn }) |> beside 1.0f 180.0f |> beside -1.0f -180.0f)
            |> Array.filter (fun piece -> piece.Length >= 3)

    /// A polygon (its outer ring, then its holes) cut at the 180th meridian: each piece takes the holes that lie in it.
    let private flat (polygon: LonLat[][]) : LonLat[][][] =
        match pieces polygon.[0] with
        | [| outer |] -> [| Array.append [| outer |] (polygon |> Array.skip 1 |> Array.collect pieces) |]
        | outers ->
            let holes = polygon |> Array.skip 1 |> Array.collect pieces
            outers
            |> Array.map (fun outer ->
                let west = outer |> Array.map (fun p -> p.Lon) |> Array.min
                let east = outer |> Array.map (fun p -> p.Lon) |> Array.max
                Array.append [| outer |] (holes |> Array.filter (fun h -> h.[0].Lon >= west && h.[0].Lon <= east)))

    /// Areas of one name are one region; what has no area is left out.
    let private merged (regions: Region[]) : Region[] =
        let names = ResizeArray<string>()
        let parts = ResizeArray<ResizeArray<LonLat[][]>>()
        for r in regions do
            if r.Polygons.Length > 0 then
                let i = names.IndexOf r.Name
                if i < 0 then
                    names.Add r.Name
                    parts.Add(ResizeArray<LonLat[][]> r.Polygons)
                else parts.[i].AddRange r.Polygons
        Array.init names.Count (fun i -> { Name = names.[i]; Polygons = parts.[i].ToArray() })

    /// The regions of a GeoJSON document, or of the object `layer` of a TopoJSON topology ("": its first).  A region is named by `properties.name`, or else by `id`.
    let read (layer: string) (text: string) : Result<Region[], string> =
        Json.parse text
        |> Result.bind (fun root ->
            match Json.field "type" root |> Json.asString with
            | Some "Topology" -> topojson layer root
            | Some("FeatureCollection" | "Feature" | "Polygon" | "MultiPolygon") -> Ok(geojson root)
            | _ -> Error "neither GeoJSON nor TopoJSON")
        |> Result.map (merged >> Array.map (fun r -> { r with Polygons = Array.collect flat r.Polygons }))
