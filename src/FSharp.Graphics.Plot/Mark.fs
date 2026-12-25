namespace FSharp.Graphics.Plot

open System
open System.Collections.Generic
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene

/// What a mark is drawn as; its numbers are in `Geo`:
///   RectMark  x, y, w, h
///   ArcMark   cx, cy, inner radius, outer radius, from angle, to angle (radians)
///   DotMark   x, y, radius
///   LineMark  x0, y0, x1, y1, ...
///   BandMark  x0, top0, bottom0, x1, top1, bottom1, ...   (the area between two lines)
///   PolyMark  x0, y0, x1, y1, ...   (a closed polygon)
///   LabelMark x, y   (the text is in `Text`, centred on the point or beside it: `Align`)
type MarkKind =
    | RectMark
    | ArcMark
    | DotMark
    | LineMark
    | BandMark
    | PolyMark
    | LabelMark

/// What the card says about a mark.
type Tip = { Title: string; Name: string; Value: string }

/// One thing of a chart, as numbers: everything that can move or fade is a number, so a mark between two specs is the blend of two marks.  `Key` is its name across specs: the mark
/// with the same key in the next spec is the same mark, and moves to its new place; one with a new key grows in from `Origin`, one that is gone shrinks to it.
type Mark =
    { Key: string
      Kind: MarkKind
      Geo: float32[]
      /// What it grows from and shrinks to (as long as `Geo`, or empty: it fades in place).
      Origin: float32[]
      Fill: Color
      /// The width of a line; the size of a label's text.
      Size: float32
      Alpha: float32
      /// Its place in the data: the start of a staggered entrance.
      Order: int
      /// Marks with the same cluster (the same category, the same x) are shown together on one card; -1: none.
      Cluster: int
      Text: string
      /// Where a label's point is in its text: its middle, or its left or right end.
      Align: TextAlign
      Tip: Tip
      /// What the mark is about, as names of the data (a node, both ends of a link, a region): marks that share one light up together, within a chart and across the charts of a
      /// grid, and a selection is a set of them.  Empty: the mark stands for itself.
      Ties: string[] }

module Mark =
    let noTip : Tip = { Title = ""; Name = ""; Value = "" }

    let make (key: string) (kind: MarkKind) (geo: float32[]) (fill: Color) : Mark =
        { Key = key; Kind = kind; Geo = geo; Origin = [||]; Fill = fill; Size = 1.0f; Alpha = 1.0f; Order = 0; Cluster = -1; Text = ""; Align = TextAlign.Center; Tip = noTip; Ties = [||] }

    /// How many numbers make a point of the geometry (the unit a polyline is resampled in).
    let stride (k: MarkKind) : int =
        match k with
        | LineMark | PolyMark -> 2
        | BandMark -> 3
        | _ -> 0

    /// The geometry moved by (dx, dy): only its positions move, never a size or an angle.
    let private shift (k: MarkKind) (dx: float32) (dy: float32) (g: float32[]) : float32[] =
        let at (i: int) (v: float32) =
            match k with
            | RectMark | ArcMark | DotMark | LabelMark -> if i = 0 then v + dx elif i = 1 then v + dy else v
            | LineMark | PolyMark -> if i % 2 = 0 then v + dx else v + dy
            | BandMark -> if i % 3 = 0 then v + dx else v + dy
        Array.mapi at g

    let translate (dx: float32) (dy: float32) (m: Mark) : Mark =
        { m with Geo = shift m.Kind dx dy m.Geo; Origin = shift m.Kind dx dy m.Origin }

    /// Where the card of a mark is anchored.
    let anchor (m: Mark) : Vec2 =
        let g = m.Geo
        match m.Kind with
        | RectMark -> Vec2.create (g.[0] + g.[2] * 0.5f) g.[1]
        | ArcMark ->
            let a = (g.[4] + g.[5]) * 0.5f
            let r = (g.[2] + g.[3]) * 0.5f
            Vec2.create (g.[0] + MathF.Cos a * r) (g.[1] + MathF.Sin a * r)
        | DotMark | LabelMark -> Vec2.create g.[0] g.[1]
        | LineMark | PolyMark | BandMark -> if g.Length >= 2 then Vec2.create g.[0] g.[1] else Vec2.zero

/// What a chart is at one moment: its marks, in the order they are drawn, and the numbers its axes are drawn from (the domains).
type Keyframe = { Marks: Mark[]; Domains: float[] }

module Keyframe =
    let empty : Keyframe = { Marks = [||]; Domains = [||] }

/// Blends of numbers, colours and marks.
module Blend =
    let inline num (a: float32) (b: float32) (t: float32) : float32 = a + (b - a) * t

    /// The point `f` (0 to 1) along a run of `n` points of `stride` numbers, by linear interpolation between the neighbours.
    let private along (g: float32[]) (stride: int) (n: int) (f: float32) (k: int) : float32 =
        if n = 1 then g.[k]
        else
            let at = f * float32 (n - 1)
            let i = min (n - 2) (int at)
            let u = at - float32 i
            num g.[i * stride + k] g.[(i + 1) * stride + k] u

    /// A run of points made to have `m` points: the same shape, resampled.
    let resample (g: float32[]) (stride: int) (m: int) : float32[] =
        let n = g.Length / stride
        if n = m || n = 0 then g
        else Array.init (m * stride) (fun j -> along g stride n (if m = 1 then 0.0f else float32 (j / stride) / float32 (m - 1)) (j % stride))

    /// The blend of two geometries: of the same length number by number, otherwise as two runs of points resampled to the longer one.
    let geo (stride: int) (a: float32[]) (b: float32[]) (t: float32) : float32[] =
        if a.Length = b.Length then Array.init a.Length (fun i -> num a.[i] b.[i] t)
        elif stride = 0 || a.Length = 0 || b.Length = 0 then (if t < 0.5f then a else b)
        else
            let m = max (a.Length / stride) (b.Length / stride)
            let ra = resample a stride m
            let rb = resample b stride m
            Array.init ra.Length (fun i -> num ra.[i] rb.[i] t)

    let mark (a: Mark) (b: Mark) (t: float32) : Mark =
        { b with
            Geo = geo (Mark.stride b.Kind) a.Geo b.Geo t
            Fill = Color.lerp a.Fill b.Fill t
            Size = num a.Size b.Size t
            Alpha = num a.Alpha b.Alpha t }

/// One mark of a change: what it was (`A`) and what it becomes (`B`).  A new mark has its origin as `A` (and no alpha), a gone one has it as `B` and is removed when it has arrived.
[<Struct>]
type Pair = { A: Mark; B: Mark; Gone: bool }

/// A chart moving from one keyframe to another: pure, so the same (tween, time) always gives the same keyframe and a test can drive the clock.
type Tween =
    { Pairs: Pair[]
      From: float[]
      To: float[]
      /// The clock when it started (milliseconds).
      Start: float32
      Transition: Transition
      Stagger: float32
      Final: Keyframe }

module Tween =
    /// At rest on a keyframe.
    let still (k: Keyframe) : Tween =
        { Pairs = [||]; From = k.Domains; To = k.Domains; Start = 0.0f; Transition = Transition.linear 0; Stagger = 0.0f; Final = k }

    let private hidden (m: Mark) : Mark =
        { m with Geo = (if m.Origin.Length = m.Geo.Length then m.Origin else m.Geo); Alpha = 0.0f }

    /// The change from `shown` to `next`: the marks are joined by key.  Marks that have gone come first (they are drawn under the others).
    let retarget (shown: Keyframe) (next: Keyframe) (now: float32) (motion: Motion) : Tween =
        let index = Dictionary<string, int>()
        for i in 0 .. next.Marks.Length - 1 do index.[next.Marks.[i].Key] <- i
        let before = Dictionary<string, int>()
        for i in 0 .. shown.Marks.Length - 1 do before.[shown.Marks.[i].Key] <- i
        let pairs = ResizeArray<Pair>()
        for a in shown.Marks do
            if not (index.ContainsKey a.Key) then pairs.Add { A = a; B = hidden a; Gone = true }
        for b in next.Marks do
            match before.TryGetValue b.Key with
            | true, i when shown.Marks.[i].Kind = b.Kind -> pairs.Add { A = shown.Marks.[i]; B = b; Gone = false }
            | _ -> pairs.Add { A = hidden b; B = b; Gone = false }
        { Pairs = pairs.ToArray(); From = shown.Domains; To = next.Domains; Start = now; Transition = motion.Transition; Stagger = motion.Stagger; Final = next }

    let private order (p: Pair) : int = if p.Gone then p.A.Order else p.B.Order

    /// The progress of the mark of this order, `elapsed` milliseconds after the start.
    let private progress (tw: Tween) (elapsed: float32) (order: int) : float32 =
        if tw.Transition.DurationMs <= 0.0f then 1.0f
        else Timeline.progress { tw.Transition with DelayMs = tw.Transition.DelayMs + tw.Stagger * float32 order } elapsed

    /// When it has arrived, in milliseconds after its start.
    let duration (tw: Tween) : float32 =
        let mutable last = 0
        for p in tw.Pairs do last <- max last (order p)
        tw.Transition.DelayMs + tw.Transition.DurationMs + tw.Stagger * float32 last

    let isDone (tw: Tween) (now: float32) : bool = tw.Pairs.Length = 0 || now - tw.Start >= duration tw

    /// What is shown `now`.
    let at (tw: Tween) (now: float32) : Keyframe =
        if isDone tw now then tw.Final
        else
            let elapsed = now - tw.Start
            let marks = ResizeArray<Mark>(tw.Pairs.Length)
            for p in tw.Pairs do
                let t = progress tw elapsed (order p)
                if p.Gone && t >= 1.0f then ()
                else marks.Add(if t >= 1.0f && not p.Gone then p.B else Blend.mark p.A p.B t)
            let t0 = progress tw elapsed 0
            { Marks = marks.ToArray()
              // in doubles: a time axis counts seconds since 1970, which a float32 resolves to minutes
              Domains = (if tw.From.Length = tw.To.Length then Array.init tw.To.Length (fun i -> tw.From.[i] + (tw.To.[i] - tw.From.[i]) * float t0) else tw.To) }
