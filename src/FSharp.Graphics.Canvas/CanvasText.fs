namespace FSharp.Graphics.Canvas

open System
open System.Collections.Generic
open FSharp.Graphics.Core

/// The weight argument of `runtime/gfx.js` for a font: the CSS weight, +1000 italic, +2000 monospace.
module CanvasFace =
    let code (font: FontId) : int =
        let bold, italic, mono = Face.parts font
        (if bold then 700 else 400) + (if italic then 1000 else 0) + (if mono then 2000 else 0)

/// ITextEngine for the browser: the advance of each character comes from `measure` (the canvas's `measureText`; a test
/// brings its own), lines are broken greedily at spaces, vertical metrics follow the desktop engine's convention (line
/// height = size * LineHeight, the first baseline centres the font's natural height in the line).  A glyph id is the UTF-16
/// code unit (a surrogate pair is one character: its advance is the first unit's, the second has none); the canvas host turns
/// the glyphs of a line back into a string and draws it with `fillText`.
type CanvasTextEngine(measure: string -> float -> int -> float) =
    // advance widths per size and face: a table for ASCII + Latin-1, a dictionary by code point for everything else
    let cache = Dictionary<int, float32[]>()
    let others = Dictionary<int64, float32>()

    // one font like the desktop host; its faces come with the FontId (TextStyle.Weight is not rendered, there neither)
    let advance (size: float32) (weight: int) (text: string) (i: int) : float32 =
        let c = text.[i]
        if Char.IsLowSurrogate c && i > 0 && Char.IsHighSurrogate text.[i - 1] then 0.0f
        else
            let pair = Char.IsHighSurrogate c && i + 1 < text.Length && Char.IsLowSurrogate text.[i + 1]
            let key = int (size * 8.0f) * 4096 + weight
            let width () = float32 (measure (text.Substring(i, (if pair then 2 else 1))) (float size) weight)
            if int c < 256 then
                let table =
                    match cache.TryGetValue key with
                    | true, t -> t
                    | _ ->
                        let t = Array.create 256 (-1.0f)
                        cache.[key] <- t
                        t
                if table.[int c] < 0.0f then table.[int c] <- width ()
                table.[int c]
            else
                let code = if pair then 0x10000 + ((int c - 0xD800) <<< 10) + (int text.[i + 1] - 0xDC00) else int c
                let wide = int64 key * 0x200000L + int64 code
                match others.TryGetValue wide with
                | true, w -> w
                | _ ->
                    let w = width ()
                    others.[wide] <- w
                    w

    /// Lay out one paragraph (no '\n'); `lineBreaks` receive the index of the first character of each line.
    let layoutParagraph (text: string) (style: TextStyle) (maxWidth: float32) (yOffset: float32) (glyphs: ResizeArray<GlyphPosition>) : float32 * int =
        let size = style.SizePx
        let ls = style.LetterSpacing
        let lh = size * style.LineHeight
        let natural = size * 1.16f
        let firstBaseline = (lh - natural) * 0.5f + size * 0.93f
        let wrap = style.Wrap && maxWidth > 0.0f && maxWidth < 1.0e7f
        let n = text.Length
        let adv = Array.zeroCreate<float32> n
        let weight = CanvasFace.code style.FontId
        for i in 0 .. n - 1 do
            let w = advance size weight text i
            adv.[i] <- if w = 0.0f then 0.0f else w + ls
        // greedy line breaking: start index of every line
        let starts = ResizeArray<int>()
        starts.Add 0
        let mutable x = 0.0f
        let mutable lineStart = 0
        let mutable lastSpace = -1
        let mutable i = 0
        while i < n do
            let c = text.[i]
            if wrap && c <> ' ' && x + adv.[i] > maxWidth && i > lineStart && not (Char.IsLowSurrogate c) then
                // break after the last space of this line, otherwise inside the word
                let breakAt = if lastSpace >= lineStart then lastSpace + 1 else i
                starts.Add breakAt
                lineStart <- breakAt
                lastSpace <- -1
                x <- 0.0f
                i <- breakAt
            else
                if c = ' ' then lastSpace <- i
                x <- x + adv.[i]
                i <- i + 1
        let lines = starts.Count
        // line extents (the spaces a wrap leaves behind hang over the edge; those at the end of the paragraph count, or a caret would not move past a typed space) and glyph positions
        let lineW = Array.zeroCreate<float32> lines
        for l in 0 .. lines - 1 do
            let a = starts.[l]
            let b = if l + 1 < lines then starts.[l + 1] else n
            let mutable e = b
            while l + 1 < lines && e > a && text.[e - 1] = ' ' do e <- e - 1
            let mutable w = 0.0f
            for k in a .. e - 1 do w <- w + adv.[k]
            lineW.[l] <- w
        let mutable widest = 0.0f
        for l in 0 .. lines - 1 do
            if lineW.[l] > widest then widest <- lineW.[l]
        let boxW = if wrap && style.Align <> TextAlign.Left then maxWidth else widest
        for l in 0 .. lines - 1 do
            let a = starts.[l]
            let b = if l + 1 < lines then starts.[l + 1] else n
            let shift =
                match style.Align with
                | TextAlign.Center -> (boxW - lineW.[l]) * 0.5f
                | TextAlign.Right -> boxW - lineW.[l]
                | _ -> 0.0f
            let mutable pen = shift
            for k in a .. b - 1 do
                glyphs.Add { GlyphId = uint32 text.[k]; X = pen; Y = yOffset + firstBaseline + float32 l * lh; AdvanceX = adv.[k] }
                pen <- pen + adv.[k]
        boxW, lines

    new() = CanvasTextEngine(fun s size weight -> Gfx.measure s size weight)

    interface ITextEngine with
        member _.Layout(text, style, maxWidth) =
            let lh = style.SizePx * style.LineHeight
            let glyphs = ResizeArray<GlyphPosition>()
            let mutable y = 0.0f
            let mutable w = 0.0f
            let paragraphs = text.Split '\n'
            for p in paragraphs do
                let (pw, lines) = layoutParagraph p style maxWidth y glyphs
                if pw > w then w <- pw
                y <- y + float32 (max 1 lines) * lh
            { Glyphs = glyphs.ToArray(); Width = w; Height = y }

/// `IPictures` of the canvas: the browser loads and keeps them (`runtime/gfx.js`).
type CanvasPictures() =
    interface IPictures with
        member _.Size(source) =
            let w = Gfx.imageWidth source
            if w > 0.0 then ValueSome(struct (float32 w, float32 (Gfx.imageHeight source))) else ValueNone
        member _.Arrived = Gfx.imagesArrived ()
