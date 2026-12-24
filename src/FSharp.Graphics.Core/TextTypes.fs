namespace FSharp.Graphics.Core

open FSharp.Math

/// Font weight
type FontWeight =
    | Thin | ExtraLight | Light | Regular | Medium
    | SemiBold | Bold | ExtraBold | Black

/// Text alignment
[<RequireQualifiedAccess>]
type TextAlign = Left | Center | Right | Justify

/// Text overflow handling
[<RequireQualifiedAccess>]
type TextOverflow = Clip | Ellipsis | Visible

/// Text style configuration
type TextStyle = {
    FontId       : FontId
    SizePx       : float32
    Color        : Color
    Weight       : FontWeight
    Align        : TextAlign
    Wrap         : bool
    Overflow     : TextOverflow
    LetterSpacing: float32
    LineHeight   : float32
}

/// A face of the default font beside the regular one.  It travels as a `FontId` of a range of its own, so a host with one font draws the regular face, and no font that a program registers is
/// taken for a face.
module Face =
    [<Literal>]
    let private Range = 0xFACE00000000UL
    [<Literal>]
    let private Mask = 0xFFFFFFFF0000UL

    let make (bold: bool) (italic: bool) (mono: bool) : FontId =
        let flags = (if bold then 1UL else 0UL) + (if italic then 2UL else 0UL) + (if mono then 4UL else 0UL)
        FontId(if flags = 0UL then 0UL else Range + flags)

    /// (bold, italic, monospace); none of them for a font that is no face.
    let parts (FontId id) : bool * bool * bool =
        if id &&& Mask = Range then id &&& 1UL <> 0UL, id &&& 2UL <> 0UL, id &&& 4UL <> 0UL
        else false, false, false

module TextStyle =
    let defaultStyle fontId =
        { FontId = fontId; SizePx = 16.0f; Color = Color.Black; Weight = Regular
          Align = TextAlign.Left; Wrap = true; Overflow = TextOverflow.Clip; LetterSpacing = 0.0f; LineHeight = 1.2f }

/// Positioned glyph for text rendering
[<Struct>]
type GlyphPosition = {
    GlyphId  : uint32
    X        : float32
    Y        : float32
    AdvanceX : float32
}

/// Result of laying out one text run. Glyph (X, Y) = pen position on the baseline,
/// relative to the top-left of the text box.
type TextLayout = {
    Glyphs : GlyphPosition array
    Width  : float32
    Height : float32
}

/// Host-provided text services. Injected (not referenced) so the core stays BCL-minimal and
/// WASM-clean: desktop plugs in GlyphAura, the browser host may plug in its own shaper.
type ITextEngine =
    /// Lay out `text`, wrapping at `maxWidth` (<= 0 or infinity = unbounded).
    abstract Layout : text: string * style: TextStyle * maxWidth: float32 -> TextLayout

module TextEngine =
    /// Font-less fallback: deterministic fixed-pitch estimate, emits no glyphs.
    let approximate : ITextEngine =
        { new ITextEngine with
            member _.Layout(text, style, _maxWidth) =
                { Glyphs = [||]
                  Width  = float32 text.Length * style.SizePx * 0.55f
                  Height = style.SizePx * style.LineHeight } }
