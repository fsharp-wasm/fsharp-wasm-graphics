namespace FSharp.Graphics.Charts

/// The text of a number, for the ticks of an axis and for whatever else writes it.  It is `FSharp.Wasm.Data.Format` (core docs/number-format.md, graphics#28): the names and signatures stay as forwarding
/// definitions, so that the charts go on; what the text of a number is (half up, no minus for zero, the dash for what is not a number) is decided there, once, and a chart writes it in the style `Chart`
/// (a thin space between the thousands).
module Format =

    /// `v` with exactly `decimals` digits after the point.  NaN is a dash, infinity is `∞` and `-∞`.
    let fixedPoint (decimals: int) (v: float) : string = FSharp.Wasm.Data.Format.fixedPoint decimals v

    /// How many digits a step needs after the point to tell its multiples apart (0.25 needs two).
    let decimalsFor (step: float) : int = FSharp.Wasm.Data.Format.decimalsFor step

    /// An integer with its thousands separated by a thin space: 10 000 000.
    let grouped (v: float) : string = FSharp.Wasm.Data.Format.groupedWith FSharp.Wasm.Data.Format.Chart v

    /// A tick of a sequence with this step, abbreviated by its own size: 0, 500k, 1.5M.
    let tick (step: float) (v: float) : string = FSharp.Wasm.Data.Format.tick step v
