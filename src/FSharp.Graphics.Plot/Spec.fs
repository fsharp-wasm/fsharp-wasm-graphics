namespace FSharp.Graphics.Plot

open FSharp.Math
open FSharp.Graphics.Scene

/// What a series draws.
type ChartKind =
    // cartesian
    | LineChart
    | AreaChart
    | BarChart
    | ScatterChart
    | BubbleChart
    | WaterfallChart
    // circular
    | PieChart
    | DonutChart
    | PolarChart
    | RadarChart
    | GaugeChart
    // others
    | FunnelChart
    | TreemapChart

/// How the points of a line or an area are joined.
type Curve =
    | Straight
    /// A monotone cubic (Fritsch and Carlson): it does not overshoot the data, so a line never dips below a value that never did.
    | Smooth
    /// Level, then up: the value holds until the next sample.
    | Stepped

/// How bars and areas that share a category are put together.
type Stacking =
    /// Side by side (bars) or one over the other (areas), each from zero.
    | Grouped
    | Stacked
    /// Stacked, each category scaled to 100.
    | Percent

type AxisScale =
    | LinearScale
    | LogScale
    /// Values are seconds since 1970-01-01 UTC.
    | TimeScale

type LegendAt =
    | NoLegend
    | LegendTop
    | LegendBottom
    | LegendRight

/// One series.  `Ys` are the values; a category chart reads them against `Spec.Categories`, a chart with numeric x reads them against `Xs`.
type Series =
    { Name: string
      Kind: ChartKind
      Xs: float[]
      Ys: float[]
      /// The third number of a point: the area of a bubble.
      Sizes: float[]
      /// None: the next colour of the palette.
      Color: Color option
      Curve: Curve
      /// Drawn against the secondary value axis (at the right).
      OnSecondary: bool
      /// Bars of the same group are stacked when the chart is stacked; groups stand side by side.
      Group: string
      /// The width of a line in pixels.
      Width: float32
      /// A waterfall: which bars show the total so far instead of a change.
      Totals: bool[]
      /// The value on its mark.
      Labels: bool }

type AxisSpec =
    { Title: string
      Scale: AxisScale
      Min: float option
      Max: float option
      /// The text of a tick, from the step of the ticks and the value; None: the number as it is.
      Format: (float -> float -> string) option
      Grid: bool
      /// The axis reaches zero even if the data does not (bars and areas always do).
      IncludeZero: bool
      /// A category axis: whether its names are a sequence (where they do not fit: level, one in several) or names that are all wanted (slanted).  None: the names
      /// say it, periods and numbers being a sequence (`Axis.sequence`).
      Sequence: bool option }

/// Things that stand in the plot and are not data.
type Annotation =
    | HLine of value: float * label: string * color: Color
    | VLine of value: float * label: string * color: Color
    /// A band across the value axis.
    | YBand of lo: float * hi: float * color: Color

type Style =
    { /// Bars, slices and areas shade from the colour to a lighter one.
      Gradient: bool
      /// The corner radius of a bar, in pixels.
      Corner: float32
      /// A soft light around lines and dots.
      Glow: bool
      /// The space between the bars of a category, as a fraction of its width.
      Gap: float32 }

/// How a chart moves when its spec changes: marks that are in both specs slide, new ones grow in from their origin, gone ones shrink away.
type Motion =
    { Transition: Transition
      /// Each mark starts this much later than the one before it (milliseconds), in the order of the data.
      Stagger: float32 }

type Spec =
    { Title: string
      Subtitle: string
      Categories: string[]
      Series: Series[]
      X: AxisSpec
      Y: AxisSpec
      Y2: AxisSpec
      Stacking: Stacking
      /// Bars lie down: the categories run down the left, the values across.
      Horizontal: bool
      Legend: LegendAt
      /// The share of a donut's radius that is empty.
      Hole: float32
      /// Where a pie or a gauge starts and how far it goes, in degrees (0 is at three o'clock, angles grow clockwise).
      Start: float32
      Sweep: float32
      Annotations: Annotation[]
      Style: Style
      Motion: Motion }

module Series =
    let make (kind: ChartKind) (name: string) (ys: float[]) : Series =
        { Name = name; Kind = kind; Xs = [||]; Ys = ys; Sizes = [||]; Color = None; Curve = Straight; OnSecondary = false
          Group = ""; Width = 2.5f; Totals = [||]; Labels = false }

module AxisSpec =
    let none : AxisSpec = { Title = ""; Scale = LinearScale; Min = None; Max = None; Format = None; Grid = true; IncludeZero = false; Sequence = None }

module Style =
    let standard : Style = { Gradient = true; Corner = 4.0f; Glow = false; Gap = 0.28f }

module Motion =
    let standard : Motion = { Transition = Transition.easeOut 700; Stagger = 35.0f }
    let none : Motion = { Transition = Transition.linear 0; Stagger = 0.0f }

module Spec =
    let empty : Spec =
        { Title = ""; Subtitle = ""; Categories = [||]; Series = [||]
          X = AxisSpec.none; Y = AxisSpec.none; Y2 = { AxisSpec.none with Grid = false }
          Stacking = Grouped; Horizontal = false; Legend = LegendBottom; Hole = 0.62f
          Start = -90.0f; Sweep = 360.0f; Annotations = [||]; Style = Style.standard; Motion = Motion.standard }
