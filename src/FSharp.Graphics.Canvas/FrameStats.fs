namespace FSharp.Graphics.Canvas

/// What the frames that were drawn cost: a ring of the last `size` of them (milliseconds), and its median and 95th percentile.  A frame that drew nothing is not added: an idle page costs nothing.
type FrameStats(size: int) =
    let ring = Array.zeroCreate<float> size
    let mutable count = 0

    member _.Add(ms: float) : unit =
        ring.[count % size] <- ms
        count <- count + 1

    /// The median, the 95th percentile and the number of frames they are taken over (at most `size`); zeros before the first frame.
    member _.Summary() : float * float * int =
        let n = min count size
        if n = 0 then (0.0, 0.0, 0)
        else
            let sorted = Array.sub ring 0 n
            Array.sortInPlace sorted
            (sorted.[n / 2], sorted.[min (n - 1) (n * 95 / 100)], n)
