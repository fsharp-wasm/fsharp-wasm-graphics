namespace FSharp.Graphics.Core

open System.Collections.Generic

/// The pictures a scene names: an `ImageId` stands for an address (a URL or a `data:` URI), the same one for the same address.  A host that can draw asks for the address; one that cannot, draws grey.
module Pictures =
    let private ids = Dictionary<string, ImageId>()
    let private sources = List<string>()

    let id (source: string) : ImageId =
        match ids.TryGetValue source with
        | true, known -> known
        | _ ->
            let next = ImageId(uint32 sources.Count)
            sources.Add source
            ids.[source] <- next
            next

    let source (ImageId i) : string voption =
        if int i < sources.Count then ValueSome sources.[int i] else ValueNone

/// What a layout needs to know of pictures, answered by the host (a canvas: `CanvasPictures`); an application may wrap it to say which addresses are fetched at all.
type IPictures =
    /// The natural size of the picture at an address; none while it is not there (asking starts fetching it).
    abstract Size: source: string -> struct (float32 * float32) voption
    /// Grows whenever a picture has arrived, so that what was set without it is set again.
    abstract Arrived: int

module NoPictures =
    let instance : IPictures =
        { new IPictures with
            member _.Size _ = ValueNone
            member _.Arrived = 0 }
