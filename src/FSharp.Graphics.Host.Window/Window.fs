namespace FSharp.Graphics.Host

open System
open System.Diagnostics
open Silk.NET.Windowing
open Silk.NET.Maths
open Silk.NET.Input
open SkiaSharp
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.Host.Skia

/// What the window tells an application besides the events of the scene graph.
[<RequireQualifiedAccess>]
type DesktopEvent =
    /// a pointer, the wheel (in the pixels of a browser: a notch of a mouse wheel is 100, as `runtime/gfx.js` sends it), a key as the toolkit names it, or text that a person typed
    | Input of InputEvent
    /// an editing chord of the keyboard (`Ctrl+C`, `Ctrl+Shift+Left`): the application reads it, as the page of a browser reads what `onChord` is sent
    | Chord of string

/// What the window gives an application when it makes it: the clipboard of the system and the size of the window in logical units.
type DesktopServices =
    { ReadClipboard: unit -> string
      WriteClipboard: string -> unit
      Size: unit -> Vec2
      /// close the window (the application is told by `Closing`)
      Close: unit -> unit }

/// An application in a native window: it draws on the canvas that the window gives it and takes the events that the window makes of the keyboard and the mouse.
type IDesktopApp =
    /// A key before it becomes an event (a runner's own shortcuts: a screenshot, paging): true when the application took it.
    abstract Raw: key: Key * down: bool -> bool
    abstract Event: DesktopEvent -> unit
    /// Draw one frame on `canvas` (device pixels); the scene's space is `w` by `h` logical units, `sx` and `sy` scale it to the device.
    abstract Render: canvas: SKCanvas * w: int * h: int * sx: float32 * sy: float32 -> unit
    /// The title of the window, told twice a second with the frames per second of the last interval.
    abstract Title: fps: float -> string
    /// The window is closing.
    abstract Closing: unit -> unit

/// Draws the command stream of a frame (what `Stage.Frame` encodes) on a canvas, by the GPU (Skia) or by the software rasteriser (the same stream, so a difference between the two is a bug), and
/// to a PNG (always by software).  A stream that cannot be decoded is said once on stderr.
type Painter(fonts: FontStore) =
    let white = Color.rgba 255uy 255uy 255uy 255uy
    let mutable sink : (SKCanvas * SkiaSink) option = None
    let mutable lastErr = ""

    let report (r: DecodeResult) =
        match r with
        | Malformed(off, msg) ->
            let m = sprintf "malformed command stream at byte %d: %s" off msg
            if m <> lastErr then eprintfn "%s" m
            lastErr <- m
        | Decoded _ -> ()

    /// Draw a frame on `canvas` (device pixels); the scene's space is `w` by `h` logical units, `sx` and `sy` scale it to the device.
    member _.Draw(canvas: SKCanvas, w: int, h: int, sx: float32, sy: float32, buf: byte[], len: int, software: bool) =
        canvas.Save() |> ignore
        canvas.Scale(sx, sy)
        if software then
            let sw = SoftwareRenderer(w, h, fonts)
            report (CommandReader.run sw buf len)
            use img = SKImage.FromPixelCopy(SKImageInfo(w, h, SKColorType.Rgba8888, SKAlphaType.Unpremul), sw.ToRgba8 white)
            canvas.DrawImage(img, 0.0f, 0.0f)
        else
            // the sink is bound to one canvas; rebuild it if the surface was recreated (resize)
            match sink with
            | Some(c, _) when obj.ReferenceEquals(c, canvas) -> ()
            | other ->
                other |> Option.iter (fun (_, s) -> (s :> IDisposable).Dispose())
                sink <- Some(canvas, new SkiaSink(canvas, fonts, SKColors.White))
            let _, s = sink.Value
            report (CommandReader.run s buf len)
        canvas.Restore()

    /// A frame as a PNG of `w` by `h` pixels, by the software rasteriser: no window and no GPU needed.
    member _.Png(w: int, h: int, buf: byte[], len: int) : byte[] =
        let sw = SoftwareRenderer(w, h, fonts)
        report (CommandReader.run sw buf len)
        Png.encode w h (sw.ToRgba8 white)

/// GPU objects that must be recreated when the framebuffer changes.
type private Gpu() =
    member val Interface: GRGlInterface = null with get, set
    member val Context: GRContext = null with get, set
    member val Target: GRBackendRenderTarget = null with get, set
    member val Surface: SKSurface = null with get, set
    member this.DisposeSurface() =
        if not (isNull this.Surface) then this.Surface.Dispose(); this.Surface <- null
        if not (isNull this.Target) then this.Target.Dispose(); this.Target <- null

/// A native window (Silk.NET, GLFW) with the GPU canvas of Skia in it.  The window layer is deliberately thin: scenes, layout, diff and the toolkit live in the libraries, so this host can
/// be replaced without touching them.
module Window =

    /// The events of a keyboard and a mouse as the application knows them: what the key `e.key` of a browser would be (`KeyNames`), text from the character callback of the platform (the layout,
    /// Shift, AltGr and dead keys are the platform's), the editing chords with Ctrl.
    let private wire (app: IDesktopApp) (input: IInputContext) : unit =
        let pos (p: Numerics.Vector2) = Vec2.create p.X p.Y
        let send (e: InputEvent) = app.Event(DesktopEvent.Input e)
        for mouse in input.Mice do
            mouse.add_MouseMove(Action<IMouse, Numerics.Vector2>(fun _ p -> send (PointerMove(pos p))))
            mouse.add_MouseDown(Action<IMouse, MouseButton>(fun m b -> send (PointerDown(pos m.Position, int b))))
            mouse.add_MouseUp(Action<IMouse, MouseButton>(fun m b -> send (PointerUp(pos m.Position, int b))))
            mouse.add_Scroll(Action<IMouse, ScrollWheel>(fun _ w -> send (Scroll(Vec2.create (w.X * 100.0f) (-w.Y * 100.0f)))))
        for kb in input.Keyboards do
            let held (a: Key) (b: Key) = kb.IsKeyPressed a || kb.IsKeyPressed b
            let ctrl () = held Key.ControlLeft Key.ControlRight || held Key.SuperLeft Key.SuperRight
            let alt () = held Key.AltLeft Key.AltRight
            let shift () = held Key.ShiftLeft Key.ShiftRight
            kb.add_KeyDown(Action<IKeyboard, Key, int>(fun _ key _ ->
                if not (app.Raw(key, true)) then
                    if ctrl () && not (alt ()) then
                        match KeyNames.chord key (shift ()) with
                        | Some(Shortcut.Chord c) -> app.Event(DesktopEvent.Chord c)
                        | Some(Shortcut.Named n) -> send (KeyDown n)
                        | None -> ()
                    else
                        match KeyNames.name key with
                        | Some n -> send (KeyDown n)
                        | None -> ()))
            kb.add_KeyUp(Action<IKeyboard, Key, int>(fun _ key _ ->
                if not (app.Raw(key, false)) && not (ctrl ()) then
                    match KeyNames.name key with
                    | Some n -> send (KeyUp n)
                    | None -> ()))
            // the space is a key (it presses a button), every other printable character is text; with Ctrl alone it is a chord and not text
            kb.add_KeyChar(Action<IKeyboard, char>(fun _ c ->
                if c <> ' ' && not (Char.IsControl c) && (not (ctrl ()) || alt ()) then send (TextInput(string c))))

    /// Open a window of `width` by `height` logical units and run `make services` in it until it is closed.  Returns the exit code of the process.
    let run (title: string) (width: int) (height: int) (make: DesktopServices -> IDesktopApp) : int =
        let mutable options = WindowOptions.Default
        options.Size <- Vector2D<int>(width, height)
        options.Title <- title
        options.VSync <- true
        options.PreferredDepthBufferBits <- 0
        options.PreferredStencilBufferBits <- 8
        let window = Window.Create(options)
        let gpu = Gpu()
        let mutable keyboard : IKeyboard option = None
        let services =
            { ReadClipboard = (fun () -> match keyboard with Some k -> k.ClipboardText | None -> "")
              WriteClipboard = (fun t -> match keyboard with Some k -> k.ClipboardText <- t | None -> ())
              Size = (fun () -> Vec2.create (float32 window.Size.X) (float32 window.Size.Y))
              Close = (fun () -> window.Close()) }
        let app = make services

        let rebuildSurface () =
            if not (isNull gpu.Context) then
                gpu.DisposeSurface()
                let fb = window.FramebufferSize
                if fb.X > 0 && fb.Y > 0 then
                    let info = GRGlFramebufferInfo(0u, 0x8058u)           // GL_RGBA8
                    gpu.Target <- new GRBackendRenderTarget(fb.X, fb.Y, 0, 8, info)
                    gpu.Surface <- SKSurface.Create(gpu.Context, gpu.Target, GRSurfaceOrigin.BottomLeft, SKColorType.Rgba8888)

        let frames = ref 0
        let titleClock = Stopwatch.StartNew()

        window.add_Load(Action(fun () ->
            let native = window.GLContext
            // Skia probes the EGL functions it can use next to GL (eglQueryString, eglGetCurrentDisplay: the extensions of EGL images) by asking for them by name.  A GLX context answers every name with
            // a function, a stub when there is none (libglvnd, which Mesa and the drivers of the distributions use), and the stub's answer is not a string: Skia read it and crashed (SIGSEGV in
            // gr_glinterface_assemble_gl_interface).  What the window needs of Skia is GL; the names of EGL are refused.
            let getProc = GRGlGetProcedureAddressDelegate(fun name ->
                let mutable ptr = IntPtr.Zero
                if not (name.StartsWith "egl") && native.TryGetProcAddress(name, &ptr) then ptr else IntPtr.Zero)
            gpu.Interface <- GRGlInterface.CreateOpenGl getProc
            if isNull gpu.Interface then eprintfn "Skia could not create a GL interface (no usable OpenGL context)."
            else gpu.Context <- GRContext.CreateGl gpu.Interface
            rebuildSurface ()
            let input = window.CreateInput()
            keyboard <- input.Keyboards |> Seq.tryHead
            wire app input))

        window.add_Resize(Action<Vector2D<int>>(fun _ -> rebuildSurface ()))
        window.add_FramebufferResize(Action<Vector2D<int>>(fun _ -> rebuildSurface ()))

        window.add_Render(Action<double>(fun _ ->
            if not (isNull gpu.Surface) then
                gpu.Context.ResetContext()
                let size = window.Size
                let fb = window.FramebufferSize
                app.Render(gpu.Surface.Canvas, size.X, size.Y, float32 fb.X / float32 size.X, float32 fb.Y / float32 size.Y)
                gpu.Surface.Canvas.Flush()
                gpu.Context.Flush()
                frames.Value <- frames.Value + 1
                if titleClock.ElapsedMilliseconds >= 500L then
                    window.Title <- app.Title(float frames.Value * 1000.0 / float titleClock.ElapsedMilliseconds)
                    frames.Value <- 0
                    titleClock.Restart()))

        window.add_Closing(Action(fun () ->
            app.Closing()
            gpu.DisposeSurface()
            if not (isNull gpu.Context) then gpu.Context.Dispose()
            if not (isNull gpu.Interface) then gpu.Interface.Dispose()))

        window.Run()
        0
