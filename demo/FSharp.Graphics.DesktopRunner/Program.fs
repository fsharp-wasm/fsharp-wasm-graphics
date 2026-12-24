/// Native desktop host.
///
///   dotnet run --project demo/FSharp.Graphics.DesktopRunner -- [--scene ID] [--software] [--font PATH]
///
/// Keys:  <- / ->  or  PgUp / PgDn  previous / next scene      1..9, 0   jump to scene
///        B  toggle Skia <-> software backend (same command stream, so differences are bugs)
///        F12  screenshot (software backend) -> screenshot-<scene>-<n>.png      Esc  quit
module FSharp.Graphics.DesktopRunner.Program

open System
open System.Diagnostics
open System.IO
open Silk.NET.Input
open SkiaSharp
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.Render
open FSharp.Graphics.Host
open FSharp.Graphics.Host.Skia
open FSharp.Graphics.Scenes
open FSharp.Graphics.Scenes.Kit

/// Everything that changes between frames, kept in one object so window callbacks can share it
/// (F# closures cannot capture `let mutable` locals).
type Runner(defs: SceneDef[], fonts: FontStore, startIndex: int, startSoftware: bool) =
    let text   = GlyphAuraTextEngine fonts :> ITextEngine
    let stage  = Stage(text, 1024.0f, 768.0f)
    let clock  = Stopwatch.StartNew()
    let white  = Color.rgba 255uy 255uy 255uy 255uy
    let mutable index    = ((startIndex % defs.Length) + defs.Length) % defs.Length
    let mutable started  = 0.0
    let mutable software = startSoftware
    let mutable sink     : (SKCanvas * SkiaSink) option = None
    let mutable shots    = 0
    let mutable lastErr  = ""
    let mutable bytes    = 0

    let report (r: DecodeResult) =
        match r with
        | Malformed(off, msg) ->
            let m = sprintf "malformed command stream at byte %d: %s" off msg
            if m <> lastErr then eprintfn "%s" m
            lastErr <- m
        | Decoded _ -> ()

    let frame (w: int) (h: int) =
        let ctx = { Time = float32 (clock.Elapsed.TotalMilliseconds - started)
                    Size = Vec2.create (float32 w) (float32 h)
                    Font = FontId 0UL }
        stage.Resize(float32 w, float32 h)
        let struct (buf, len) = stage.Frame(defs.[index].Build ctx)
        bytes <- len
        struct (buf, len)

    member _.Scene = defs.[index]
    member _.Software = software
    member _.Bytes = bytes

    member _.Select(i: int) =
        index <- ((i % defs.Length) + defs.Length) % defs.Length
        started <- clock.Elapsed.TotalMilliseconds

    member this.Step(d: int) = this.Select(index + d)
    member _.ToggleBackend() = software <- not software

    /// Route a pointer / key event to the scene graph.
    member _.Input(e: InputEvent) = stage.Input e |> ignore

    /// Draw one frame on `canvas` (device pixels); scene space is (w, h) logical units.
    member _.Render(canvas: SKCanvas, w: int, h: int, sx: float32, sy: float32) =
        let struct (buf, len) = frame w h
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
            | Some (c, _) when obj.ReferenceEquals(c, canvas) -> ()
            | other ->
                other |> Option.iter (fun (_, s) -> (s :> IDisposable).Dispose())
                sink <- Some (canvas, new SkiaSink(canvas, fonts, SKColors.White))
            let (_, s) = sink.Value
            report (CommandReader.run s buf len)
        canvas.Restore()

    /// Software-render the current scene to a PNG next to the executable's working dir.
    member _.Screenshot(w: int, h: int) =
        let struct (buf, len) = frame w h
        let sw = SoftwareRenderer(w, h, fonts)
        report (CommandReader.run sw buf len)
        shots <- shots + 1
        let path = sprintf "screenshot-%s-%d.png" defs.[index].Id shots
        File.WriteAllBytes(path, Png.encode w h (sw.ToRgba8 white))
        printfn "saved %s" (Path.GetFullPath path)

let rec parse (o: string option * bool * string option) (args: string list) =
    let (scene, soft, font) = o
    match args with
    | [] -> o
    | "--scene" :: s :: t -> parse (Some s, soft, font) t
    | "--software" :: t   -> parse (scene, true, font) t
    | "--font" :: f :: t  -> parse (scene, soft, Some f) t
    | x :: _ -> failwithf "unknown argument '%s'" x

/// The runner as an application of the window (`Window.run`): the scenes, and its own keys before the window makes events of them.
type RunnerApp(runner: Runner, services: DesktopServices) =
    interface IDesktopApp with
        member _.Raw(key, down) =
            // the GUI builder wants every key (typing, arrows); only quit / screenshot / paging stay global
            if not down then false
            elif runner.Scene.Id = "builder" && key <> Key.Escape && key <> Key.F12 && key <> Key.PageUp && key <> Key.PageDown then false
            else
                match key with
                | Key.Right | Key.PageDown -> runner.Step 1; true
                | Key.Left | Key.PageUp -> runner.Step(-1); true
                | Key.B -> runner.ToggleBackend(); true
                | Key.F12 -> (let s = services.Size () in runner.Screenshot(int s.X, int s.Y)); true
                | Key.Escape -> services.Close (); true
                | k when k >= Key.Number1 && k <= Key.Number9 -> runner.Select(int k - int Key.Number1); true
                | Key.Number0 -> runner.Select 9; true
                | _ -> false
        member _.Event e =
            match e with
            | DesktopEvent.Input i -> runner.Input i
            | DesktopEvent.Chord _ -> ()
        member _.Render(canvas, w, h, sx, sy) = runner.Render(canvas, w, h, sx, sy)
        member _.Title fps =
            sprintf "FSharp.Graphics | %s - %s | %s | %.0f fps | %d B/frame   [<-/-> scene, B backend, F12 shot]"
                runner.Scene.Id runner.Scene.Covers (if runner.Software then "software" else "Skia") fps runner.Bytes
        member _.Closing() = ()

[<EntryPoint>]
let main argv =
    let (sceneArg, software, fontArg) = parse (None, false, None) (List.ofArray argv)
    fontArg |> Option.iter (fun f -> Environment.SetEnvironmentVariable("FSG_FONT", f))
    let fonts = FontLocator.loadDefault ()
    let defs = Array.ofList Scenes.all
    let startIndex =
        match sceneArg with
        | Some id -> (match Array.tryFindIndex (fun (d: SceneDef) -> d.Id = id) defs with Some i -> i | None -> failwithf "unknown scene '%s'" id)
        | None -> 0
    let runner = Runner(defs, fonts, startIndex, software)
    Window.run "FSharp.Graphics" 1024 768 (fun services -> RunnerApp(runner, services) :> IDesktopApp)
