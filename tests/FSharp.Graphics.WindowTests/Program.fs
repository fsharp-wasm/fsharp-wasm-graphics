module FSharp.Graphics.WindowTests.Program

open Silk.NET.Input
open FSharp.Graphics.Host

let mutable passed = 0
let failures = ResizeArray<string>()
let check (name: string) (ok: bool) =
    if ok then passed <- passed + 1 else failures.Add name; printfn "  FAIL  %s" name

[<EntryPoint>]
let main _ =
    // the names that a browser gives (the `key` of a KeyboardEvent), which the toolkit and the applications read
    for (key, name) in [ Key.Enter, "Enter"; Key.KeypadEnter, "Enter"; Key.Escape, "Escape"; Key.Tab, "Tab"; Key.Backspace, "Backspace"; Key.Delete, "Delete"
                         Key.Up, "ArrowUp"; Key.Down, "ArrowDown"; Key.Left, "ArrowLeft"; Key.Right, "ArrowRight"; Key.Home, "Home"; Key.End, "End"
                         Key.PageUp, "PageUp"; Key.PageDown, "PageDown"; Key.Space, " "; Key.ShiftLeft, "Shift"; Key.ShiftRight, "Shift"; Key.ControlLeft, "Control"
                         Key.F1, "F1"; Key.F12, "F12" ] do
        check (sprintf "%A is %A" key name) (KeyNames.name key = Some name)
    // letters, digits and punctuation are text: the layout makes them, not the key
    for key in [ Key.A; Key.Z; Key.Number5; Key.Comma; Key.Semicolon; Key.Apostrophe ] do
        check (sprintf "%A is no named key" key) (KeyNames.name key = None)
    // the chords of an editor
    for (key, shift, expected) in
        [ Key.C, false, Some(Shortcut.Chord "Ctrl+C"); Key.V, false, Some(Shortcut.Chord "Ctrl+V"); Key.X, false, Some(Shortcut.Chord "Ctrl+X"); Key.A, false, Some(Shortcut.Chord "Ctrl+A")
          Key.G, true, Some(Shortcut.Chord "Ctrl+Shift+G"); Key.K, false, Some(Shortcut.Chord "Ctrl+K")
          Key.Left, false, Some(Shortcut.Chord "Ctrl+Left"); Key.Right, true, Some(Shortcut.Chord "Ctrl+Shift+Right"); Key.Backspace, false, Some(Shortcut.Chord "Ctrl+Backspace")
          Key.Equal, false, Some(Shortcut.Chord "Ctrl+Plus"); Key.Minus, false, Some(Shortcut.Chord "Ctrl+Minus"); Key.Number0, false, Some(Shortcut.Chord "Ctrl+0")
          Key.Z, false, Some(Shortcut.Named "Undo"); Key.Z, true, Some(Shortcut.Named "Redo"); Key.Y, false, Some(Shortcut.Named "Redo")
          Key.Q, false, None; Key.Enter, false, None ] do
        check (sprintf "Ctrl+%s%A is %A" (if shift then "Shift+" else "") key expected) (KeyNames.chord key shift = expected)
    if failures.Count = 0 then printfn "all %d checks passed" passed; 0
    else printfn "%d of %d checks FAILED" failures.Count (passed + failures.Count); 1
