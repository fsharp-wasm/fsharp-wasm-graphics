namespace FSharp.Graphics.Host

open Silk.NET.Input

/// A key with Ctrl that is an editing shortcut: a chord for the application to read (`Ctrl+C`), or a key of its own in the toolkit (`Undo`, `Redo`).
[<RequireQualifiedAccess>]
type Shortcut =
    | Chord of string
    | Named of string

/// What a key is called, and which keys are the keyboard's chords: the names that `runtime/gfx.js` gives them in a browser (the `key` of a `KeyboardEvent`), so that an application written for
/// one host is the same on the other.  Printable characters are not here: they are text (`TextInput`), made by the layout and the modifiers of the platform.
module KeyNames =

    /// The name of a key that is not text, `None` for the keys that make characters (letters, digits, punctuation) and for the keys that have no name in the toolkit.
    let name (key: Key) : string option =
        match key with
        | Key.Enter | Key.KeypadEnter -> Some "Enter"
        | Key.Escape -> Some "Escape"
        | Key.Tab -> Some "Tab"
        | Key.Backspace -> Some "Backspace"
        | Key.Delete -> Some "Delete"
        | Key.Insert -> Some "Insert"
        | Key.Up -> Some "ArrowUp"
        | Key.Down -> Some "ArrowDown"
        | Key.Left -> Some "ArrowLeft"
        | Key.Right -> Some "ArrowRight"
        | Key.Home -> Some "Home"
        | Key.End -> Some "End"
        | Key.PageUp -> Some "PageUp"
        | Key.PageDown -> Some "PageDown"
        | Key.Space -> Some " "
        | Key.ShiftLeft | Key.ShiftRight -> Some "Shift"
        | Key.ControlLeft | Key.ControlRight -> Some "Control"
        | Key.AltLeft | Key.AltRight -> Some "Alt"
        | Key.SuperLeft | Key.SuperRight -> Some "Meta"
        | k when k >= Key.F1 && k <= Key.F12 -> Some("F" + string (int k - int Key.F1 + 1))
        | _ -> None

    /// The chords of an editor: Ctrl (Cmd on macOS) with a letter of the list, a digit of the zoom, plus or minus, or a key that moves a caret or takes a word away, as `Ctrl+C`, `Ctrl+Shift+Left`.
    /// `Undo` and `Redo` are keys of their own in the toolkit (Ctrl+Z, Ctrl+Y and Ctrl+Shift+Z).  `None` when the key is no chord with Ctrl.
    let chord (key: Key) (shift: bool) : Shortcut option =
        let with' (n: string) = Some(Shortcut.Chord("Ctrl+" + (if shift then "Shift+" else "") + n))
        match key with
        | Key.Z -> Some(Shortcut.Named(if shift then "Redo" else "Undo"))
        | Key.Y -> Some(Shortcut.Named "Redo")
        | Key.A | Key.C | Key.D | Key.G | Key.K | Key.O | Key.S | Key.V | Key.X -> with' (key.ToString())
        | Key.Number0 -> with' "0"
        | Key.Number1 -> with' "1"
        | Key.Number2 -> with' "2"
        | Key.Equal | Key.KeypadAdd -> with' "Plus"
        | Key.Minus | Key.KeypadSubtract -> with' "Minus"
        | Key.Left -> with' "Left"
        | Key.Right -> with' "Right"
        | Key.Home -> with' "Home"
        | Key.End -> with' "End"
        | Key.Backspace -> with' "Backspace"
        | Key.Delete -> with' "Delete"
        | _ -> None
