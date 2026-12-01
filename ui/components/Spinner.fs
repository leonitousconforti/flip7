module public Spinner

open System

let private frames = [| "⠋"; "⠙"; "⠹"; "⠸"; "⠼"; "⠴"; "⠦"; "⠧"; "⠇"; "⠏" |]

/// Heartbeats since the clock started, which turn a spinner. The count can pass
/// what an int holds, as in a browser, where the clock counts from 1970
let public Spin () : int64 =
    Environment.TickCount64 / int64 Mvu.pollMilliseconds

/// A spinner turned some heartbeats
let public View (spin: int64) : string =
    frames[int (spin % int64 frames.Length)]
