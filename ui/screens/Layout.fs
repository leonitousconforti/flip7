[<AutoOpen>]
module public Layout

open Flip7

// How many columns every screen is wide
let internal width = 80

// How many players a table seats, each on three lines of a screen
let internal playerSlots = 5

/// How many lines a screen keeps for what it lists: as many as the player rows
/// take
let public contentRows = playerSlots * 3

// The line drawn across a screen between its parts
let internal rule = String.replicate width "─"

/// The left and right ends of a status row, justified to the full width.
let internal statusLine (left: string) (right: string) : string =
    let leftWidth = visualLength left
    let rightWidth = visualLength right
    let middle = String.replicate (max 0 (width - leftWidth - rightWidth)) " "
    left + middle + right

// Lines cut or padded to some number of lines
let internal filled (rows: int) (lines: string list) : string list =
    let lines = List.truncate rows lines
    lines @ List.replicate (rows - List.length lines) ""

/// A screen: its status and caption between rules, the lines it shows, cut or
/// padded to the lines a screen keeps for them, then under a rule three lines
/// more, cut or padded to three, and its keys
let public Frame
    (status: string)
    (caption: string)
    (content: string list)
    (bottom: string list)
    (footer: string)
    : string =
    [ rule; status; caption; rule ]
    @ filled contentRows content
    @ [ rule ]
    @ filled 3 bottom
    @ [ footer ]
    |> String.concat "\n"

/// Text broken at spaces into lines as wide as the screen, less a margin
let public wrapped (text: string) : string list =
    text.Split ' '
    |> Array.fold
        (fun (lines: string list) word ->
            match lines with
            | last :: earlier when visualLength last + 1 + visualLength word <= width - 2 ->
                $"{last} {word}" :: earlier
            | _ -> word :: lines
        )
        []
    |> List.rev

let internal keys (text: string) : string =
    text |> centered width |> styled [ Ansi.Dim; Ansi.Cyan ]

let internal hint (text: string) : string =
    text |> centered width |> styled [ Ansi.Dim ]

// What happened at an instant, as the caption under the status, in the style
// of the kind of event it was
let internal eventCaption (event: Event) : string =
    let style =
        match event with
        | Busted _ -> [ Ansi.BrightRed ]
        | Flip7Achieved _ -> [ Ansi.BrightMagenta ]
        | RoundEnded _ -> [ Ansi.BrightYellow ]
        | Froze _ -> [ Ansi.BrightCyan ]
        | _ -> []

    string event |> centered width |> styled style
