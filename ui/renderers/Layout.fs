[<AutoOpen>]
module public Layout

// How many columns every screen is wide
let internal width = 80

// How many players a table seats, each on three lines of a screen
let internal playerSlots = 5

/// The left and right ends of a status row, justified to the full width.
let internal statusLine (left: string) (right: string) : string =
    let leftWidth = visualLength left
    let rightWidth = visualLength right
    let middle = String.replicate (max 0 (width - leftWidth - rightWidth)) " "
    left + middle + right

let public Frame (status: string) (caption: string) (content: string list) (bottom: string) (footer: string) : string =
    let rule = String.replicate width "─"

    [ rule; status; caption; rule ]
    @ content
    @ List.replicate (max 0 (playerSlots - List.length content) * 3) ""
    @ [ rule; bottom; footer ]
    |> String.concat "\n"

/// How many lines a screen keeps for what it lists: as many as the player rows
/// take
let public contentRows = playerSlots * 3

// Text broken at spaces into lines as wide as the screen, less a margin
let internal wrapped (text: string) : string list =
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

// Lines cut or padded to the lines a screen keeps for what it lists
let internal filled (lines: string list) : string list =
    let lines = List.truncate contentRows lines
    lines @ List.replicate (contentRows - List.length lines) ""

let internal keys (text: string) : string =
    text |> centered width |> styled [ Ansi.Dim; Ansi.Cyan ]

let internal hint (text: string) : string =
    text |> centered width |> styled [ Ansi.Dim ]
