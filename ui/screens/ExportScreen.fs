[<AutoOpen>]
module public ExportScreen

open System.Text.RegularExpressions

/// The games kept, newest first, each with who was seated at it once its first
/// instant is read, for some to be picked to export as a zip. A notice, of how
/// exporting the games picked is going or how it went, and the keys that go on
/// from it, takes the place of the caption and the keys. Where the zip was
/// saved, and the games left out of it, since they could not be read, are told
/// under the list
let public RenderExports
    (picker: MultiSelect.Model<string>)
    (games: Games.Model)
    (notice: (string * string) option)
    (saved: string option)
    (unread: string list)
    : string =
    let count = List.length picker.Select.Items
    let status =
        statusLine "export: newest first" $"{picker.Picked.Count} of {count} picked"

    let rows = picker |> MultiSelect.View width contentRows (Games.Row games)

    let caption, footer =
        match notice, count with
        | Some(notice, answers), _ -> notice |> fit (width - 2) |> centered width |> styled [ Ansi.Yellow ], answers
        | None, 0 -> hint "no games are kept yet", "[q/esc] quit"
        | None, _ ->
            hint "pick the games to export as a zip",
            "[↕] move   [space] pick   [a] all   [enter] export   [q/esc] quit"

    // Broken after a folder wherever a line runs out, so that the whole of a
    // long path shows
    let savedAs =
        match saved with
        | None -> []
        | Some path ->
            Regex.Split(path, """(?<=[/\\])""")
            |> Array.fold
                (fun lines part ->
                    match lines with
                    | line :: earlier when visualLength line + visualLength part <= width - 3 -> line + part :: earlier
                    | _ -> part :: lines
                )
                [ "saved as " ]
            |> List.rev
            |> List.map (fun line -> $"   {line}" |> fit width)

    let left =
        match unread with
        | [] -> []
        | [ game ] -> [ $"   {game} could not be read and was left out" ]
        | games -> [ $"   {games.Length} games could not be read and were left out" ]

    Frame status caption rows (savedAs @ (left |> List.map (styled [ Ansi.BrightYellow ]))) (keys footer)
