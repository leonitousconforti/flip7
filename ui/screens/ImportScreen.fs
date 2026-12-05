[<AutoOpen>]
module public ImportScreen

/// The files at hand, newest first, for a zip of games to be picked to import
/// from. A notice, of a file being opened or what went wrong opening it, and
/// the keys that go on from it, takes the place of the caption and the keys
let public RenderUploads (uploads: Select.Model<string>) (notice: (string * string) option) : string =
    let status = statusLine "import: zips at hand, newest first" ""

    let rows = uploads |> Select.View width contentRows System.IO.Path.GetFileName

    let caption, footer =
        match notice, uploads.Items with
        | Some(notice, answers), _ -> notice |> fit (width - 2) |> centered width |> styled [ Ansi.Yellow ], answers
        | None, [] -> hint "no zips of games are at hand, such as one export saved in your downloads", "[q/esc] quit"
        | None, _ -> hint "pick a zip of games to import from", "[↕] move   [enter] open   [q/esc] quit"

    Frame status caption rows [] (keys footer)

/// The games of a zip, newest first, each with what it is to the games kept
/// here once they are compared, and who was seated at it, for some to be
/// picked to import, with what importing the game the picker sits on would do
/// under the list. While the games are compared, a spinner turns in the
/// caption, and a notice, of how importing them is going or how it went, and
/// the keys that go on from it, takes the place of the caption and the keys
let public RenderImports
    (zip: string)
    (picker: MultiSelect.Model<string>)
    (games: Games.Model)
    (kind: string -> string)
    (comparing: int64 option)
    (notice: (string * string) option)
    (detail: string)
    : string =
    let count = List.length picker.Select.Items
    let status = statusLine $"import: {zip}" $"{picker.Picked.Count} of {count} picked"

    let row = Games.Row games

    let rows =
        picker
        |> MultiSelect.View width contentRows (fun game -> $"{padRight 11 (kind game)}{row game}")

    let caption, footer =
        match notice, comparing with
        | Some(notice, answers), _ -> notice |> fit (width - 2) |> centered width |> styled [ Ansi.Yellow ], answers
        | None, Some spin ->
            $"{Spinner.View spin} comparing them with the games kept here"
            |> centered width
            |> styled [ Ansi.Dim; Ansi.Cyan ],
            "[↕] move   [space] pick   [a] all   [q/esc] back"
        | None, None ->
            hint "pick the games to import", "[↕] move   [space] pick   [a] all   [enter] import   [q/esc] back"

    Frame status caption rows [ $"   {detail}" |> fit width ] (keys footer)
