[<AutoOpen>]
module public DeleteScreen

/// The games kept, newest first, each with who was seated at it once its first
/// instant is read, for some to be picked to delete. A prompt, a question about
/// the games picked or what came of deleting them, and the keys that answer
/// it, takes the place of the caption and the keys
let public RenderDeletions
    (picker: MultiSelect.Model<string>)
    (games: Games.Model)
    (prompt: (string * string) option)
    : string =
    let count = List.length picker.Select.Items
    let status =
        statusLine "delete: newest first" $"{picker.Picked.Count} of {count} picked"

    let rows = picker |> MultiSelect.View width contentRows (Games.Row games)

    let caption, footer =
        match prompt, count with
        | Some(question, answers), _ -> question |> fit (width - 2) |> centered width |> styled [ Ansi.Yellow ], answers
        | None, 0 -> hint "no games are kept yet", "[q/esc] quit"
        | None, _ ->
            hint "pick the games to delete for good",
            "[↕] move   [space] pick   [a] all   [enter] delete   [q/esc] quit"

    Frame status caption rows [] (keys footer)
