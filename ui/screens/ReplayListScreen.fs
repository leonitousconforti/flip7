[<AutoOpen>]
module public ReplayListScreen

/// The games kept, newest first, each with who was seated at it once its first
/// instant is read, for one to be picked to replay
let public RenderGames (picker: Select.Model<string>) (games: Games.Model) : string =
    let count = List.length picker.Items
    let status =
        statusLine
            "replay: newest first"
            (if count > 0 then
                 $"game {Select.Index picker + 1}/{count}"
             else
                 "")

    let caption =
        hint (
            if count > 0 then
                "pick a game to replay"
            else
                "no games are kept yet"
        )

    let rows = picker |> Select.View width contentRows (Games.Row games)

    let footer =
        if count > 0 then
            "[↕] pick   [home/end] newest/oldest   [enter] replay   [q/esc] back"
        else
            "[q/esc] back"

    Frame status caption rows [] (keys footer)
