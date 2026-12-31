[<AutoOpen>]
module public ContinueScreen

/// The games left unfinished, newest first, each with who was seated at it once
/// its first instant is read, for one to be picked to play on, and under them
/// where the one the picker sits on stopped. Until every game kept has been
/// looked at, an empty list says it is still looking
let public RenderUnfinished
    (picker: Select.Model<string>)
    (games: Games.Model)
    (looking: bool)
    (stopped: string list)
    : string =
    let count = List.length picker.Items

    let status =
        statusLine
            "continue: newest first"
            (if count > 0 then
                 $"game {Select.Index picker + 1}/{count}"
             else
                 "")

    let caption =
        hint (
            if count > 0 then
                "pick a game left unfinished to play on where it stopped"
            elif looking then
                "looking for games left unfinished…"
            else
                "no game is left unfinished"
        )

    let rows = picker |> Select.View width contentRows (Games.Row games)
    let bottom = stopped |> List.collect wrapped |> List.map (fun line -> $" {line}")

    let footer =
        if count > 0 then
            "[↕] pick   [home/end] newest/oldest   [enter] continue   [q/esc] back"
        else
            "[q/esc] back"

    Frame status caption rows bottom (keys footer)
