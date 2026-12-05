module public Export

open System
open System.Collections.Concurrent
open System.IO
open System.IO.Compression

open FSharp.Control

open Flip7

// How far exporting the games picked has got
type private Exporting =
    // Zipping them up and handing the zip over: turning this on is what
    // requests it
    | Zipping of games: string list
    // Where to find the zip, and the games left out of it, since they could not
    // be read, shown until the next key
    | Exported of games: string list * where: string * unread: string list
    // Why no zip was handed over, shown until the next key
    | Failed of games: string list * problem: string

type private Model = {
    // The games the host keeps, newest first, with who was seated at each
    Games: Games.Model
    // The games picked to export and the one the picker sits on
    Picker: MultiSelect.Model<string>
    // How far exporting them has got, while it has a say over the keys
    Exporting: Exporting option
    Quit: bool
}

type private Msg =
    | Pressed of ConsoleKey
    | Listed of Games.Msg
    | Zipped of games: string list * outcome: Result<string * string list, string>
    | Tick

type private Effect =
    | Listing of Games.Effect
    | ExportGames of games: string list

// Nothing in flight and nothing listed; the first heartbeat requests the
// listing
let private init: Model = {
    Games = Games.Empty
    Picker = MultiSelect.Make []
    Exporting = None
    Quit = false
}

let private pressed (key: ConsoleKey) (model: Model) : Model =
    match key with
    | ConsoleKey.Q
    | ConsoleKey.Escape -> { model with Quit = true }
    // With nothing picked, the game the picker sits on is exported alone.
    // Either way the zip holds the games in the order they were played
    | ConsoleKey.Enter ->
        match MultiSelect.Picks model.Picker with
        | [] -> model
        | picked -> { model with Exporting = Some(Zipping(List.rev picked)) }
    | key -> {
        model with
            Picker = MultiSelect.Key contentRows key model.Picker
      }

let private update (msg: Msg) (model: Model) : Model =
    match msg with
    | Tick -> { model with Games = Games.Refresh model.Games }

    | Listed msg ->
        let games = Games.Update msg model.Games

        {
            model with
                Games = games
                Picker = MultiSelect.Relist games.Names model.Picker
        }

    | Zipped(games, Ok(where, unread)) -> {
        model with
            Exporting = Some(Exported(games, where, unread))
      }
    | Zipped(games, Error problem) -> { model with Exporting = Some(Failed(games, problem)) }

    // No key does anything while the games are exported, and once they are,
    // the next key goes back to the list
    | Pressed key ->
        match model.Exporting with
        | Some(Zipping _) -> model
        | Some _ -> { model with Exporting = None }
        | None -> pressed key model

let private effects (before: Model) (after: Model) : Effect list = [
    yield! Games.Effects before.Games after.Games |> List.map Listing

    match after.Exporting with
    | Some(Zipping games) when before.Exporting <> after.Exporting -> ExportGames games
    | _ -> ()
]

// The spinner turns while the games are exported
let private viewKey (model: Model) =
    match model.Exporting with
    | Some(Zipping _) -> model, Spinner.Spin()
    | _ -> model, 0L

let private view (model: Model) : string =
    // One game is named, more are counted
    let named (games: string list) =
        match games with
        | [ game ] -> game
        | games -> $"{games.Length} games"

    let notice, saved, unread =
        match model.Exporting with
        | Some(Zipping games) -> Some($"{Spinner.View(Spinner.Spin())} exporting {named games}", ""), None, []
        | Some(Exported(games, where, unread)) ->
            let exported = games |> List.filter (fun game -> not (List.contains game unread))
            Some($"exported {named exported}", "[any key] go on"), Some where, unread
        | Some(Failed(games, problem)) ->
            Some($"{named games} could not be exported: {problem}", "[any key] go on"), None, []
        | None -> None, None, []

    match model.Games.Listed with
    | None -> ""
    | Some _ -> RenderExports model.Picker model.Games notice saved unread

// Each file of each instant of a game, read whole, by its path in a zip: under
// the game's name and the instant's index, as the terminal keeps the game on
// disk, in order of the index and then the file's name. Each instant is read
// through the host and written back out as WriteInstantAsync writes it, so an
// instant that cannot be read raises its error
let private filesOf (host: Mvu.Host) (game: string) : Async<(string * string) list> = async {
    let files = ConcurrentBag<int * string * string>()

    do!
        Persistence.ReadTimeline(host.Persistence.Read game)
        |> Persistence.WriteTimelineLazy(fun index file text -> async { files.Add((index, file.Name, text)) })
        |> AsyncSeq.iter ignore

    return
        files
        |> Seq.sortBy (fun (index, name, _) -> index, name)
        |> Seq.map (fun (index, name, text) -> $"{game}/{index}/{name}", text)
        |> List.ofSeq
}

// A zip of the games, each read whole, a few at a time, and kept in it as the
// terminal keeps it on disk, so that it unzips into a directory of games.
// Answers the zip and the games left out of it: those with an instant that
// cannot be read, or with none kept
let private zipped (host: Mvu.Host) (games: string list) : Async<byte array * string list> = async {
    let! read =
        Async.Parallel(
            games
            |> List.map (fun game -> async {
                try
                    let! files = filesOf host game
                    return game, files
                with _ ->
                    return game, []
            }),
            maxDegreeOfParallelism = Environment.ProcessorCount
        )

    use stream = new MemoryStream()

    do
        use zip = new ZipArchive(stream, ZipArchiveMode.Create, true)

        for _, files in read do
            for path, text in files do
                use entry = new StreamWriter(zip.CreateEntry(path).Open())
                entry.Write text

    let unread =
        read |> Array.filter (snd >> List.isEmpty) |> Array.map fst |> List.ofArray

    return stream.ToArray(), unread
}

/// Lists the games a host keeps, newest first, with who was seated at each, to
/// pick some and export them as a zip that the host hands over as a download:
/// space picks a game, a picks them all, and enter exports those picked, or the
/// game the picker sits on when none are. The zip keeps each game as the
/// terminal keeps it on disk, so it unzips into a directory of games to replay,
/// run inference on or delete. A game that cannot be read is left out of it
let public Run (host: Mvu.Host) : Async<unit> =
    // The zip is named for when it was made, as a game is
    let execute (dispatch: Msg -> unit) (effect: Effect) : unit =
        match effect with
        | Listing effect -> Games.Execute host (Listed >> dispatch) effect
        | ExportGames games ->
            async {
                try
                    match! zipped host games with
                    | _, unread when unread.Length = games.Length ->
                        let problem =
                            if games.Length = 1 then
                                "it could not be read"
                            else
                                "none of them could be read"

                        dispatch (Zipped(games, Error problem))
                    | zip, unread ->
                        let! where = host.Files.Download $"flip7-games-{Mvu.Host.NameNow()}.zip" zip
                        dispatch (Zipped(games, Ok(where, unread)))
                with error ->
                    dispatch (Zipped(games, Error error.Message))
            }
            |> Async.Start

    Mvu.run host {
        Init = init
        Update = update
        Effects = effects
        Execute = execute
        Subscribe = ignore
        ViewKey = viewKey
        View = view
        Quit = fun model -> model.Quit
        Key = fun key -> Pressed key.Key
        Tick = Tick
    }
    |> Async.Ignore
