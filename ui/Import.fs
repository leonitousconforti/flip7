module public Import

open System
open System.Globalization
open System.IO
open System.IO.Compression

open FSharp.Control

open Flip7

// A count of something, as in "1 game" or "2 games"
let private countOf (count: int) (thing: string) : string =
    if count = 1 then $"1 {thing}" else $"{count} {thing}s"

// One game is named, more are counted
let private named (games: string list) : string =
    match games with
    | [ game ] -> game
    | games -> countOf games.Length "game"

// A zip of games as export makes them, opened: the text of each file of each
// instant of each game in it, by the game's name, the instant's index and the
// file's name, under whatever folders hold the game. A zip is anyone's to make,
// so only games named for when they started and files named as
// Persistence.InstantFile names them are read, anything else is passed over,
// and a file too big to be a game's is an error. An entry never inflates past
// the size it declares, which is what is checked
module private Zip =

    type Zip = {
        // The games in it, in the order they were played
        Games: string list
        Files: Map<string * int * string, string>
    }

    // The largest file of a game read, far larger than any is
    let private largest = 64 * 1024

    // The most read out of a zip in all
    let private most = 256L * 1024L * 1024L

    // The names Persistence.InstantFile gives the files an instant is kept in,
    // for more players than any table seats
    let private files: Set<string> =
        [
            Persistence.InstantFile.Event
            Persistence.InstantFile.Deck
            Persistence.InstantFile.Discards
            yield! List.init 100 (uint >> Persistence.InstantFile.Player)
        ]
        |> List.map _.Name
        |> Set.ofList

    // Whether a name is a game's: when it started, written as a game's name is
    let private isGame (name: string) : bool =
        fst (DateTime.TryParseExact(name, Mvu.Host.NameFormat, CultureInfo.CurrentCulture, DateTimeStyles.None))

    // The index an instant's folder is named for, if it is named for one
    let private indexOf (name: string) : int option =
        match Int32.TryParse(name, NumberStyles.None, CultureInfo.InvariantCulture) with
        | true, index when string index = name -> Some index
        | _ -> None

    /// Opens a zip, reading the files of the games in it. One that holds no
    /// game is an error
    let Open (bytes: byte array) : Zip =
        use zip = new ZipArchive(new MemoryStream(bytes), ZipArchiveMode.Read)
        let mutable total = 0L
        let mutable kept = Map.empty

        for entry in zip.Entries do
            let path =
                entry.FullName.Split([| '/'; '\\' |], StringSplitOptions.RemoveEmptyEntries)
                |> List.ofArray
                |> List.rev

            match path with
            | file :: index :: game :: _ when files.Contains file && isGame game ->
                match indexOf index with
                | Some index ->
                    total <- total + entry.Length

                    if entry.Length > int64 largest then
                        InvalidDataException $"{entry.FullName} is too big to be a file of a game"
                        |> raise
                    elif total > most then
                        InvalidDataException "it holds more than games could" |> raise

                    use reader = new StreamReader(entry.Open())
                    kept <- Map.add (game, index, file) (reader.ReadToEnd()) kept
                | None -> ()
            | _ -> ()

        let games =
            kept
            |> Map.keys
            |> Seq.map (fun (game, _, _) -> game)
            |> Seq.distinct
            |> List.ofSeq

        if games.IsEmpty then
            InvalidDataException "it holds no games" |> raise

        { Games = games; Files = kept }

    /// Reads a file of the instant at an index of a game in a zip, or None when
    /// the zip holds none
    let Read (zip: Zip) (game: string) (index: int) : Persistence.InstantFileReader =
        fun file -> async { return Map.tryFind (game, index, file.Name) zip.Files }

    /// Each game in a zip, read whole, a few at a time, or why it could not be
    let Timelines (zip: Zip) : Async<Map<string, Result<Instant list, string>>> = async {
        let! read =
            Async.Parallel(
                zip.Games
                |> List.map (fun game -> async {
                    try
                        match! Persistence.ReadTimeline(Read zip game) |> AsyncSeq.toListAsync with
                        | [] -> return game, Error "no instant of it is kept"
                        | instants -> return game, Ok instants
                    with error ->
                        return game, Error(error.GetBaseException().Message)
                }),
                maxDegreeOfParallelism = Environment.ProcessorCount
            )

        return Map.ofArray read
    }

// A zip opened, by the name it goes by, with each game in it read whole, or why
// it could not be
type private Opened = {
    Name: string
    Zip: Zip.Zip
    Timelines: Map<string, Result<Instant list, string>>
}

// The page that lists the games of a zip, to pick some to import, which the
// list of zips opens
module private Picking =

    // What a game of a zip is to the games kept here
    type Status =
        // Not kept here, so importing keeps it under its name, or a second
        // later when another game has the name, as it says
        | New of taken: bool
        // Kept here already under a name, as far as it goes or further
        | Kept of game: string
        // Kept here under a name, but some instants short, which importing adds
        | Behind of game: string * short: int
        // Kept here under a name, but played on differently from an instant,
        // so importing keeps it as a game of its own, a second later
        | Differs of game: string * from: int
        // It could not be read, and is left out
        | Unreadable of problem: string

    // What came of importing a game
    type Outcome =
        // Kept here as a game of its own, under a name
        | Added of game: string
        // Its instants past those of a game kept here added to it
        | Extended of game: string
        // Kept here already, so left alone
        | Skipped
        | Failed of problem: string

    // How many events open a game enough to tell it from any other: the
    // players who draw first and what they draw, which a shuffled deck all but
    // never deals twice
    let openingEvents = 12

    // The events a game opens with, as kept, up to as many as tell it apart
    let openingOf (read: int -> Persistence.InstantFileReader) : Async<string list> =
        let rec from (index: int) = async {
            if index = openingEvents then
                return []
            else
                match! read index Persistence.InstantFile.Event with
                | None -> return []
                | Some event ->
                    let! rest = from (index + 1)
                    return event :: rest
        }

        from 0

    // Whether a game of a zip and one kept here are the same game: they open
    // alike as far as both go, and go far enough to tell, or share a name
    let sameGame (game: string, opening: string list) (kept: string, opening': string list) : bool =
        let shorter = min opening.Length opening'.Length

        List.truncate shorter opening = List.truncate shorter opening'
        && (game = kept || shorter = openingEvents)

    // What a game of a zip is to the same game kept here, by how far their
    // instants go alike
    let statusAgainst (theirs: Instant list) (kept: string) (ours: Instant list) : Status =
        let alike =
            Seq.zip theirs ours
            |> Seq.takeWhile (fun (their, our) -> their = our)
            |> Seq.length

        if alike = theirs.Length then
            Kept kept
        elif alike = ours.Length then
            Behind(kept, theirs.Length - alike)
        else
            Differs(kept, alike)

    // What each game of a zip is to the games kept here: each is read whole
    // beside every copy of the same game kept here, told by how they open, and
    // is what it is to the copy most alike, preferring one of its name: one
    // that keeps all of it, then one only short of it, then one played on
    // differently
    let compare (host: Mvu.Host) (opened: Opened) : Async<Map<string, Status>> = async {
        let! kept = host.Persistence.Games
        let taken = Set.ofList kept

        let! openings =
            Async.Parallel(
                kept
                |> List.map (fun game -> async {
                    try
                        let! opening = openingOf (host.Persistence.Read game)
                        return Some(game, opening)
                    with _ ->
                        return None
                }),
                maxDegreeOfParallelism = Environment.ProcessorCount
            )

        let openings = Array.choose id openings

        let! statuses =
            Async.Parallel(
                opened.Timelines
                |> Map.toList
                |> List.map (fun (game, timeline) -> async {
                    match timeline with
                    | Error problem -> return game, Unreadable problem
                    | Ok theirs ->
                        let! opening = openingOf (Zip.Read opened.Zip game)

                        let! copies =
                            openings
                            |> Array.filter (sameGame (game, opening))
                            |> Array.sortBy (fun (kept, _) -> kept <> game)
                            |> Array.map (fun (kept, _) -> async {
                                try
                                    let! ours =
                                        Persistence.ReadTimeline(host.Persistence.Read kept) |> AsyncSeq.toListAsync
                                    return Some(statusAgainst theirs kept ours)
                                with _ ->
                                    return None
                            })
                            |> Async.Sequential

                        let alike (status: Status) =
                            match status with
                            | Kept _ -> 0
                            | Behind _ -> 1
                            | _ -> 2

                        match copies |> Array.choose id |> Array.sortBy alike |> Array.tryHead with
                        | Some status -> return game, status
                        | None -> return game, New(taken.Contains game)
                }),
                maxDegreeOfParallelism = Environment.ProcessorCount
            )

        return Map.ofArray statuses
    }

    // The name a game is kept under here: its own, or while another game has
    // that, a second later
    let rec freeName (taken: Set<string>) (name: string) : string =
        if taken.Contains name then
            DateTime.ParseExact(name, Mvu.Host.NameFormat, CultureInfo.CurrentCulture).AddSeconds(1.0).ToString
                Mvu.Host.NameFormat
            |> freeName taken
        else
            name

    // How many instants of a game are kept here: from the first up to the
    // first that is not
    let countKept (host: Mvu.Host) (game: string) : Async<int> =
        let rec from (index: int) = async {
            match! Persistence.ExistsAsync(host.Persistence.Read game index) with
            | true -> return! from (index + 1)
            | false -> return index
        }

        from 0

    // Keeps a game's instants from an index on, each at its own index
    let keep (write: int -> Persistence.InstantFileWriter) (from: int) (instants: Instant list) : Async<unit> =
        instants
        |> List.skip (min from instants.Length)
        |> AsyncSeq.ofSeq
        |> Persistence.WriteTimelineLazyFrom write from
        |> AsyncSeq.iter ignore

    // Keeps the games picked, in the order they were played, as what each is
    // to the games kept here says: one not kept here is kept as a game of its
    // own, deleted again if it could not all be, and one kept here but some
    // instants short has them added
    let import
        (host: Mvu.Host)
        (opened: Opened)
        (statuses: Map<string, Status>)
        (games: string list)
        : Async<Outcome list> = async {
        let! kept = host.Persistence.Games

        let! outcomes, _ =
            games
            |> AsyncSeq.ofSeq
            |> AsyncSeq.foldAsync
                (fun (outcomes, taken) game -> async {
                    match statuses[game], opened.Timelines[game] with
                    | Kept _, _ -> return Skipped :: outcomes, taken
                    | _, Error problem -> return Failed problem :: outcomes, taken
                    | Behind(kept, _), Ok instants ->
                        try
                            let! count = countKept host kept
                            do! keep (host.Persistence.Write kept) count instants

                            if count < instants.Length then
                                return Extended kept :: outcomes, taken
                            else
                                return Skipped :: outcomes, taken
                        with error ->
                            return Failed(error.GetBaseException().Message) :: outcomes, taken
                    | _, Ok instants ->
                        let name = freeName taken game

                        try
                            do! keep (host.Persistence.Write name) 0 instants
                            return Added name :: outcomes, Set.add name taken
                        with error ->
                            try
                                do! host.Persistence.Delete name
                            with _ ->
                                ()

                            return Failed(error.GetBaseException().Message) :: outcomes, Set.add name taken
                })
                ([], Set.ofList kept)

        return List.rev outcomes
    }

    // What came of importing some games, in a line
    let said (outcomes: Outcome list) : string =
        let count (outcome: Outcome -> bool) =
            outcomes |> List.filter outcome |> List.length

        let added = count _.IsAdded
        let extended = count _.IsExtended
        let skipped = count _.IsSkipped

        let failed =
            outcomes
            |> List.choose (fun outcome ->
                match outcome with
                | Failed problem -> Some problem
                | _ -> None
            )

        [
            if added > 0 then
                $"""imported {countOf added "game"}"""
            if extended > 0 then
                $"""added to {countOf extended "game"} kept here"""
            if skipped = 1 then
                "1 was kept here already"
            elif skipped > 1 then
                $"{skipped} were kept here already"
            match failed with
            | [] -> ()
            | problem :: _ -> $"{failed.Length} could not be imported: {problem}"
        ]
        |> function
            | [] -> "nothing was imported"
            | parts -> String.concat ", " parts

    // How far importing the games picked has got
    type Importing =
        // Importing them: turning this on is what requests it
        | Running of games: string list
        // What came of it, shown until the next key
        | Said of said: string
        // Why the games could not be compared with those kept here, shown until
        // the next key, after which they are compared again
        | Uncompared of problem: string

    type Model = {
        // The games of the zip, newest first, with who was seated at each
        Games: Games.Model
        // The games picked to import and the one the picker sits on
        Picker: MultiSelect.Model<string>
        // What each game is to the games kept here, once compared
        Statuses: Map<string, Status> option
        // Whether they are being compared: turning this on is what requests it
        Comparing: bool
        // How far importing the games picked has got, while it has a say over
        // the keys
        Importing: Importing option
        Quit: bool
    }

    type Msg =
        | Pressed of ConsoleKey
        | Compared of Result<Map<string, Status>, string>
        | Imported of said: string
        | Tick

    type Effect =
        | Compare
        | Import of games: string list * statuses: Map<string, Status>

    // The games of a zip listed, newest first, with who was seated at each,
    // read off each game's first instant, and nothing compared yet
    let init (opened: Opened) : Model =
        let games: Games.Model = {
            Listed = Some(opened.Timelines |> Map.keys |> Seq.rev |> List.ofSeq)
            Stale = false
            Listing = false
            Seats =
                opened.Timelines
                |> Map.map (fun _ timeline ->
                    timeline
                    |> Result.map (fun instants -> (List.head instants).Players |> List.map _.Name)
                )
            Reading = Set.empty
        }

        {
            Games = games
            Picker = MultiSelect.Make games.Names
            Statuses = None
            Comparing = false
            Importing = None
            Quit = false
        }

    let update (msg: Msg) (model: Model) : Model =
        match msg with
        // The games are compared with those kept here at first, and again once
        // some are imported
        | Tick ->
            match model.Importing with
            | None
            | Some(Said _) when model.Statuses.IsNone && not model.Comparing -> { model with Comparing = true }
            | _ -> model

        // The games not kept here, and those kept here but some instants short,
        // start picked
        | Compared(Ok statuses) ->
            let picked =
                statuses
                |> Map.filter (fun _ status -> status.IsNew || status.IsBehind)
                |> Map.keys
                |> Set.ofSeq

            {
                model with
                    Statuses = Some statuses
                    Comparing = false
                    Picker = { model.Picker with Picked = picked }
            }

        | Compared(Error problem) -> {
            model with
                Comparing = false
                Importing = Some(Uncompared $"could not compare them with the games kept here: {problem}")
          }

        | Imported said -> { model with Importing = Some(Said said); Statuses = None }

        // No key does anything while the games are imported, and once they
        // are, the next key goes back to the list. Enter imports the games
        // picked, or the one the picker sits on when none are, once they are
        // compared
        | Pressed key ->
            match model.Importing, key with
            | Some(Running _), _ -> model
            | Some _, _ -> { model with Importing = None }
            | None, ConsoleKey.Q
            | None, ConsoleKey.Escape -> { model with Quit = true }
            | None, ConsoleKey.Enter when model.Statuses.IsSome ->
                match MultiSelect.Picks model.Picker with
                | [] -> model
                | picked -> { model with Importing = Some(Running(List.rev picked)) }
            | None, key -> {
                model with
                    Picker = MultiSelect.Key contentRows key model.Picker
              }

    let effects (before: Model) (after: Model) : Effect list = [
        if after.Comparing && not before.Comparing then
            Compare

        match after.Importing, after.Statuses with
        | Some(Running games), Some statuses when before.Importing <> after.Importing -> Import(games, statuses)
        | _ -> ()
    ]

    // The spinner turns while the games are compared or imported
    let viewKey (model: Model) =
        match model.Comparing, model.Importing with
        | true, _
        | _, Some(Running _) -> model, Spinner.Spin()
        | _ -> model, 0L

    let view (zip: string) (model: Model) : string =
        let status (game: string) =
            model.Statuses |> Option.bind (Map.tryFind game)

        let kind (game: string) =
            match status game with
            | None -> ""
            | Some(New _) -> "new"
            | Some(Kept _) -> "kept"
            | Some(Behind(_, short)) -> $"adds {short}"
            | Some(Differs _) -> "differs"
            | Some(Unreadable _) -> "unreadable"

        // What importing the game the picker sits on would do, saying the
        // name it is kept under here when that is another
        let detail =
            let chosen = Select.Chosen model.Picker.Select
            let under (kept: string) =
                if Some kept = chosen then "" else $" as {kept}"

            match chosen |> Option.bind status with
            | None -> ""
            | Some(New false) -> "not kept here: importing keeps it"
            | Some(New true) -> "not kept here, but its name is taken: importing keeps it a second later"
            | Some(Kept kept) when Some kept = chosen -> "kept here already"
            | Some(Kept kept) -> $"kept here already, as {kept}"
            | Some(Behind(kept, short)) ->
                $"""kept here{under kept}, but {countOf short "instant"} short: importing adds them"""
            | Some(Differs(kept, from)) ->
                $"kept here{under kept}, but played on differently from instant {from}: importing keeps both"
            | Some(Unreadable problem) -> $"could not be read, so it is left out: {problem}"

        let notice =
            match model.Importing with
            | Some(Running games) -> Some($"{Spinner.View(Spinner.Spin())} importing {named games}", "")
            | Some(Said said) -> Some(said, "[any key] go on")
            | Some(Uncompared problem) -> Some(problem, "[any key] go on")
            | None -> None

        let comparing = if model.Comparing then Some(Spinner.Spin()) else None

        RenderImports zip model.Picker model.Games kind comparing notice detail

    /// Lists the games of a zip, newest first, each with what it is to the
    /// games kept here and who was seated at it, to pick some and import them:
    /// space picks a game, a picks them all, and enter imports those picked,
    /// or the game the picker sits on when none are. Those not kept here, and
    /// those kept here but some instants short, start picked
    let Run (host: Mvu.Host) (opened: Opened) : Async<unit> =
        let execute (dispatch: Msg -> unit) (effect: Effect) : unit =
            match effect with
            | Compare ->
                async {
                    try
                        let! statuses = compare host opened
                        dispatch (Compared(Ok statuses))
                    with error ->
                        dispatch (Compared(Error(error.GetBaseException().Message)))
                }
                |> Async.Start
            | Import(games, statuses) ->
                async {
                    try
                        let! outcomes = import host opened statuses games
                        dispatch (Imported(said outcomes))
                    with error ->
                        dispatch (Imported $"could not import them: {error.GetBaseException().Message}")
                }
                |> Async.Start

        Mvu.run host {
            Init = init opened
            Update = update
            Effects = effects
            Execute = execute
            Subscribe = ignore
            ViewKey = viewKey
            View = view opened.Name
            Quit = fun model -> model.Quit
            Key = fun key -> Pressed key.Key
            Tick = Tick
        }
        |> Async.Ignore

// The extensions of the files at hand games are imported from
let private zips = [ ".zip" ]

// How many heartbeats pass between listings of the files at hand, so that a
// zip dropped on the page, or saved among the downloads, shows within a second
let private relisting = 1000 / Mvu.pollMilliseconds

// The files at hand, to pick a zip of games to import from
type private Model = {
    // The files at hand, newest first, and the one the picker sits on
    Uploads: Select.Model<string>
    // Whether they are being listed: turning this on is what requests it
    Listing: bool
    // Heartbeats since they were last listed
    Beats: int
    // The file being opened: setting it is what requests it
    Opening: string option
    // A zip opened, to pick games from: setting it is what leaves the list
    Opened: Opened option
    // What went wrong opening a file, shown until the next key
    Failure: string option
    // The one file to open, when given, in place of a list of the files at hand
    Given: string option
    Quit: bool
}

type private Msg =
    | Pressed of ConsoleKey
    | Listed of uploads: string list
    | Read of upload: string * opened: Result<Opened option, string>
    | Tick

type private Effect =
    | ListUploads
    | Open of upload: string

// Nothing in flight and nothing listed; the first heartbeat lists the files at
// hand, or opens the one given
let private init (given: string option) : Model = {
    Uploads = Select.Make []
    Listing = false
    Beats = relisting
    Opening = None
    Opened = None
    Failure = None
    Given = given
    Quit = false
}

let private update (msg: Msg) (model: Model) : Model =
    match msg with
    // The file given is opened at once. Otherwise the files at hand are listed
    // every so often, as more may come to hand
    | Tick ->
        match model.Given with
        | Some _ when model.Opening.IsNone && model.Failure.IsNone -> { model with Opening = model.Given }
        | Some _ -> model
        | None when model.Beats >= relisting && not model.Listing -> { model with Listing = true; Beats = 0 }
        | None -> { model with Beats = model.Beats + 1 }

    | Listed uploads -> {
        model with
            Uploads = Select.Relist uploads model.Uploads
            Listing = false
      }

    // A file read once it is no longer being opened is passed over. With a
    // file given, there is nothing more to do once it is not opened after all
    | Read(upload, opened) when model.Opening = Some upload ->
        match opened with
        | Ok(Some opened) -> { model with Opening = None; Opened = Some opened }
        | Ok None -> { model with Opening = None; Quit = model.Given.IsSome }
        | Error problem -> { model with Opening = None; Failure = Some problem }
    | Read _ -> model

    // While a file is opened, escape stops waiting for it, and once what went
    // wrong opening one is shown, the next key goes back to the list
    | Pressed key ->
        match model.Opening, model.Failure, key with
        | Some _, _, ConsoleKey.Escape -> { model with Opening = None; Quit = model.Given.IsSome }
        | Some _, _, _ -> model
        | None, Some _, _ -> { model with Failure = None; Quit = model.Given.IsSome }
        | None, None, ConsoleKey.Q
        | None, None, ConsoleKey.Escape -> { model with Quit = true }
        | None, None, ConsoleKey.Enter -> { model with Opening = Select.Chosen model.Uploads }
        | None, None, key -> {
            model with
                Uploads = Select.Key contentRows key model.Uploads
          }

let private effects (before: Model) (after: Model) : Effect list = [
    if after.Listing && not before.Listing then
        ListUploads

    match after.Opening with
    | Some upload when before.Opening <> after.Opening -> Open upload
    | _ -> ()
]

// What is on screen, which leaves out the zip opened, read whole: the spinner
// turns while a file is opened
let private viewKey (model: Model) =
    model.Uploads, model.Opening, model.Failure, (if model.Opening.IsSome then Spinner.Spin() else 0L)

let private view (model: Model) : string =
    let notice =
        match model.Opening, model.Failure with
        | Some _, _ -> Some($"{Spinner.View(Spinner.Spin())} opening the zip", "[esc] stop")
        | None, Some problem -> Some($"could not open the zip: {problem}", "[any key] go on")
        | None, None -> None

    RenderUploads model.Uploads notice

/// Lists the files at hand as a host has them, newest first, to pick a zip of
/// games, such as one export made, or opens the one given in place of the
/// list. The zip's games are listed newest first, each with who was seated at
/// it and what it is to the games the host keeps, telling games apart by how
/// they open rather than by their names, so that one game kept under another
/// name elsewhere is still the same game. Importing keeps a game not kept here
/// under its name, or a second later when another game has it, adds the
/// instants a game kept here is short, and keeps a game played on differently
/// here as a game of its own. Quitting the zip's games comes back to the list
let public Run (host: Mvu.Host) (given: string option) : Async<unit> =
    let execute (dispatch: Msg -> unit) (effect: Effect) : unit =
        match effect with
        | ListUploads ->
            async {
                try
                    let! uploads = host.Files.Uploads zips
                    dispatch (Listed uploads)
                with _ ->
                    dispatch (Listed [])
            }
            |> Async.Start
        | Open upload ->
            async {
                try
                    match! host.Files.Upload zips upload with
                    | None -> dispatch (Read(upload, Ok None))
                    | Some(name, bytes) ->
                        let zip = Zip.Open bytes
                        let! timelines = Zip.Timelines zip

                        dispatch (Read(upload, Ok(Some { Name = name; Zip = zip; Timelines = timelines })))
                with error ->
                    dispatch (Read(upload, Error(error.GetBaseException().Message)))
            }
            |> Async.Start

    let rec visit (model: Model) : Async<unit> = async {
        let! model, () =
            Mvu.run host {
                Init = model
                Update = update
                Effects = effects
                Execute = execute
                Subscribe = ignore
                ViewKey = viewKey
                View = view
                Quit = fun model -> model.Quit || model.Opened.IsSome
                Key = fun key -> Pressed key.Key
                Tick = Tick
            }

        match model.Opened, model.Given with
        | None, _ -> ()
        // With a file given, its games are all there is to show
        | Some opened, Some _ -> do! Picking.Run host opened
        | Some opened, None ->
            do! Picking.Run host opened

            return! visit { model with Opened = None; Beats = relisting }
    }

    visit (init given)
