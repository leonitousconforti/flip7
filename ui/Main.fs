module public Main

open System

open Flip7

// The longest name a seat takes
let private longestName = 16

// The text a name keeps once its last character is taken back
let private dropLast (text: string) : string =
    match Globalization.StringInfo.ParseCombiningCharacters text with
    | [||] -> text
    | starts -> text.Substring(0, Array.last starts)

// The character a key types into a name, if it types one
let private typed (key: Mvu.Key) : char option =
    if Char.IsControl key.KeyChar then
        None
    else
        Some key.KeyChar

// A table to seat and play a game at
module private PlayTable =

    // Who can sit in a seat: a person here, or a guest invited to play at
    // another device, sits under the name typed for the seat
    [<RequireQualifiedAccess>]
    type Sitter =
        | Nobody
        | Person
        | Guest
        | Sage
        | Bot of name: string

    // Who sits in each seat, the name typed for each, and the seat the cursor
    // is on
    type Model = { Sitters: Sitter list; Names: string list; Seat: int }

    // Everyone who can sit at the table, in the order the cursor cycles
    // through them
    let sitters =
        Sitter.Nobody
        :: Sitter.Person
        :: Sitter.Guest
        :: Sitter.Sage
        :: (Play.Bots |> List.map (fst >> Sitter.Bot))

    // The table starts as the command line seats one: a person, Sage, and bots
    // drawn at random
    let init () : Model =
        let drawn =
            Play.Bots
            |> List.sortBy (fun _ -> Random.Shared.Next())
            |> List.take (playerSlots - 2)
            |> List.map (fst >> Sitter.Bot)

        {
            Sitters = Sitter.Person :: Sitter.Sage :: drawn
            Names = List.replicate playerSlots ""
            Seat = 0
        }

    // The table as seated so far
    let seats (table: Model) : Play.Seat list =
        List.zip table.Sitters table.Names
        |> List.choose (fun (sitter, name) ->
            match sitter with
            | Sitter.Nobody -> None
            | Sitter.Person -> Some(Play.Seat.Person name)
            | Sitter.Guest -> Some(Play.Seat.Guest name)
            | Sitter.Sage -> Some Play.Seat.Sage
            | Sitter.Bot bot -> Some(Play.Seat.Bot bot)
        )

    let pressed (key: Mvu.Key) (table: Model) : Model =
        let seat = table.Seat
        let sitter = List.item seat table.Sitters
        let name = List.item seat table.Names

        // Sage and each bot sit once at most, so the cycle passes over them
        // while they sit at another seat
        let cycle (step: int) =
            let elsewhere =
                table.Sitters
                |> List.removeAt seat
                |> Set.ofList
                |> Set.remove Sitter.Person
                |> Set.remove Sitter.Guest

            let rec next (index: int) =
                let index = (index + step + sitters.Length) % sitters.Length
                let sitter = List.item index sitters

                if sitter = Sitter.Nobody || not (elsewhere.Contains sitter) then
                    sitter
                else
                    next index

            {
                table with
                    Sitters = table.Sitters |> List.updateAt seat (next (List.findIndex ((=) sitter) sitters))
            }

        match key.Key, typed key with
        | ConsoleKey.UpArrow, _ -> { table with Seat = max 0 (seat - 1) }
        | ConsoleKey.DownArrow, _ -> { table with Seat = min (playerSlots - 1) (seat + 1) }
        | ConsoleKey.LeftArrow, _ -> cycle -1
        | ConsoleKey.RightArrow, _ -> cycle 1
        | ConsoleKey.Backspace, _ when sitter = Sitter.Person || sitter = Sitter.Guest -> {
            table with
                Names = table.Names |> List.updateAt seat (dropLast name)
          }
        // Typing at an empty seat seats a person there, and at a guest's seat
        // names the guest
        | _, Some character when
            (sitter = Sitter.Person || sitter = Sitter.Guest || sitter = Sitter.Nobody)
            && name.Length < longestName
              ->
              {
                  table with
                      Sitters =
                          table.Sitters
                          |> List.updateAt
                              seat
                              (if sitter = Sitter.Guest then
                                   Sitter.Guest
                               else
                                   Sitter.Person)
                      Names = table.Names |> List.updateAt seat (name + string character)
              }
        | _ -> table

    let view (table: Model) : string =
        let lines = [
            for seat in 0 .. playerSlots - 1 do
                let name = List.item seat table.Names
                let typing = if seat = table.Seat then "_" else ""
                let label = $"seat {seat + 1}   "
                let indent = String.replicate label.Length " "

                match List.item seat table.Sitters with
                | Sitter.Nobody -> yield! [ $"{label}nobody"; ""; "" ]
                | Sitter.Person -> yield! [ $"{label}{name}{typing}"; $"{indent}a person, asked at each turn"; "" ]
                | Sitter.Guest ->
                    yield! [
                        $"{label}{name}{typing}"
                        $"{indent}a guest at another device, invited before the game"
                        ""
                    ]
                | Sitter.Sage -> yield! [ $"{label}Sage"; $"{indent}reads everyone from the games played here"; "" ]
                | Sitter.Bot bot ->
                    let strategy = Play.Bots |> List.find (fst >> (=) bot) |> snd
                    yield! [ $"{label}{bot}"; $"{indent}a bot playing {strategy}, aiming at random"; "" ]
        ]

        let seated = seats table

        let problem =
            match Play.Check seated with
            | Ok _ -> None
            | Error problem -> Some problem

        RenderSeating
            ("play: seat the table", $"{seated.Length} seated")
            "type a person's name, or choose who else sits in each seat"
            lines
            (table.Seat * 3)
            problem
            "[↕] seat   [↔] who sits   [type] name   [enter] play   [esc] back"

// A table to seat and simulate a game at
module private SimulateTable =

    // What each seat plays, if anyone sits there, how each aims, the name
    // typed for each, and the field the cursor is on, as a seat and either what
    // it plays, 0, or how it aims, 1
    type Model = {
        Strategies: Strategy option list
        Targetings: Targeting list
        Names: string list
        Field: int * int
    }

    // What a seat can play, and how it can aim: every candidate inference
    // weighs, and every strategy the bots and the default lineup play, kind by
    // kind
    let strategies =
        Inference.DefaultStrategyCandidates
        @ (Play.Bots |> List.map snd)
        @ (Simulate.DefaultLineup |> List.map (fun (_, strategy, _) -> strategy))
        |> List.distinct
        |> List.sort

    let targetings =
        Inference.DefaultTargetingCandidates
        @ (Simulate.DefaultLineup |> List.map (fun (_, _, targeting) -> targeting))
        |> List.distinct
        |> List.sort

    // A strategy's or a targeting's kind: what it is written as, less its
    // numbers
    let kindOf (value: 'a) : string = (string value).Split(' ')[0]

    // The index of the choice a step lands on, among choices of the given kinds
    // in order: the next or previous choice, or with leap, the first of the
    // next or previous kind, wrapping around
    let stepped (kinds: string list) (index: int) (step: int) (leap: bool) : int =
        let kinds = Array.ofList kinds

        if not leap then
            (index + step + kinds.Length) % kinds.Length
        else
            let starts =
                [| 0 .. kinds.Length - 1 |]
                |> Array.filter (fun start -> start = 0 || kinds[start - 1] <> kinds[start])

            let kind = starts |> Array.findIndexBack (fun start -> start <= index)
            starts[(kind + step + starts.Length) % starts.Length]

    // The table starts as the default lineup, with names ready for the seats
    // it leaves empty
    let init: Model =
        let lineup = Simulate.DefaultLineup
        let empty = playerSlots - lineup.Length

        {
            Strategies =
                (lineup |> List.map (fun (_, strategy, _) -> Some strategy))
                @ List.replicate empty None
            Targetings =
                (lineup |> List.map (fun (_, _, targeting) -> targeting))
                @ List.replicate empty Targeting.ChoosesRandomly
            Names =
                (lineup |> List.map (fun (name, _, _) -> name))
                @ ([ "Erin"; "Fern"; "Gus"; "Hana"; "Ike" ] |> List.truncate empty)
            Field = 0, 0
        }

    // The table as seated so far
    let players (table: Model) : (string * Strategy * Targeting) list =
        List.zip3 table.Names table.Strategies table.Targetings
        |> List.choose (fun (name, strategy, targeting) ->
            strategy |> Option.map (fun strategy -> name, strategy, targeting)
        )

    // The fields of the table, in order: what each seat plays, then how it
    // aims if anyone sits there
    let fields (table: Model) : (int * int) list = [
        for seat in 0 .. playerSlots - 1 do
            seat, 0

            if (List.item seat table.Strategies).IsSome then
                seat, 1
    ]

    let pressed (key: Mvu.Key) (table: Model) : Model =
        let fields = fields table
        let index = fields |> List.findIndex ((=) table.Field)
        let seat, field = table.Field
        let seated = (List.item seat table.Strategies).IsSome
        let name = List.item seat table.Names

        let change (step: int) (leap: bool) =
            if field = 0 then
                let choices = None :: (strategies |> List.map Some)

                let kinds = choices |> List.map (Option.map kindOf >> Option.defaultValue "nobody")

                let index =
                    choices
                    |> List.tryFindIndex ((=) (List.item seat table.Strategies))
                    |> Option.defaultValue 0

                {
                    table with
                        Strategies =
                            table.Strategies
                            |> List.updateAt seat (List.item (stepped kinds index step leap) choices)
                }
            else
                let index =
                    targetings
                    |> List.tryFindIndex ((=) (List.item seat table.Targetings))
                    |> Option.defaultValue 0

                {
                    table with
                        Targetings =
                            table.Targetings
                            |> List.updateAt
                                seat
                                (List.item (stepped (List.map kindOf targetings) index step leap) targetings)
                }

        match key.Key, typed key with
        | ConsoleKey.UpArrow, _ -> { table with Field = List.item (max 0 (index - 1)) fields }
        | ConsoleKey.DownArrow, _ -> {
            table with
                Field = List.item (min (fields.Length - 1) (index + 1)) fields
          }
        | ConsoleKey.LeftArrow, _ -> change -1 false
        | ConsoleKey.RightArrow, _ -> change 1 false
        | ConsoleKey.PageUp, _ -> change -1 true
        | ConsoleKey.PageDown, _ -> change 1 true
        | ConsoleKey.Backspace, _ when seated -> {
            table with
                Names = table.Names |> List.updateAt seat (dropLast name)
          }
        | _, Some character when seated && name.Length < longestName -> {
            table with
                Names = table.Names |> List.updateAt seat (name + string character)
          }
        | _ -> table

    let view (table: Model) : string =
        let current, field = table.Field

        let lines = [
            for seat in 0 .. playerSlots - 1 do
                let name = List.item seat table.Names
                let typing = if seat = current then "_" else ""
                let label = $"seat {seat + 1}   "
                let indent = String.replicate (label.Length + longestName + 3) " "

                match List.item seat table.Strategies with
                | None -> yield! [ $"{label}nobody"; ""; "" ]
                | Some strategy ->
                    yield! [
                        $"{label}{padRight (longestName + 3) (name + typing)}plays {strategy}"
                        $"{indent}aims {List.item seat table.Targetings}"
                        ""
                    ]
        ]

        let players = players table

        let problem =
            match Simulate.Check players with
            | Ok _ -> None
            | Error problem -> Some problem

        RenderSeating
            ("simulate: seat the table", $"{players.Length} seated")
            "name each player and choose how they play and aim"
            lines
            (current * 3 + field)
            problem
            "[↕] move   [↔] change   [pgup/pgdn] kind   [type] name   [enter] go   [esc] back"

// Where the menu leads
[<RequireQualifiedAccess>]
type private Screen =
    | Menu
    // A table to seat and play a game at
    | PlayTable
    // A table to seat and simulate a game at
    | SimulateTable

// What runs once a visit to the menu ends, after which the menu is back
type private Next =
    | Replaying
    | Inferring
    | Playing of seats: Play.Seat list
    // A seat at a table another device hosts, from the invitation given, or
    // one pasted in when none is
    | Joining of invite: string option
    | Simulating of players: (string * Strategy * Targeting) list
    | Exporting
    | Importing
    | Deleting

// Where an option of the menu leads: to a screen of the menu's own, or
// straight to something run once the menu is left
type private Lead =
    | Shows of Screen
    | Runs of Next

type private Model = {
    Screen: Screen
    // What the menu offers, with the option its picker sits on
    Menu: Select.Model<Lead>
    // What the last game said once it was over, or what went wrong, shown
    // under the menu
    Notice: string list
    // The tables to play and to simulate at, as seated so far, carried from
    // one visit to the menu to the next
    PlayTable: PlayTable.Model
    SimulateTable: SimulateTable.Model
    Next: Next option
    Quit: bool
}

type private Msg =
    | Pressed of Mvu.Key
    | Tick

let private options = [
    Shows Screen.PlayTable, "play a game", "seat people, Sage and bots, then play"
    Runs(Joining None), "join a game", "take a seat at a table another device hosts"
    Shows Screen.SimulateTable, "simulate a game", "watch bots play the strategies you pick"
    Runs Replaying, "replay a game", "scrub through a game kept here"
    Runs Inferring, "run inference", "read how everyone plays in the games you pick"
    Runs Exporting, "export games", "pick games kept here to save as a zip in your downloads"
    Runs Importing, "import games", "pick games from a zip to keep here"
    Runs Deleting, "delete games", "pick games kept here to delete for good"
]

let private init () : Model = {
    Screen = Screen.Menu
    Menu = Select.Make(options |> List.map (fun (lead, _, _) -> lead))
    Notice = []
    PlayTable = PlayTable.init ()
    SimulateTable = SimulateTable.init
    Next = None
    Quit = false
}

let private menuKey (key: Mvu.Key) (model: Model) : Model =
    match key.Key with
    | ConsoleKey.Q
    | ConsoleKey.Escape -> { model with Quit = true }
    | ConsoleKey.Enter ->
        match Select.Chosen model.Menu with
        | Some(Shows screen) -> { model with Screen = screen }
        | Some(Runs next) -> { model with Next = Some next }
        | None -> model
    | key -> {
        model with
            Menu = Select.Key options.Length key model.Menu
      }

// At a table, escape goes back to the menu, enter leaves the menu to play or
// simulate at the table once it checks out, and any other key seats it
let private playTableKey (key: Mvu.Key) (model: Model) : Model =
    match key.Key with
    | ConsoleKey.Escape -> { model with Screen = Screen.Menu }
    | ConsoleKey.Enter ->
        match Play.Check(PlayTable.seats model.PlayTable) with
        | Ok seats -> { model with Next = Some(Playing seats) }
        | Error _ -> model
    | _ -> {
        model with
            PlayTable = PlayTable.pressed key model.PlayTable
      }

let private simulateTableKey (key: Mvu.Key) (model: Model) : Model =
    match key.Key with
    | ConsoleKey.Escape -> { model with Screen = Screen.Menu }
    | ConsoleKey.Enter ->
        match Simulate.Check(SimulateTable.players model.SimulateTable) with
        | Ok players -> { model with Next = Some(Simulating players) }
        | Error _ -> model
    | _ -> {
        model with
            SimulateTable = SimulateTable.pressed key model.SimulateTable
      }

let private update (msg: Msg) (model: Model) : Model =
    match msg with
    | Tick -> model
    | Pressed key ->
        match model.Screen with
        | Screen.Menu -> menuKey key model
        | Screen.PlayTable -> playTableKey key model
        | Screen.SimulateTable -> simulateTableKey key model

let private view (model: Model) : string =
    match model.Screen with
    | Screen.Menu ->
        RenderMenu
            (options |> List.map (fun (_, label, description) -> label, description))
            (Select.Index model.Menu)
            model.Notice
    | Screen.PlayTable -> PlayTable.view model.PlayTable
    | Screen.SimulateTable -> SimulateTable.view model.SimulateTable

/// The menu, where everything starts: play a game at a table seated with
/// people, guests at other devices, Sage and bots, join a table another device
/// hosts, simulate one at a table of bots playing the strategies picked,
/// replay a game the host keeps, picked from a list of them with who was
/// seated at each, run inference on some of them, to read how everyone plays,
/// export some as a zip, import some from one, or delete some. Once whatever
/// the menu led to is quit, the menu is back, until the menu itself is quit.
/// Given an invitation, the menu first joins the table it invites to, as an
/// invitation's link asks
let public Run (host: Mvu.Host) (invite: string option) : Async<unit> =
    let rec visit (model: Model) : Async<unit> = async {
        let! model, () =
            Mvu.run host {
                Init = model
                Update = update
                Effects = fun _ _ -> []
                Execute = fun _ () -> ()
                Subscribe = ignore
                ViewKey = id
                View = view
                Quit = fun model -> model.Quit || model.Next.IsSome
                Key = Pressed
                Tick = Tick
            }

        match model.Next with
        | None -> ()
        | Some next ->
            let! ran = async {
                try
                    match next with
                    | Replaying ->
                        do! ReplayList.Run host
                        return Ok []
                    | Inferring ->
                        do! Inference.Run host
                        return Ok []
                    | Exporting ->
                        do! Export.Run host
                        return Ok []
                    | Importing ->
                        do! Import.Run host None
                        return Ok []
                    | Deleting ->
                        do! Delete.Run host
                        return Ok []
                    | Simulating players ->
                        do! Simulate.Run host players None None None
                        return Ok []
                    | Playing seats ->
                        let! said, _ = Play.Run host seats None None
                        return Ok said
                    | Joining invite ->
                        let! said = Play.Join host invite None
                        return Ok said
                with error ->
                    return Error error.Message
            }

            // What a game played said, or what went wrong, shows under the
            // menu until something else does
            let back = { model with Screen = Screen.Menu; Next = None }

            match ran, next with
            | Ok said, Playing _
            | Ok said, Joining _ -> return! visit { back with Notice = said }
            | Ok _, _ -> return! visit back
            | Error problem, _ -> return! visit { back with Notice = [ problem ] }
    }

    visit {
        init () with
            Next = invite |> Option.map (Some >> Joining)
    }
