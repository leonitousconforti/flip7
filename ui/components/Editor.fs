module public Editor

open System

open FSharp.Control

open Flip7

type public Model = {
    Cursor: Choice<Card, string>
    Help: bool
    Round: uint
    Turn: uint
    Seating: string list option
    Initial: Player list * Player list * Deck * Deck
    Active: Player list
    Finished: Player list
    Deck: Deck
    Discards: Deck
}

let public Make
    (round: uint)
    (turn: uint)
    (seating: string list option)
    (active: Player list)
    (finished: Player list)
    (deck: Deck)
    (discards: Deck)
    : Model = {
    Cursor = Choice1Of2(ValueCard Card.Zero)
    Help = false
    Round = round
    Turn = turn
    Seating = seating
    Initial = active, finished, deck, discards
    Active = active
    Finished = finished
    Deck = deck
    Discards = discards
}

type public Splice = {
    Round: uint
    Turn: uint
    Seating: string list
    Active: Player list
    Finished: Player list
    Deck: Deck
    Discards: Deck
}

let private spliceOf (edited: Model) : Splice = {
    Round = edited.Round
    Turn = edited.Turn
    Active = edited.Active
    Finished = edited.Finished
    Deck = edited.Deck
    Discards = edited.Discards
    Seating =
        edited.Seating
        |> Option.defaultValue (edited.Active @ edited.Finished |> List.map (fun player -> player.Name))
}

type public Outcome =
    | Cancelled
    | Editing of Model
    | Committed of Splice

let private updateHand (name: string) (edit: Hand -> Hand) (editor: Model) : Model =
    let update =
        List.map (fun (player: Player) ->
            if player.Name = name then
                { player with Hand = edit player.Hand }
            else
                player
        )

    {
        editor with
            Active = update editor.Active
            Finished = update editor.Finished
    }

let private deal (card: Card) (name: string) (editor: Model) : Model =
    if Map.find card editor.Deck > 0u then
        { editor with Deck = Deck.Decrement editor.Deck card }
        |> updateHand name (fun hand -> card :: hand)
    else
        editor

let private unDeal (name: string) (editor: Model) : Model =
    let hand =
        editor.Active @ editor.Finished
        |> List.pick (fun player -> if player.Name = name then Some player.Hand else None)

    match hand with
    | [] -> editor
    | card :: rest ->
        { editor with Deck = Deck.Increment editor.Deck card }
        |> updateHand name (fun _ -> rest)

/// Players in the order the seating names them, or as given without one: the
/// order the editor lists them in, and moves its cursor through
let public Seated (seating: string list option) (players: Player list) : Player list =
    match seating with
    | None -> players
    | Some seating ->
        seating
        |> List.choose (fun name -> players |> List.tryFind (fun player -> player.Name = name))

let public Key (key: Mvu.Key) (editor: Model) : Outcome =
    let names =
        editor.Active @ editor.Finished
        |> Seated editor.Seating
        |> List.map (fun player -> player.Name)

    // Consoles on macOS and Linux, and the browser, report a shifted digit by
    // its character alone, and Windows reports + and - off the keypad as other
    // keys. A plain digit stays a digit, for layouts where one types '!'
    let key =
        let as' consoleKey modifiers = { key with Key = consoleKey; Modifiers = modifiers }

        match key.Key, key.KeyChar with
        | digit, _ when digit >= ConsoleKey.D0 && digit <= ConsoleKey.D9 -> key
        | _, '!' -> as' ConsoleKey.D1 ConsoleModifiers.Shift
        | _, '@' -> as' ConsoleKey.D2 ConsoleModifiers.Shift
        | _, '$' -> as' ConsoleKey.D4 ConsoleModifiers.Shift
        | _, '^' -> as' ConsoleKey.D6 ConsoleModifiers.Shift
        | _, '*' -> as' ConsoleKey.D8 ConsoleModifiers.Shift
        | _, '+' -> as' ConsoleKey.Add ConsoleModifiers.None
        | _, '-' -> as' ConsoleKey.Subtract ConsoleModifiers.None
        | _ -> key

    if editor.Help then
        Editing { editor with Help = false }
    else

    match key.Modifiers, key.Key, editor.Cursor with
    | ConsoleModifiers.None, (ConsoleKey.Enter | ConsoleKey.Escape), _ ->
        if editor.Active |> List.exists (fun player -> Hand.IsBust player.Hand) then
            Editing editor
        elif (editor.Active, editor.Finished, editor.Deck, editor.Discards) = editor.Initial then
            Cancelled
        else
            Committed(spliceOf editor)
    | _, _, _ when key.KeyChar = '?' || key.Key = ConsoleKey.H -> Editing { editor with Help = true }

    // Dealing cards from the deck into the highlighted hand
    | ConsoleModifiers.None, ConsoleKey.D0, Choice2Of2 name -> Editing(deal (ValueCard Card.Zero) name editor)
    | ConsoleModifiers.Shift, ConsoleKey.D1, Choice2Of2 name -> Editing(deal (ModifierCard Card.Double) name editor)
    | ConsoleModifiers.None, ConsoleKey.D1, Choice2Of2 name -> Editing(deal (ValueCard Card.One) name editor)
    | ConsoleModifiers.Shift, ConsoleKey.D2, Choice2Of2 name -> Editing(deal (ModifierCard Card.Plus2) name editor)
    | ConsoleModifiers.None, ConsoleKey.D2, Choice2Of2 name -> Editing(deal (ValueCard Card.Two) name editor)
    | ConsoleModifiers.None, ConsoleKey.D3, Choice2Of2 name -> Editing(deal (ValueCard Card.Three) name editor)
    | ConsoleModifiers.Shift, ConsoleKey.D4, Choice2Of2 name -> Editing(deal (ModifierCard Card.Plus4) name editor)
    | ConsoleModifiers.None, ConsoleKey.D4, Choice2Of2 name -> Editing(deal (ValueCard Card.Four) name editor)
    | ConsoleModifiers.None, ConsoleKey.D5, Choice2Of2 name -> Editing(deal (ValueCard Card.Five) name editor)
    | ConsoleModifiers.Shift, ConsoleKey.D6, Choice2Of2 name -> Editing(deal (ModifierCard Card.Plus6) name editor)
    | ConsoleModifiers.None, ConsoleKey.D6, Choice2Of2 name -> Editing(deal (ValueCard Card.Six) name editor)
    | ConsoleModifiers.None, ConsoleKey.D7, Choice2Of2 name -> Editing(deal (ValueCard Card.Seven) name editor)
    | ConsoleModifiers.Shift, ConsoleKey.D8, Choice2Of2 name -> Editing(deal (ModifierCard Card.Plus8) name editor)
    | ConsoleModifiers.None, ConsoleKey.D8, Choice2Of2 name -> Editing(deal (ValueCard Card.Eight) name editor)
    | ConsoleModifiers.None, ConsoleKey.D9, Choice2Of2 name -> Editing(deal (ValueCard Card.Nine) name editor)
    | ConsoleModifiers.Shift, ConsoleKey.X, Choice2Of2 name -> Editing(deal (ModifierCard Card.Plus10) name editor)
    | ConsoleModifiers.None, ConsoleKey.X, Choice2Of2 name -> Editing(deal (ValueCard Card.Ten) name editor)
    | ConsoleModifiers.None, ConsoleKey.E, Choice2Of2 name -> Editing(deal (ValueCard Card.Eleven) name editor)
    | ConsoleModifiers.None, ConsoleKey.T, Choice2Of2 name -> Editing(deal (ValueCard Card.Twelve) name editor)
    | ConsoleModifiers.None, ConsoleKey.S, Choice2Of2 name -> Editing(deal (ActionCard Card.SecondChance) name editor)
    | ConsoleModifiers.None, ConsoleKey.D, Choice2Of2 name -> Editing(deal (ActionCard Card.Deal3) name editor)
    | ConsoleModifiers.None, ConsoleKey.F, Choice2Of2 name -> Editing(deal (ActionCard Card.Freeze) name editor)

    // Returning the most recent card of the highlighted hand
    | ConsoleModifiers.None, ConsoleKey.Backspace, Choice2Of2 name -> Editing(unDeal name editor)

    // Moving copies of the highlighted card between discards and deck
    | ConsoleModifiers.None, ConsoleKey.Add, Choice1Of2 card when Map.find card editor.Discards > 0u ->
        Editing {
            editor with
                Deck = Deck.Increment editor.Deck card
                Discards = Deck.Decrement editor.Discards card
        }
    | ConsoleModifiers.None, ConsoleKey.Subtract, Choice1Of2 card when Map.find card editor.Deck > 0u ->
        Editing {
            editor with
                Deck = Deck.Decrement editor.Deck card
                Discards = Deck.Increment editor.Discards card
        }

    // Rotating the cursor through the distributions and the players
    | ConsoleModifiers.None, ConsoleKey.UpArrow, Choice1Of2 _ ->
        Editing { editor with Cursor = Choice2Of2(List.last names) }
    | ConsoleModifiers.None, ConsoleKey.DownArrow, Choice1Of2 _ ->
        Editing { editor with Cursor = Choice2Of2(List.head names) }
    | ConsoleModifiers.None, ConsoleKey.UpArrow, Choice2Of2 name when name = List.head names ->
        Editing { editor with Cursor = Choice1Of2(ValueCard Card.Zero) }
    | ConsoleModifiers.None, ConsoleKey.DownArrow, Choice2Of2 name when name = List.last names ->
        Editing { editor with Cursor = Choice1Of2(ValueCard Card.Zero) }
    | ConsoleModifiers.None, ConsoleKey.UpArrow, Choice2Of2 name ->
        let index = names |> List.findIndex ((=) name)
        Editing { editor with Cursor = Choice2Of2 names[index - 1] }
    | ConsoleModifiers.None, ConsoleKey.DownArrow, Choice2Of2 name ->
        let index = names |> List.findIndex ((=) name)
        Editing { editor with Cursor = Choice2Of2 names[index + 1] }
    | ConsoleModifiers.None, ConsoleKey.LeftArrow, Choice1Of2 card ->
        let index = Card.All |> List.findIndex ((=) card)
        let index' = (index - 1 + Card.All.Length) % Card.All.Length
        Editing { editor with Cursor = Choice1Of2 Card.All[index'] }
    | ConsoleModifiers.None, ConsoleKey.RightArrow, Choice1Of2 card ->
        let index = Card.All |> List.findIndex ((=) card)
        let index' = (index + 1) % Card.All.Length
        Editing { editor with Cursor = Choice1Of2 Card.All[index'] }
    | _ -> Editing editor

let public Fork (random: Random) (decide: Strategy.Decider) (history: Instant seq) (splice: Splice) : Timeline =
    let turnsTaken =
        splice.Active
        |> List.map (fun player -> player.Name, splice.Turn - 1u)
        |> Map.ofList

    let edited = {
        Event = Edited (List.head splice.Active).Name
        Players = splice.Active @ splice.Finished
        Deck = splice.Deck
        Discards = splice.Discards
    }

    asyncSeq {
        yield edited

        yield!
            Timeline.ContinueWith
                random
                decide
                (Seq.append history [ edited ])
                splice.Seating
                splice.Round
                turnsTaken
                splice.Active
                splice.Finished
                (splice.Deck, splice.Discards)
    }
