/// Games kept in the page's IndexedDB (see storage.ts), where every tab of the
/// site reads them: each file of each instant is a record of its own, under its
/// game's name, its instant's index and the name Persistence.InstantFile gives
/// it
module public BrowserPersistence

open System.Text.Json
open System.Threading.Tasks

open Flip7

// The names of the games kept, as a JSON array
let private games: unit -> Task<string> = BrowserBindings.Bind "games"

/// The names of the games kept, in the order they were played
let public Games: Async<string list> = async {
    let! json = games () |> Async.Await
    use names = JsonDocument.Parse json
    return [ for name in names.RootElement.EnumerateArray() -> name.GetString() ]
}

// A file of the instant at an index of a game, or null when it is not kept. A
// game that is not kept at all is an error
let private read: string * int * string -> Task<string> =
    BrowserBindings.Bind "read"

/// Reads a file of the instant at an index of a game, or None when there is
/// none. A game that is not kept at all is an error, as it is on disk
let public Read (game: string) (index: int) (file: Persistence.InstantFile) : Async<string option> = async {
    let! text = read (game, index, file.Name) |> Async.Await
    return Option.ofObj text
}

// Keeps a file of the instant at an index of a game, in place of what it held
let private write: string * int * string * string -> Task =
    BrowserBindings.Bind "write"

/// Keeps a file of the instant at an index of a game, in place of what it held
let public Write (game: string) (index: int) (file: Persistence.InstantFile) (text: string) : Async<unit> = async {
    do! write (game, index, file.Name, text) |> Async.Await
}

// Deletes every file of every instant of a game, at once
let private delete: string -> Task = BrowserBindings.Bind "delete"

/// Deletes a game: every file of every instant of it, at once
let public Delete (game: string) : Async<unit> = async { do! delete game |> Async.Await }
