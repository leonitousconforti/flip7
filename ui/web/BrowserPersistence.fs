/// Games kept in the page's IndexedDB (see storage.ts), where every tab of the
/// site reads them: each file of each instant is a record of its own, under its
/// game's name, its instant's index and the name Persistence.File gives it
module public BrowserPersistence

open System.Text.Json

open Flip7
open Flip7.UI.Web

/// The names of the games kept, in the order they were played
let public Games: Async<string list> = async {
    let! json = Page.Games() |> Async.AwaitTask
    use names = JsonDocument.Parse json
    return [ for name in names.RootElement.EnumerateArray() -> name.GetString() ]
}

/// Reads a file of the instant at an index of a game, or None when it is not
/// kept
let public Read (game: string) (index: int) (file: Persistence.File) : Async<string option> = async {
    let! text = Page.Read(game, index, file.Name) |> Async.AwaitTask
    return Option.ofObj text
}

/// Keeps a file of the instant at an index of a game, in place of what it held
let public Write (game: string) (index: int) (file: Persistence.File) (text: string) : Async<unit> = async {
    do! Page.Write(game, index, file.Name, text) |> Async.AwaitTask
}

/// Forgets a game: every file of every instant of it, at once
let public Delete (game: string) : Async<unit> = async { do! Page.Delete game |> Async.AwaitTask }
