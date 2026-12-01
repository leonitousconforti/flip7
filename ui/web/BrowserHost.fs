module public BrowserHost

open System
open System.Text.Json

open FSharp.Control

open Flip7
open Flip7.UI.Web

let mutable private listener: Mvu.Key -> unit = ignore

// Asks the page for every key press, one after another for as long as it is
// open, and hands each to whichever program is listening. The page keeps them
// until asked rather than calling in (see terminal.ts)
let private keys =
    lazy
        async {
            while true do
                let! pressed = Page.NextKey() |> Async.AwaitTask
                use key = JsonDocument.Parse pressed
                let value (name: string) =
                    key.RootElement.GetProperty(name).GetInt32()

                listener {
                    Key = enum (value "key")
                    KeyChar = char (value "char")
                    Modifiers = enum (value "modifiers")
                }
        }
        |> Async.Start

/// The page: frames are drawn on its canvas, keys are read from it, and games
/// are kept in IndexedDB, where every tab of the site reads them
let public host: Mvu.Host = {
    Show = Page.Show
    Listen =
        fun post ->
            listener <- post
            keys.Force()

            {
                new IDisposable with
                    member _.Dispose() = listener <- ignore
            }
    Games = async {
        let! json = Page.Games() |> Async.AwaitTask
        use names = JsonDocument.Parse json
        return [ for name in names.RootElement.EnumerateArray() -> name.GetString() ]
    }
    Exists = fun game index -> Page.Exists(game, index) |> Async.AwaitTask
    Read =
        fun game index -> async {
            try
                let! json = Page.Read(game, index) |> Async.AwaitTask
                return Ok(Persistence.Json.Deserialize json)
            with error ->
                return Error error
        }
    Keep =
        fun game index timeline ->
            timeline
            |> AsyncSeq.mapiAsync (fun offset instant -> async {
                do!
                    Page.Keep(game, index + int offset, Persistence.Json.Serialize instant)
                    |> Async.AwaitTask

                return instant
            })
    Delete = fun game -> Page.Delete game |> Async.AwaitTask
}
