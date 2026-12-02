module public BrowserHost

open System
open System.Text.Json

open FSharp.Control

open Flip7
open Flip7.UI.Web

// Asks the page for every key press, one after another for as long as it is
// open. The page keeps them until asked rather than calling in (see
// terminal.ts)
let private listen =
    Mvu.listenTo (fun post ->
        async {
            while true do
                let! pressed = Page.NextKey() |> Async.AwaitTask
                use key = JsonDocument.Parse pressed
                let value (name: string) =
                    key.RootElement.GetProperty(name).GetInt32()

                post {
                    Key = enum (value "key")
                    KeyChar = char (value "char")
                    Modifiers = enum (value "modifiers")
                }
        }
        |> Async.Start
    )

/// The page: frames are drawn on its canvas, keys are read from it, and games
/// are kept in IndexedDB, where every tab of the site reads them. Each instant
/// is kept as the files Persistence keeps it in on disk, which cross to and
/// from the page as a JSON object of each file's name to its text
let public host: Mvu.Host = {
    Show = Page.Show
    Listen = listen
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
                use files = JsonDocument.Parse json

                return
                    Map [
                        for file in files.RootElement.EnumerateObject() -> file.Name, file.Value.GetString()
                    ]
                    |> Persistence.DeserializeInstant
                    |> Ok
            with error ->
                return Error error
        }
    Keep =
        fun game index timeline ->
            timeline
            |> AsyncSeq.mapiAsync (fun offset instant -> async {
                let files = Nodes.JsonObject()

                for KeyValue(file, text) in Persistence.SerializeInstant instant do
                    files[file] <- text

                do! Page.Keep(game, index + int offset, files.ToJsonString()) |> Async.AwaitTask
                return instant
            })
    Delete = fun game -> Page.Delete game |> Async.AwaitTask
}
