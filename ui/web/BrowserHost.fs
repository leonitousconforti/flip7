module public BrowserHost

open System
open System.IO
open System.Text.Json
open System.Text.Json.Nodes

open FSharp.Control

open Flip7
open Flip7.UI.Web

// .NET in the browser has a file system in memory, so an instant is written
// there by Persistence just as the terminal app writes one to disk, and the
// page keeps those files as JSON: each file's name with its lines
let private jsonOf (instant: Instant) : Async<string> = async {
    let directory = Path.Join(Path.GetTempPath(), Path.GetRandomFileName())

    try
        let! _ = Persistence.WriteInstantAsync directory instant
        let files = JsonObject()

        for file in Directory.GetFiles directory |> Array.sort do
            files[Path.GetFileName file] <-
                JsonArray(
                    File.ReadAllLines file
                    |> Array.map (fun line -> JsonValue.Create line :> JsonNode)
                )

        return files.ToJsonString()
    finally
        Directory.Delete(directory, true)
}

let private instantOf (json: string) : Async<Result<Instant, exn>> = async {
    let directory =
        Directory.CreateDirectory(Path.Join(Path.GetTempPath(), Path.GetRandomFileName()))

    try
        use files = JsonDocument.Parse json

        for file in files.RootElement.EnumerateObject() do
            File.WriteAllLines(
                Path.Join(directory.FullName, file.Name),
                [| for line in file.Value.EnumerateArray() -> line.GetString() |]
            )

        return! Persistence.ReadInstantAsync directory.FullName
    finally
        directory.Delete true
}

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
                return! instantOf json
            with error ->
                return Error error
        }
    Keep =
        fun game index timeline ->
            timeline
            |> AsyncSeq.mapiAsync (fun offset instant -> async {
                let! json = jsonOf instant
                do! Page.Keep(game, index + int offset, json) |> Async.AwaitTask
                return instant
            })
}
