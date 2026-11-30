module public BrowserHost

open System
open System.IO

open FSharp.Control

open Flip7
open Flip7.UI.Web

// .NET in the browser has a file system in memory, so an instant is written
// there by Persistence just as the terminal app writes one to disk, and the
// page keeps those files as one text: each file's name and number of lines,
// then its lines
let private textOf (instant: Instant) : Async<string> = async {
    let directory = Path.Join(Path.GetTempPath(), Path.GetRandomFileName())

    try
        let! _ = Persistence.WriteInstantAsync directory instant

        return
            Directory.GetFiles directory
            |> Array.sort
            |> Array.collect (fun file ->
                let lines = File.ReadAllLines file
                Array.append [| $"{Path.GetFileName file} {lines.Length}" |] lines
            )
            |> String.concat "\n"
    finally
        Directory.Delete(directory, true)
}

let private instantOf (text: string) : Async<Result<Instant, exn>> = async {
    let directory =
        Directory.CreateDirectory(Path.Join(Path.GetTempPath(), Path.GetRandomFileName()))
    let lines = text.Split '\n'

    let rec write (at: int) =
        if at < lines.Length then
            let space = lines[at].LastIndexOf ' '
            let count = int (lines[at].Substring(space + 1))
            File.WriteAllLines(
                Path.Join(directory.FullName, lines[at].Substring(0, space)),
                lines[at + 1 .. at + count]
            )
            write (at + 1 + count)

    try
        write 0
        return! Persistence.ReadInstantAsync directory.FullName
    finally
        directory.Delete true
}

let mutable private listener: Mvu.Key -> unit = ignore

// Asks the page for every key press, one after another for as long as it is
// open, and hands each to whichever program is listening. The page keeps them
// until asked rather than calling in (see scripts/terminal.ts)
let private keys =
    lazy
        async {
            while true do
                let! pressed = Page.NextKey() |> Async.AwaitTask
                let values = pressed.Split ' ' |> Array.map int

                listener {
                    Key = enum values[0]
                    KeyChar = char values[1]
                    Modifiers = enum values[2]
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
        let! names = Page.Games() |> Async.AwaitTask
        return names.Split('\n', StringSplitOptions.RemoveEmptyEntries) |> List.ofArray
    }
    Exists = fun game index -> Page.Exists(game, index) |> Async.AwaitTask
    Read =
        fun game index -> async {
            try
                let! text = Page.Read(game, index) |> Async.AwaitTask
                return! instantOf text
            with error ->
                return Error error
        }
    Keep =
        fun game index timeline ->
            timeline
            |> AsyncSeq.mapiAsync (fun offset instant -> async {
                let! text = textOf instant
                do! Page.Keep(game, index + int offset, text) |> Async.AwaitTask
                return instant
            })
}
