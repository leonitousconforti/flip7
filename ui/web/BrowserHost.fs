module public BrowserHost

open System

open FSharp.Control

open Flip7
open Flip7.UI.Web

// An instant as one text: each of the files Persistence keeps it as, a line
// with its name and number of lines, then its lines
let private textOf (instant: Instant) : string =
    Persistence.InstantFiles instant
    |> List.collect (fun (name, lines) -> $"{name} {lines.Length}" :: List.ofArray lines)
    |> String.concat "\n"

let private instantOf (text: string) : Instant =
    let lines = text.Split '\n'

    let rec files (at: int) (found: Map<string, string array>) =
        if at >= lines.Length then
            found
        else
            let space = lines[at].LastIndexOf ' '
            let name = lines[at].Substring(0, space)
            let count = int (lines[at].Substring(space + 1))
            files (at + 1 + count) (Map.add name lines[at + 1 .. at + count] found)

    Persistence.InstantOfFiles(files 0 Map.empty)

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
                return Ok(instantOf text)
            with error ->
                return Error error
        }
    Keep =
        fun game index timeline ->
            timeline
            |> AsyncSeq.mapiAsync (fun offset instant -> async {
                do! Page.Keep(game, index + int offset, textOf instant) |> Async.AwaitTask
                return instant
            })
}
