/// The page as a host's screen: the frames drawn on its canvas and the keys
/// pressed at it (see terminal.ts)
module public BrowserDisplay

open System
open System.Text.Json
open System.Threading.Tasks

/// Draws a frame on the page's canvas
let public Show: string -> unit = BrowserBindings.Bind "show"

// The next key pressed at the page, as JSON: its key, char and modifiers
let private nextKey: unit -> Task<string> = BrowserBindings.Bind "nextKey"

/// Sends every key pressed at the page to the callback until the returned
/// handle is disposed. The page keeps each key until asked for it rather than
/// calling in, so one loop asks for every key the page gets, one after another
/// for as long as it is open
let public Listen: (Mvu.Key -> unit) -> IDisposable =
    Mvu.listenTo (fun post ->
        async {
            while true do
                let! pressed = nextKey () |> Async.Await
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
