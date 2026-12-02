module public BrowserHost

open System.Text.Json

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
/// are kept in IndexedDB as BrowserPersistence keeps them
let public host: Mvu.Host = {
    Show = Page.Show
    Listen = listen
    Games = BrowserPersistence.Games
    Read = BrowserPersistence.Read
    Write = BrowserPersistence.Write
    Delete = BrowserPersistence.Delete
}
