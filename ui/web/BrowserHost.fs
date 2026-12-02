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
/// are kept in IndexedDB, where every tab of the site reads them
let public host: Mvu.Host = {
    Show = Page.Show
    Listen = listen
    Games = async {
        let! json = Page.Games() |> Async.AwaitTask
        use names = JsonDocument.Parse json
        return [ for name in names.RootElement.EnumerateArray() -> name.GetString() ]
    }
    Read =
        fun game index file -> async {
            let! text = Page.Read(game, index, file.Name) |> Async.AwaitTask
            return Option.ofObj text
        }
    Write = fun game index file text -> Page.Write(game, index, file.Name, text) |> Async.AwaitTask
    Delete = fun game -> Page.Delete game |> Async.AwaitTask
}
