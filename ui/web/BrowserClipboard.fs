/// The clipboard the page copies to (see clipboard.ts)
module public BrowserClipboard

open System.Threading.Tasks

// Puts text on the clipboard, saying whether it could
let private copy: string -> Task<bool> = BrowserBindings.Bind "copy"

/// Puts text on the clipboard, saying whether it could
let public Copy (text: string) : Async<bool> = copy text |> Async.Await
