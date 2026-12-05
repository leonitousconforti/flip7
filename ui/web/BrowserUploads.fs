/// Files at hand to take in as uploads: the page's file dialog, and the files
/// dropped on the page or chosen in the dialog (see uploads.ts)
module public BrowserUploads

open System.Text.Json
open System.Threading.Tasks

// The names of the files at hand with any of the extensions a file dialog's
// accept names, as a JSON array
let private uploads: string -> Task<string> = BrowserBindings.Bind "uploads"

/// The files at hand with any of the extensions, by name: the file dialog
/// first, then the files dropped on the page or chosen in the dialog, newest
/// first
let public Uploads (extensions: string list) : Async<string list> = async {
    let! json = uploads (String.concat "," extensions) |> Async.Await
    use names = JsonDocument.Parse json
    return [ for name in names.RootElement.EnumerateArray() -> name.GetString() ]
}

// A file at hand, by the extensions a file dialog's accept names and its name,
// as JSON of its name and its bytes in base64, or null when the file dialog is
// closed with none chosen
let private upload: string * string -> Task<string> = BrowserBindings.Bind "upload"

/// Takes in a file at hand, by the extensions it was listed for and its name:
/// its name and bytes, or None when it is the file dialog, which offers the
/// files with those extensions, closed with none chosen
let public Upload (extensions: string list) (name: string) : Async<(string * byte array) option> = async {
    let! json = upload (String.concat "," extensions, name) |> Async.Await

    match Option.ofObj json with
    | None -> return None
    | Some json ->
        use file = JsonDocument.Parse json
        let name = file.RootElement.GetProperty("name").GetString()
        let bytes = file.RootElement.GetProperty("bytes").GetBytesFromBase64()
        return Some(name, bytes)
}
