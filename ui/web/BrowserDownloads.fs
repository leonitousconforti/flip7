/// Files handed over as downloads, which the browser saves as it saves any (see
/// downloads.ts)
module public BrowserDownloads

// Has the browser download bytes as a file under a name
let private download: string * byte array -> unit = BrowserBindings.Bind "download"

/// Has the browser download a file under its name, and answers the name, which
/// is where to find it among the browser's downloads
let public Download (name: string) (bytes: byte array) : Async<string> = async {
    download (name, bytes)
    return name
}
