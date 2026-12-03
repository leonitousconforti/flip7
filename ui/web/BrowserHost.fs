module public BrowserHost

// Where the page is served, which the invitations made here link to
let private address: unit -> string = BrowserBindings.Bind "address"

/// The page, drawn on and read from as BrowserDisplay does, with its games kept
/// in IndexedDB as BrowserPersistence keeps them, the files it hands over
/// downloaded as BrowserDownloads has them downloaded, the files it takes in
/// dropped on it or chosen as BrowserUploads takes them, its connections to
/// apps on other devices made as BrowserPeers makes them, and text copied as
/// BrowserClipboard copies it
let public host: Mvu.Host = {
    Display = {
        Show = BrowserDisplay.Show
        Listen = BrowserDisplay.Listen
    }
    Persistence = {
        Games = BrowserPersistence.Games
        Read = BrowserPersistence.Read
        Write = BrowserPersistence.Write
        Delete = BrowserPersistence.Delete
    }
    Files = {
        Download = BrowserDownloads.Download
        Uploads = BrowserUploads.Uploads
        Upload = BrowserUploads.Upload
    }
    Multiplayer = {
        Offer = BrowserPeers.Offer
        Answer = BrowserPeers.Answer
        Address = address ()
    }
    Clipboard = { Copy = BrowserClipboard.Copy }
}
