module public BrowserHost

// Where the page is served, which the invitations made here link to
let private address: unit -> string = BrowserBindings.Bind "address"

/// The page, drawn on and read from as BrowserDisplay does, with its games kept
/// in IndexedDB as BrowserPersistence keeps them, its connections to apps on
/// other devices made as BrowserPeers makes them, and text copied as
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
    Multiplayer = {
        Offer = BrowserPeers.Offer
        Answer = BrowserPeers.Answer
        Address = address ()
    }
    Clipboard = { Copy = BrowserClipboard.Copy }
}
