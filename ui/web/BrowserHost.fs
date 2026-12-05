module public BrowserHost

/// The page, drawn on and read from as BrowserDisplay does, with its games kept
/// in IndexedDB as BrowserPersistence keeps them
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
}
