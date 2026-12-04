module public BrowserHost

/// The page, drawn on and read from as BrowserDisplay does, with its games kept
/// in IndexedDB as BrowserPersistence keeps them, the files it hands over
/// downloaded as BrowserDownloads has them downloaded, the files it takes in
/// dropped on it or chosen as BrowserUploads takes them, and strategy files
/// compiled as BrowserCompiler compiles them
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
    Compiler = { Compile = BrowserCompiler.Compile }
}
