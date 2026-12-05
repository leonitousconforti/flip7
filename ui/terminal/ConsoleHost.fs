module public ConsoleHost

/// The terminal, drawn on and read from as ConsoleDisplay does, with its games
/// kept on disk under a directory as ConsolePersistence keeps them
let public at (root: string) : Mvu.Host = {
    Display = {
        Show = ConsoleDisplay.Show
        Listen = ConsoleDisplay.Listen
    }
    Persistence = {
        Games = ConsolePersistence.Games root
        Read = ConsolePersistence.Read root
        Write = ConsolePersistence.Write root
        Delete = ConsolePersistence.Delete root
    }
}

/// The terminal, with its games kept under timelines in the current directory
let public host: Mvu.Host = at "timelines"
