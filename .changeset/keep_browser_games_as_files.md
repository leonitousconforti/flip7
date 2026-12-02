---
default: minor
---

# Keep games a file at a time through the host

`Mvu.Host` reads and writes the files an instant is kept in, rather than
instants: `Read` reads a `Persistence.InstantFile` of an instant of a game, its
event, deck, discards or a player's, or `None` when it is not kept, and `Write`
keeps one. Reading from a game that is not kept at all is an error. `Exists`,
`Keep` and `ReadGame` are gone: the apps read and keep games through the
`Persistence` functions over the host's `Read` and `Write`.

The `Persistence` functions take those readers and writers, a
`Persistence.InstantFileReader` and a `Persistence.InstantFileWriter`, rather
than directories, and `ExistsAsync` says whether an instant is kept. An
instant's event is written last, so once it can be read the whole instant can.
`TimelineStore` takes a reader in place of a directory. The library no longer
reads or writes directories itself.

Each app keeps its games in a module of its own. The terminal app's
`ConsolePersistence` keeps them on disk as before, staging each file and
renaming it into place, so the `.staging` directory is gone. The web app's
`BrowserPersistence` keeps each file as a record of its own in IndexedDB,
under its game's name, its instant's index and its name, so
`Persistence.Json` is removed, and the web app drops the games it kept before.
