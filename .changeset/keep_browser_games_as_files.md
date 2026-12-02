---
default: minor
---

# Keep games a file at a time through the host

`Mvu.Host` reads and writes the files an instant is kept in, rather than
instants: `Read` reads a `Persistence.File` of an instant of a game, its event,
deck, discards or a player's, or `None` when it is not kept, and `Write` keeps
one. `ReadInstant`, `Keep` and `ReadGame` build on them, and `Exists` is gone.

The `Persistence` functions take those readers and writers rather than
directories. `ReadFileAsync` and `WriteFileAsync` keep the files in a
directory, as the terminal app does, and `ExistsAsync` says whether an instant
is kept. An instant's event is written last, so once it can be read the whole
instant can, and each file is staged and renamed into place, so the `.staging`
directory is gone. `TimelineStore` takes a reader in place of a directory.

The web app keeps each file as a record of its own in IndexedDB, under its
game's name, its instant's index and its name, so `Persistence.Json` is
removed, and the web app drops the games it kept before.
