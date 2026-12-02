---
default: minor
---

# Keep the browser's games as files

The web app keeps each instant in IndexedDB as the files the terminal app
writes to disk, one record for each under its game's name, the instant's index
and the file's name, so both apps keep games in one format.
`Persistence.SerializeInstant` turns an instant into those files, by name, and
`Persistence.DeserializeInstant` reads it back. `Persistence.Json` is removed,
and the web app drops the games it kept before.
