---
default: patch
---

# Play and simulate in a browser

`ui/web` runs play, simulate and replay in a browser on .NET's WebAssembly
runtime, with threads and ahead of time compilation, drawn on a canvas that
looks like the terminal app. The page's address picks the mode and players.
Games are kept in IndexedDB, where every tab of the site can replay or study
them. `Persistence.InstantFiles` and `Persistence.InstantOfFiles` turn an
instant into the files it is kept as and back.
