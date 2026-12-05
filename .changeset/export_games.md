---
default: minor
---

# Export games

`flip7 export` lists the games recorded under `timelines/`, or another directory
given, and the menu's "export games" lists the games kept, each with who was
seated at it, to save any of them as a zip: Space picks a game, `a` picks them
all, and Enter exports those picked, or the one highlighted when none are. The
terminal app saves the zip into the downloads folder: on Linux, the one
`XDG_DOWNLOAD_DIR` names, in the environment or in `user-dirs.dirs`, and
otherwise Downloads in the home directory. The web app has the browser download
it. The zip keeps each game as the terminal app records it under `timelines/`,
so its games can be replayed once unzipped there.

The library's `Persistence.Zip.Make` makes the zip, so a program using the
package can zip games too, from wherever it reads them.
