---
default: minor
---

# Import games

`flip7 import` lists the zips in the downloads folder, or opens the zip given,
and the menu's "import games" lists the zips at hand: on the web, the file
dialog and the zips dropped on the page. A zip's games are listed with who was
seated at each and what each is to the games kept: new, kept already, perhaps
under another name, kept but some instants short, played on differently, or
unreadable. Games are told apart by how they open, the players who draw first
and what they draw, rather than by name, so a game kept under another name on
another device is still the same game. Enter imports the games picked: a new
game is kept under its name, or a second later when another game has it, the
instants a game kept is short are added to it, and a game played on
differently is kept as a game of its own. New games and short ones start
picked.

The library's `Persistence.Zip.Open` opens the zip, reading only the files of
the games in it and refusing one too big to be a game's, and
`Persistence.Zip.Timelines` reads its games whole, so a program using the
package can take in games from a zip too.
