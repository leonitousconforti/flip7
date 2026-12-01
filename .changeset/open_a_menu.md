---
default: minor
---

# Open a menu

`flip7` with no subcommand, and the web app's page with no address parameters,
open a menu to play, simulate or replay a game, or run inference on games kept.

- Play and simulate start with a table to seat: type a person's name into a
  seat or seat Sage, a bot or nobody there to play, and name each player and
  pick how they play and aim to simulate.
- Replay lists the games kept, newest first, with who was seated at each, read
  off its first instant. Quitting a replay comes back to the list.
- Run inference lists them too, with the stats of the games picked: rounds a
  game, and each player's games, wins, win rate, points, flip7s, busts and
  decisions. It then shows each player's three likeliest strategies and
  targetings, studied as Sage studies the games before its own.
- The web app no longer simulates a game when the address names nobody;
  `?player=` still does.
- `Play.Run` takes a table of `Play.Seat`s, which `Play.Lineup` deals from names
  and a seed as the command line does, and `Play.Check` and `Simulate.Check`
  check a table before it is played. `Play.StudyOf` studies games as Sage does.
