---
default: minor
---

# Open a menu

`flip7` with no subcommand, and the web app's page, open a menu to play,
simulate or replay a game, run inference on games kept, or delete some.

- Play and simulate start with a table to seat: type a person's name into a
  seat or seat Sage, a bot or nobody there to play, and name each player and
  pick how they play and aim to simulate.
- Replay lists the games kept, newest first, with who was seated at each, read
  off its first instant. Quitting a replay comes back to the list.
- Run inference and delete games open the views `flip7 inference` and
  `flip7 delete` open, and quitting them comes back to the menu.
- The web app's page only opens the menu: its address no longer plays,
  simulates, replays or deletes games, nor takes a `seed`. `pace` and
  `cacheCapacity` still work.
- `Play.Run` takes a table of `Play.Seat`s, which `Play.Lineup` deals from names
  and a seed as the command line does, and `Play.Check` and `Simulate.Check`
  check a table before it is played.
