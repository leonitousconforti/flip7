---
default: minor
---

# Win rates from the timeline stats

`TimelineStats.WinRate` gives the share of the games a player sat at that they
won, with its standard error, from stats averaged over several games.
`TimelineStats.Total` adds up one of a player's counts kept by round, such as
their points, over every round of a game, or per game over several.

`TimelineStats.Stats.Won` now splits a tie for the most points evenly, so the
shares of a game's win add up to one, where every player tied for the most had
a whole win.
