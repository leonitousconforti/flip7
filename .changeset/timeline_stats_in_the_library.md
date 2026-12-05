---
default: minor
---

# Count a game's stats with the library

`TimelineStats` moves from the apps into the library, so a program using the
package can fold a game's timeline into its stats with `TimelineStats.Update`
and average several games' with `TimelineStats.Aggregate`: the rounds played,
each player's turns, aims, points, flip7s and busts by round, the rounds they
won, and whether they sat at the game and won it.
