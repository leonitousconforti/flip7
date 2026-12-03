---
default: minor
---

# Continue a game from its instants

`Observation.ContinueWith` continues a game from the instants it has played so
far, as `Timeline.ContinueWith` does from a seating and the state of a round,
which it works out from them: the round, the turns everyone has taken in it,
who is still in it, who has finished, and the decks. Continued from the end of
a round it deals the next one, from a flip7 it scores the round, and a game
that is over continues with nothing.
