---
default: minor
---

# Continue a game

`flip7 continue` lists the games recorded under `timelines/`, or another
directory given, that were played at a table and stopped short of their end,
and the menu's "continue a game" lists those kept: each with who was seated at
it, and under the list, everyone's points where the one highlighted stopped.
Enter plays it on from the last instant kept, at the same table: people are
asked at their turns again, Sage studies every other game played here and
follows this one from its start, and the bots play as they did. Once the cards
dealt so far pin the seed the game was dealt from, it goes on dealing the very
cards it would have dealt had it never stopped. A game stopped within its first
few cards, or edited, deals on from a fresh seed.
