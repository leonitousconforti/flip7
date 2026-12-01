---
default: minor
---

# Tidy the library

- `Deck.Random`, `Deck.Draw1`, `Deck.Draw3` and `Timeline.Simulate`, obsolete
  in favor of `Deck.RandomWith`, `Deck.Draw1With`, `Deck.Draw3With` and
  `Timeline.SimulateWith`, are removed.
- `Persistence.TimelineStore.Snapshot` answers a `Persistence.Snapshot` of the
  store's `Count`, `IsComplete` and `RoundEnds`, which finds rounds with its
  `RoundOf`, `NextRoundEnded` and `PrevRoundEnded`. The store's static
  functions of those names, and its `Count`, `IsComplete` and `RoundEnds`, are
  removed.
- `Card.All` lists every card once.
