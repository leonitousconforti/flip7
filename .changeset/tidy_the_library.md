---
default: minor
---

# Tidy the library

- `Persistence.TimelineStore.Snapshot` answers a `Persistence.Snapshot` of the
  store's `Count`, `IsComplete` and `RoundEnds`, which finds rounds with its
  `RoundOf`, `NextRoundEnded` and `PrevRoundEnded`. The store's static
  functions of those names, and its `Count`, `IsComplete` and `RoundEnds`, are
  removed.
- `Card.All` lists every card once.
