---
default: minor
---

# Count a game's instants with `Persistence.CountAsync`

`Persistence.CountAsync` counts the instants of a game kept, as
`Persistence.ReadTimeline` reads them: every instant from 0 up to the first
that is not kept. It reads none of them and asks whether only some 2 log2 n
are kept, so a program using the package can tell how far a game got without
reading it whole. Importing games adds the instants a game kept here is short
after counting them this way, rather than asking about every instant in turn.
