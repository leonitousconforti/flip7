---
default: minor
---

# Catch a timeline store up on a backlog

`Persistence.TimelineStore.CatchUp` takes in the instants before an index as
soon as each is published, rather than one each ingest delay, such as the game
so far that a player joining partway through is sent all at once. The pace
resumes past them.
