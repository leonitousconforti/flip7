---
default: minor
---

# Read and delete whole games through the host

- `Mvu.Host.ReadGame` reads every instant of a game kept so far, which Sage's
  study now uses.
- `Mvu.Host.Delete` deletes a game. The terminal renames its directory out of
  the listing before deleting it, so a failed delete never lists half a game,
  and the browser deletes its instants in one IndexedDB transaction.
- `Mvu.run` returns the model a program finished on beside the subscription's
  handle.
