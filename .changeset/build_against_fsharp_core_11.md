---
default: minor
---

# Build against FSharp.Core 11

The package builds against FSharp.Core 11.0.101, the first F# 11 release with
`Async.Await`, rather than 10.0.100, so projects that use it need FSharp.Core
11 or later.

Tasks are awaited with `Async.Await`, which raises a failed task's own
exception rather than wrapping it in an `AggregateException`, so a game the
terminal or the web app cannot read or write reports what went wrong rather
than "One or more errors occurred".
