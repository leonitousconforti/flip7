---
default: minor
---

# Read and write instants as JSON

`Persistence.Json.Serialize` turns an instant into JSON, and
`Persistence.Json.Deserialize` reads it back. The event, decks and hands are
arrays of the lines their own `Serialize` functions write, and each player is
an object with its name, strategy, targeting, firm score and hand. It uses
System.Text.Json's document types rather than reflection, so trimmed apps keep
it working.
