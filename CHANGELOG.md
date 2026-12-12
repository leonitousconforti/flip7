# Changelog
## 0.4.5 (2026-12-12)

### Fixes

#### Give the web app an icon

Browser tabs and bookmarks show the web app, and the pages about the game, with
the 7 card fanned over a second card, rather than the browser's blank page icon.

#### Show a loading screen while the web app starts

The web app says it is loading, with the spinner the app turns while it works,
from the first paint until .NET draws the menu, rather than leaving the page
blank while it downloads and starts. If .NET fails to download or start, the
page says why in its place.

## 0.4.4 (2026-12-12)

### Features

#### Count a game's instants with `Persistence.CountAsync`

`Persistence.CountAsync` counts the instants of a game kept, as
`Persistence.ReadTimeline` reads them: every instant from 0 up to the first
that is not kept. It reads none of them and asks whether only some 2 log2 n
are kept, so a program using the package can tell how far a game got without
reading it whole. Importing games adds the instants a game kept here is short
after counting them this way, rather than asking about every instant in turn.

## 0.4.3 (2026-12-06)

### Features

#### Export games

`flip7 export` lists the games recorded under `timelines/`, or another directory
given, and the menu's "export games" lists the games kept, each with who was
seated at it, to save any of them as a zip: Space picks a game, `a` picks them
all, and Enter exports those picked, or the one highlighted when none are. The
terminal app saves the zip into the downloads folder: on Linux, the one
`XDG_DOWNLOAD_DIR` names, in the environment or in `user-dirs.dirs`, and
otherwise Downloads in the home directory. The web app has the browser download
it. The zip keeps each game as the terminal app records it under `timelines/`,
so its games can be replayed once unzipped there.

The library's `Persistence.Zip.Make` makes the zip, so a program using the
package can zip games too, from wherever it reads them.

#### Import games

`flip7 import` lists the zips in the downloads folder, or opens the zip given,
and the menu's "import games" lists the zips at hand: on the web, the file
dialog and the zips dropped on the page. A zip's games are listed with who was
seated at each and what each is to the games kept: new, kept already, perhaps
under another name, kept but some instants short, played on differently, or
unreadable. Games are told apart by how they open, the players who draw first
and what they draw, rather than by name, so a game kept under another name on
another device is still the same game. Enter imports the games picked: a new
game is kept under its name, or a second later when another game has it, the
instants a game kept is short are added to it, and a game played on
differently is kept as a game of its own. New games and short ones start
picked.

The library's `Persistence.Zip.Open` opens the zip, reading only the files of
the games in it and refusing one too big to be a game's, and
`Persistence.Zip.Timelines` reads its games whole, so a program using the
package can take in games from a zip too.

#### Win rates from the timeline stats

`TimelineStats.WinRate` gives the share of the games a player sat at that they
won, with its standard error, from stats averaged over several games.
`TimelineStats.Total` adds up one of a player's counts kept by round, such as
their points, over every round of a game, or per game over several.

`TimelineStats.Stats.Won` now splits a tie for the most points evenly, so the
shares of a game's win add up to one, where every player tied for the most had
a whole win.

## 0.4.2 (2026-12-05)

### Features

#### Count a game's stats with the library

`TimelineStats` moves from the apps into the library, so a program using the
package can fold a game's timeline into its stats with `TimelineStats.Update`
and average several games' with `TimelineStats.Aggregate`: the rounds played,
each player's turns, aims, points, flip7s and busts by round, the rounds they
won, and whether they sat at the game and won it.

### Fixes

#### Deal modifier cards from the play editor on macOS, Linux and the web

The play editor deals the x2, +2, +4, +6 and +8 modifier cards for shift+1 to
shift+8 on macOS, Linux and the web, where the keys are reported as the
characters they type without the shift or the digit, so they dealt nothing
there. On Windows, `+` and `-` now work from the main keyboard as well as the
keypad.

## 0.4.1 (2026-12-04)

### Features

#### Continue a game from its instants

`Observation.ContinueWith` continues a game from the instants it has played so
far, as `Timeline.ContinueWith` does from a seating and the state of a round,
which it works out from them: the round, the turns everyone has taken in it,
who is still in it, who has finished, and the decks. Continued from the end of
a round it deals the next one, from a flip7 it scores the round, and a game
that is over continues with nothing.

### Fixes

#### Go to Flip7's source from an editor

The package carries its PDB beside the DLL, and the PDB names each source file
as the DLL names the declarations in it, so going to a definition in Flip7 from
an editor, Ionide in VS Code among them, opens the source the package was built
from through Source Link.

## 0.4.0 (2026-12-03)

### Breaking Changes

#### Target .NET 11

The package targets .NET 11 rather than .NET 10, so a project needs .NET 11 to
use it. The terminal app runs on .NET 11 too, as the web app already did.

## 0.3.6 (2026-12-03)

### Features

#### Catch a timeline store up on a backlog

`Persistence.TimelineStore.CatchUp` takes in the instants before an index as
soon as each is published, rather than one each ingest delay, such as the game
so far that a player joining partway through is sent all at once. The pace
resumes past them.

### Fixes

#### Leave unread games out of the inference list's stats

A game picked in the inference list with no instant that can be read, such as
one whose first instant is still being written, counts among the games that
could not be read, as inference itself leaves it out, rather than as a game of
no rounds that pulls every average down.

#### Page through the inference list by the games it shows

Page Up and Page Down in the list of games to run inference on move by the
seven games it shows, rather than by fifteen, which skipped games unseen.

## 0.3.5 (2026-12-02)

### Features

#### Build against FSharp.Core 11

The package builds against FSharp.Core 11.0.101, the first F# 11 release with
`Async.Await`, rather than 10.0.100, so projects that use it need FSharp.Core
11 or later.

Tasks are awaited with `Async.Await`, which raises a failed task's own
exception rather than wrapping it in an `AggregateException`, so a game the
terminal or the web app cannot read or write reports what went wrong rather
than "One or more errors occurred".

#### Delete games

`flip7 delete` lists the games recorded under `timelines/`, or another directory
given, each with who was seated at it, to delete any of them for good: Space
picks a game, `a` picks them all, and Enter deletes those picked, or the one
highlighted when none are, once `y` confirms it.

#### Keep games a file at a time through the host

`Mvu.Host` reads and writes the files an instant is kept in, rather than
instants: `Read` reads a `Persistence.InstantFile` of an instant of a game, its
event, deck, discards or a player's, or `None` when it is not kept, and `Write`
keeps one. Reading from a game that is not kept at all is an error. `Exists`,
`Keep` and `ReadGame` are gone: the apps read and keep games through the
`Persistence` functions over the host's `Read` and `Write`.

The `Persistence` functions take those readers and writers, a
`Persistence.InstantFileReader` and a `Persistence.InstantFileWriter`, rather
than directories, and `ExistsAsync` says whether an instant is kept. An
instant's event is written last, so once it can be read the whole instant can.
`TimelineStore` takes a reader in place of a directory. The library no longer
reads or writes directories itself.

Each app keeps its games in a module of its own. The terminal app's
`ConsolePersistence` keeps them on disk as before, staging each file and
renaming it into place, so the `.staging` directory is gone. The web app's
`BrowserPersistence` keeps each file as a record of its own in IndexedDB,
under its game's name, its instant's index and its name, so
`Persistence.Json` is removed, and the web app drops the games it kept before.

#### Open a menu

`flip7` with no subcommand, and the web app's page, open a menu to play,
simulate or replay a game, run inference on games kept, or delete some.

- Play and simulate start with a table to seat: type a person's name into a
  seat or seat Sage, a bot or nobody there to play, and name each player and
  pick how they play and aim to simulate.
- Replay lists the games kept, newest first, with who was seated at each, read
  off its first instant. Quitting a replay comes back to the list.
- Run inference and delete games open the views `flip7 inference` and
  `flip7 delete` open, and quitting them comes back to the menu.
- The web app's page only opens the menu: its address no longer plays,
  simulates, replays or deletes games, nor takes any parameters.
- `Play.Run` takes a table of `Play.Seat`s, which `Play.Lineup` deals from names
  and a seed as the command line does, and `Play.Check` and `Simulate.Check`
  check a table before it is played.

#### Run inference on recorded games

`flip7 inference` lists the games recorded under `timelines/`, or another
directory given, with who was seated at each, to pick some and read how
everyone plays in them. Below the list are the stats of the games picked: rounds
a game, and each player's games, wins, win rate, points, flip7s, busts and
decisions. Enter studies the games as Sage studies the games before its own and
shows each player's three likeliest strategies and targetings beside what they
were seated declaring. `Play.StudyOf` studies games as Sage does.

#### Tidy the library

- `Persistence.TimelineStore.Snapshot` answers a `Persistence.Snapshot` of the
  store's `Count`, `IsComplete` and `RoundEnds`, which finds rounds with its
  `RoundOf`, `NextRoundEnded` and `PrevRoundEnded`. The store's static
  functions of those names, and its `Count`, `IsComplete` and `RoundEnds`, are
  removed.
- `Card.All` lists every card once.

## 0.3.4 (2026-12-01)

### Features

#### Count busts, seats and wins in the timeline stats

`TimelineStats.Stats` counts how many times each player busted by round, who sat
at the game and who won it. Aggregated over several games, `Seated` and `Won`
become the share of the games each player sat at and won.

#### Read and delete whole games through the host

- `Mvu.Host.ReadGame` reads every instant of a game kept so far, which Sage's
  study now uses.
- `Mvu.Host.Delete` deletes a game. The terminal renames its directory out of
  the listing before deleting it, so a failed delete never lists half a game,
  and the browser deletes its instants in one IndexedDB transaction.
- `Mvu.run` returns the model a program finished on beside the subscription's
  handle.

## 0.3.3 (2026-12-01)

### Fixes

#### Run the web app from any static host

The web app isolates itself where the server doesn't send the
`Cross-Origin-Opener-Policy` and `Cross-Origin-Embedder-Policy` headers its
threads need: `coi-serviceworker.js` registers a service worker that adds them
and reloads the page. `flip7-web.zip` now runs from any static host over HTTPS,
such as GitHub Pages, which serves it at
<https://leonitousconforti.github.io/flip7/web/>.

## 0.3.2 (2026-11-30)

### Fixes

#### Release the web app

Each GitHub release attaches `flip7-web.zip`, the published `ui/web`: a static
site with the engine and Sage compiled ahead of time to WebAssembly, ready for
any host that sends the `Cross-Origin-Opener-Policy: same-origin` and
`Cross-Origin-Embedder-Policy: require-corp` headers.

## 0.3.1 (2026-11-30)

### Features

#### Read and write instants as JSON

`Persistence.Json.Serialize` turns an instant into JSON, and
`Persistence.Json.Deserialize` reads it back. The event, decks and hands are
arrays of the lines their own `Serialize` functions write, and each player is
an object with its name, strategy, targeting, firm score and hand. It uses
System.Text.Json's document types rather than reflection, so trimmed apps keep
it working.

### Fixes

#### Fit the play screen in 24 rows

The play screen was 25 rows tall, so in a 24 row terminal its top rule scrolled
out of view. It now fits, and the play editor no longer clears the screen before
every frame.

#### Play and simulate in a browser

`ui/web` runs play, simulate and replay in a browser on .NET's WebAssembly
runtime, with threads and ahead of time compilation, drawn on a canvas that
looks like the terminal app. The page's address picks the mode and players.
Games are kept in IndexedDB, where every tab of the site can replay or study
them.

#### Move the terminal app to ui/terminal

The terminal app's project moves to `ui/terminal`, beside the library in `ui`
that holds play, replay and simulate, so it runs with `dotnet run --project
ui/terminal`.

## 0.3.0 (2026-11-30)

### Breaking Changes

#### Stop shipping F# sources for Fable

The package no longer carries its F# sources under `fable/`, so Fable can no
longer compile it. Use the assembly instead, which also runs in a browser on
.NET's WebAssembly runtime.

### Features

#### Open a `TimelineStore` over any storage

`TimelineStore`'s primary constructor now takes the two functions it reads a
timeline through: `exists`, whether the instant at an index has been published
yet, and `read`, which reads it. The directory constructor stays and passes the
disk versions. The store outlives functions that throw: an `exists` that throws
is asked again at the next look, and a `read` that throws reports that instant
as an error.

### Fixes

#### Read a strategy or targeting float with `Double.TryParse` alone

Strategy and targeting strings now also read a float with a leading plus sign,
such as `+0.5`, and NaN and Infinity in any case, such as `nan`. Everything
else they refused before is still refused.

## 0.2.0 (2026-11-28)

### Breaking Changes

#### Record whom a deal3's second chances are passed on to

`Event.Dealt3` has a fourth field, `Passed`: whom each second chance the target
flipped while already holding one was passed on to, in the order they were
passed. A second chance nobody could take is discarded and not listed. The
engine fills it in, so a timeline now shows which of two second chances passed
during one deal3 went first, which decides who could take the second.

A deal3's caption ends with whom its second chances went to, as in "passing
SecondChance to Carol then Dave". A saved deal3 lists its cards as before, then
a `passed: <name>` line for each second chance passed on. A deal3 saved by an
earlier version reads back as passing none on.

#### Observe both second chances a deal3 passes on, and make the scan's turn and round internal

`Observation.Observe` now gives the aims of both second chances a deal3's
target passes on during its flips, read from the deal3's `Passed`, where it
used to give neither. A single pass is read from `Passed` too, instead of from
who holds a second chance after the deal3, so a deal3 saved by an earlier
version, which records no passes, gives no aim for a second chance passed
during its flips.

`Observation.TurnsTaken` and `Observation.RoundOf` are now internal.

### Features

#### Write floats and draw from `System.Random.Shared` under Fable as on .NET

Under Fable, strategy and targeting strings now write their floats as .NET's
`ToString("R")` does, -0 and exponents included, and the obsolete helpers that
draw from `System.Random.Shared` compile too. Compiling the package with Fable
needs Fable 5.27.0 or later.

#### Add `Oracle` and `Sage`

`Oracle` recovers the seed of the `System.Random` a game was dealt with from its
timeline alone, usually within the first dozen cards, without knowing anyone's
strategy. It is immutable and takes one instant at a time, and once it has
pinned the seed it gives a `Random` wound to where the game stands, from which
`Timeline.ContinueWith` plays the rest of the game again.

`Sage` plays one game for a protagonist and any supporters, answering for their
seats, which a table seats as `Custom` and `ChoosesExternally` under their names
and registers from `Sage.Strategies` with `Strategy.addHitOrStandStrategy` and
`addTargetingStrategy`. It models every player by name, from a `Study` of
earlier timelines that any number of Sages can share and from every decision and
aim the game shows it, and recovers the game's seed with an `Oracle` as it goes.
Once the seed is pinned it replays the rest of the game with everyone on their
most likely strategy and aim, searches for answers that win it, and plays them
for as long as the game goes as the replay did. It follows the game only
through the game so far its seats' questions come with. A Sage carries what it
studied into its game as the next of the study's sitting, and scores its game
over the study's grids. Like `Lookahead`, `Oracle` and `Sage` are .NET only.

The terminal app seats Sage in the first seat the humans leave open and bots in
the rest, each of which always plays the same strategy under the same name, so
that studying by name learns each bot. Before the game Sage studies the games
under `timelines/` in the order they were played, a day at a time, concluding
every day before today, and when the game ends it prints what it made of how
each person plays and aims. Every game is dealt from a `Random` fresh from its
seed; without `--seed`, one is drawn and printed at the end.

### Fixes

#### A complete `TimelineStore` with no ingest delay goes idle

A `TimelineStore` with no ingest delay, such as the one the terminal app opens
at `--pace 0`, no longer keeps a core busy once the game it tails is complete.
It used to keep waking as fast as it could for as long as it was open, with
nothing left to ingest; once it has ingested the instant that ends the game it
now waits, and only the viewer wakes it. While the game is still unfinished it
looks for the next instant as fast as it can, as before. A store whose ingest
delay is longer than `Int32.MaxValue` milliseconds no longer keeps a core busy
either, and disposing a store as it starts a read no longer raises
`ObjectDisposedException` in its agent.

## 0.1.2 (2026-10-21)

### Features

#### Model how players aim and take sides, and study earlier games

An `Observation` now records aims as well as hit-or-stand decisions: its
`Choice` is `Choice1Of2` for a decision and `Choice2Of2` for an aim, and
`Observe` returns every observation an instant makes. A `PlayerModel` now holds
how a player aims as well as how they play, in `TargetingPosterior` beside
`StrategyPosterior`, and `MostLikely` gives a strategy and a targeting.
`Likelihood` takes a targeting beside the strategy. `Evidence` replaces
`EvidenceWith`, scoring a player's observations over a grid of strategies, such
as `Inference.DefaultStrategyCandidates`, which was `DefaultCandidates`, and a
grid of targeting policies, such as the new
`Inference.DefaultTargetingCandidates`, at a given probability of each choice
out of character. `Fit`, `FitWith`, `Accuracy` and `SampleWith` are gone.

A `Study` holds what earlier games showed of each player, by name:
`Study.OfTimelines` studies timelines over the default grids,
`Study.OfTimelinesWith` over a grid of strategies and a grid of targeting
policies of one's own, such as the default grids together with what a table is
known to play, and `Study.ModelOf` gives what it makes of a player.

The sides a player takes are carried from game to game rather than pooled:
`Inference.Carry` carries a player's evidence into the next game of a sitting,
such as a day's games, keeping the sides they took with a given probability,
and `Inference.Conclude` ends a sitting, forgetting the sides and keeping how
they otherwise aim. A `Study` takes its games as one sitting, carrying sides
from each game into the next with probability 0.8; `Study.ContinueWith`
studies more games onto one, at a given probability of each choice out of
character, and `Study.Conclude` ends its sitting.

`Targeting.TakesSides` is a new targeting policy: it favours a player, opposes
one, or both, and otherwise aims by the targeting it holds, nesting at most
three deep, written like
`TakesSides for "Carol" against "Bob" otherwise PlaysSpitefully`. The engine
plays it like any other, and Inference fits it over the names a player is seen
aiming at.

Fixes:

- `Simulation.probabilityToBust` reads the discards reshuffled once the deck
  runs out, as `Simulation.expectedValueOfHit` already did, instead of returning
  0.
- `Lookahead` passes on a second second chance drawn onto a hand that holds one,
  as the engine does, instead of keeping it as extra cover.
- After an `Edited` instant, `Observation` counts everyone still in the round as
  having taken as many turns as the asker had, as the play editor continues the
  game.
- Drawing when the deck and the discards are both empty raises an
  `InvalidOperationException` instead of looping forever.
- `Strategy.TryParse` returns None for a count that does not fit a `uint`, such
  as `HitUntilScore -1`, instead of raising `OverflowException`.
- `Deck.TryDeserialize` returns None for any deck `Deck.Serialize` would not
  write, instead of raising or reading it anyway.
- A `TimelineStore` that reads an instant before ingesting it no longer caches
  it twice, which let the cache grow past its capacity.

## 0.1.1 (2026-10-15)

### Features

#### Compile with Fable

The package carries its F# sources, so Fable can compile it to JavaScript.
`Lookahead` and `Persistence` stay .NET only, as do the obsolete helpers that
draw from `System.Random.Shared`.

## 0.1.0 (2026-10-14)

### Breaking Changes

#### Initial release

`Flip7`: the card game Flip 7 for .NET 10. A rules engine for the official
rules and FAQ that plays whole games as lazy timelines, one instant per event,
with persistence of timelines to disk; the exact probability that the next card
busts a hand and the expected value of hitting it; `Lookahead`, an exact search
of whether to hit with any number of cards of sight; strategies from simple
thresholds to `MaximizesExpectedValue` and `PlaysLikeAHuman`, with targeting
policies for action cards; and `Inference`, which fits a posterior over the
strategies to the decisions a player was seen making.

The terminal app, attached to the release as a single self-contained executable
for Linux, macOS on Intel and Apple silicon, and Windows: play a game against
the strategies, simulate one and scrub through it as it unfolds, or replay a
recorded one.
