# Flip7

In this press your luck game, be the first player to score 200 points to win.
You score points based on the total number value of the cards in front of you.
The more valuable a card is, the more copies of that card there are in the deck.
If you can successfully Flip 7 unique Number cards into your line, you
automatically end the round for everyone and score 15 bonus points. However, if
you ever draw a second card with the same number as one already in your line,
you bust and are out of the round, scoring nothing.

Run `dotnet run --project ui/terminal` for the menu: play a game against the AIs,
simulate one with scripted strategies, replay a recorded game, run inference on
recorded games to read how everyone plays, or delete recorded games. Each also
runs straight from the command line, as below, and each is best suited with a
80x24 terminal.

## Play

![Playing a hand: the game stops at your turn, then the editor's deck
distributions and card entry, a bust and undo, then hitting and
standing](media/play.gif)

Run `dotnet run --project ui/terminal -- play You "A Friend"` to take a seat;
AIs fill the rest. The dealer runs and the game stops at each of your turns,
showing your points in hand, your bust probability, and the expected value of
hitting. Press `h` to hit, `s` to stand, or `e` to open the editor and reconcile
the table: move the cursor along the deck's pdf/cdf sparklines with the arrow
keys to read the exact probability of drawing any card, use `+`/`-` to move a
copy between the deck and the discards, and rotate onto a player to deal or take
back their cards (`0`-`9`, `x`/`e`/`t` for 10/11/12, shift for the modifier
cards, and `s`/`d`/`f` for Second Chance, Deal3, and Freeze); `?` opens the full
key reference. Pass one to five names to seat that many humans, and `--seed`
with the same names in the same order to be dealt the same lineup and first
cards again; without it a seed is drawn, and printed when you quit or the game
ends. From the menu you seat the table yourself instead: type a person's name
into a seat, or use the left and right arrows to seat Sage, one of the bots, or
nobody there. Games are written under `timelines/`, so they can be replayed
later.

On the command line the first open seat goes to Sage, so a table of five humans
has none, and the rest to bots drawn from ten. Each bot always plays the same
strategy under the same name, so no human may take a bot's name or Sage's,
regardless of case.
Before the game Sage studies every game played under `timelines/`, and the
current one as it goes, to model by name how everyone plays and whom they aim
their action cards at, so it learns each bot as well as each of you. It skips
simulated games, which seat no human, and any game that seats a bot's name on a
strategy other than that bot's, as games played before each bot kept its name
do. It works out the game's seed from the cards it sees, usually within the
first round, and from then on plans its play knowing the cards to come: it
replays the rest of the game with everyone else playing as it modelled them,
plays the line that went best for it, and plans again whenever the game strays
from that line or you edit the table. Until it has the seed it plays for
expected value. When you quit or the game ends, it tells you what it made of
how you play and whom you aim at. Dealt a game again, Sage may play it
differently, having studied more games since, the first deal among them, and
once anyone plays differently the cards that follow differ too.

## Simulate and replay

![Timeline replay: scrubbing instant by instant, jumping between rounds, and the
game-over caption at the end](media/replay.gif)

Run `dotnet run --project ui/terminal -- simulate --player Alice --player Bob
--player Chloe --player Dave --player Eve` to play a full game to 200 points
(each player is given a strategy and a targeting policy, optionally written as
`--player "Alice,HitUntilScore 25,PlaysSpitefully"`) and scrub through it as it
unfolds. The left and right arrows step instant by instant, up and down jump
between rounds, Home and End snap to the ends, and the final instant names the
winner. From the menu, name each player and step through how they play and aim
with the arrow keys, Page Up and Page Down jumping a kind at a time. Simulated
games are written under `timelines/`, so `dotnet run --project ui/terminal --
replay <directory>` reopens one later, and the menu's replay lists them, newest
first, with who was seated at each: Enter replays the one picked, and quitting
the replay comes back to the list.

## Inference

The menu's run inference, like `dotnet run --project ui/terminal -- inference`,
lists the games under `timelines/` too. Space picks a game and `a` picks them
all, and below the list are the stats of the games picked: how many rounds a
game lasted, and for each player the games they sat at and won, their win rate,
and their points, flip7s, busts and decisions per game. Enter reads how everyone
plays in them, as Sage studies the games played before its own: for each player,
the three strategies that best explain their decisions to hit or stand and the
three targetings that best explain whom they aim at, beside what they were
seated declaring, if anything.

## Delete games

The menu's delete games, like `dotnet run --project ui/terminal -- delete`,
lists the games under `timelines/`, newest first, with who was seated at each.
Space picks a game and `a` picks them all, and Enter deletes those picked, or
the one highlighted when none are, once `y` confirms it.

## In a browser

`ui/web` runs the menu and everything in it in a browser, drawn on a canvas, with
the engine and Sage compiled to WebAssembly on a thread per core. Each push to
main publishes it to <https://leonitousconforti.github.io/flip7/web/>. Run
`dotnet run --project ui/web` and open the address it prints in Chrome. The
address alone opens the menu. `?play=You&play=A%20Friend` takes seats at a table
straight away, `?player=Alice,HitUntilScore%2025,PlaysSpitefully` simulates a
game with each player given seated, and `seed`, `pace` and `cacheCapacity` work
as in the terminal app.

Games are kept in the browser's IndexedDB, which every tab of the site shares, so
Sage studies the games played in any tab. `?replay=<game>` replays one, following
it while another tab still plays it, and `?delete` lists them to delete any.

`dotnet run` interprets the .NET code, which is several times slower than
`dotnet publish ui/web -c Release`, which compiles it ahead of time into
`ui/web/bin/Release/net11.0/publish/wwwroot` and needs the `wasm-tools` workload
(`dotnet workload install wasm-tools`). Each release attaches that folder as
`flip7-web.zip`. The page runs threads, which need it cross-origin isolated by
the headers `Cross-Origin-Opener-Policy: same-origin` and
`Cross-Origin-Embedder-Policy: require-corp`. Where the server doesn't send them,
as GitHub Pages can't, `coi-serviceworker.js` registers a service worker that
adds them and reloads the page, so any static host over HTTPS serves it.

The page's scripts are TypeScript, next to its F# in `ui/web`. The build
compiles them into `ui/web/wwwroot` through the `Microsoft.TypeScript.MSBuild`
package, whose compiler runs on Node, so building `ui/web` needs `node` on the
path. The flake's dev shell provides it. The terminal is drawn by xterm.js,
which the build restores from npm into `ui/web/wwwroot/lib` with LibMan, as
`ui/web/libman.json` lists.

While working on the page, `dotnet watch --no-hot-reload --project ui/web` serves
it like `dotnet run` and rebuilds it whenever its F#, its TypeScript or
`index.html` changes, and the open page reloads itself. F# can't be hot
reloaded, so every F# change restarts the page anyway, and with hot reload on
`dotnet watch` would not rebuild for the TypeScript. A reload starts a new game,
so keep `seed` in the address to deal the same one again.
