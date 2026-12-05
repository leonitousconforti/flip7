---
default: minor
---

# Benchmark an F# strategy file

"benchmark a strategy" in the menu of the terminal and web apps, and
`flip7 benchmark <file>`, compile an F# script that defines `hitOrStand`, and
may define `target` to aim its action cards, and play it at four tables: heads
up against expected value play, four of the app's bots, four people from bold
to cautious, and three expected value players. Every deal is played twice from
one seed and with the file's seat at one place, by the file and then by
expected value play aiming spitefully, so each table shows how much more often
the file wins on the very same deals, with the standard error of that edge,
and the points, flip7s, busts and decisions the seat makes a game when played
each way. `strategies/careful.fsx` is an example. The web app downloads the
compiler only once a file is opened.

The menu takes the file as an upload: in the terminal, an F# script saved in
the downloads, and in the web app, one chosen in a file dialog or dropped on
the page.

`Benchmark` in the library plays a deal twice that way and tallies the edge and
each side's `TimelineStats`. `TimelineStats.Stats.Won` now splits a tie for the
most points evenly, so the shares of a game's win add up to one.
