---
default: minor
---

# Play across devices

A table can seat guests who play at other devices, in the terminal app or the
web app, with no server between them: the apps connect over WebRTC, the
terminal's through SIPSorcery, set up by codes the players copy and paste.

- The menu's play form seats a guest as it does a person, and
  `flip7 play You --invite Ann` invites one from the command line. A lobby shows
  each guest's invite, a link to the web app, and takes the reply they send
  back.
- A guest opens the link, chooses join a game in the menu, or runs
  `flip7 join`, and pastes the invite there.
- The device that invites deals the game and sends every instant to every
  guest, so each device keeps the whole game. A guest who leaves is replaced
  by a bot, and the guests are told when the host leaves.
- `Play.Seat.Guest` seats a guest, `Play.Join` joins a table, and
  `Play.Run` returns no seed when the lobby is left before the game is dealt.
