---
default: patch
---

# Leave unread games out of the inference list's stats

A game picked in the inference list with no instant that can be read, such as
one whose first instant is still being written, counts among the games that
could not be read, as inference itself leaves it out, rather than as a game of
no rounds that pulls every average down.
