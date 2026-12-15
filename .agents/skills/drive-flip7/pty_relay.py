"""Runs a command in an 80 by 24 pseudo-terminal and relays its bytes: what
arrives on stdin reaches the command as typed keys, and everything the command
draws leaves on stdout. players.ts runs the terminal app through this, since
Node cannot open a pseudo-terminal without a native package.

usage: python3 -I pty_relay.py <command> [arguments...]

The exit code is the command's. Closing stdin, SIGTERM or SIGINT kills it.
"""

import fcntl
import os
import pty
import select
import signal
import struct
import sys
import termios

pid, terminal = pty.fork()

if pid == 0:
    # .NET writes no cursor moves for a terminal it doesn't know
    os.environ["TERM"] = "xterm-256color"
    os.execvp(sys.argv[1], sys.argv[1:])

# The terminal app's Debug build asserts a window of 80 by 24
fcntl.ioctl(terminal, termios.TIOCSWINSZ, struct.pack("HHHH", 24, 80, 0, 0))


def kill(*_):
    try:
        os.kill(pid, signal.SIGKILL)
    except ProcessLookupError:
        pass


signal.signal(signal.SIGTERM, kill)
signal.signal(signal.SIGINT, kill)

keys = sys.stdin.fileno()
inputs = [terminal, keys]

while True:
    ready, _, _ = select.select(inputs, [], [])

    if keys in ready:
        typed = os.read(keys, 65536)
        if not typed:
            inputs.remove(keys)
            kill()
        else:
            try:
                os.write(terminal, typed)
            except OSError:
                # Keys typed after the command has exited
                pass

    if terminal in ready:
        try:
            drawn = os.read(terminal, 65536)
        except OSError:
            # The command has exited and closed its end
            break
        if not drawn:
            break
        sys.stdout.buffer.write(drawn)
        sys.stdout.buffer.flush()

_, status = os.waitpid(pid, 0)
sys.exit(os.waitstatus_to_exitcode(status))
