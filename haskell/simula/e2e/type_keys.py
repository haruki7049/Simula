#!/usr/bin/env python3
"""Types keys into a Wayland compositor with `zwp_virtual_keyboard_v1`, for the end-to-end tests.

The tests run the game as a client of cage, which has no keyboard, and the keys which an input
method is to hear have to come from somewhere. This is a client of cage which makes a virtual
keyboard, gives it the `us` keymap, and presses the keys it is told to, as a keyboard would.

usage: type_keys.py SOCKET KEY...

SOCKET is the path of the socket of the compositor which the game runs under. A KEY is a name
(`h`, `enter`, `space`), or modifiers and a name joined with plus signs (`ctrl+shift+space`), which
are pressed in turn and let go of in the opposite order. `sleep:2` waits for two seconds. It speaks
the protocol itself, so it needs nothing but Python and `xkbcli` (of libxkbcommon), which makes the
keymap.
"""

import array
import socket
import struct
import subprocess
import sys
import tempfile
import time

# The codes of Linux (linux/input-event-codes.h) of the keys which the tests press
KEYS = {
    **dict(zip("1234567890", range(2, 12), strict=True)),
    **dict(zip("qwertyuiop", range(16, 26), strict=True)),
    **dict(zip("asdfghjkl", range(30, 39), strict=True)),
    **dict(zip("zxcvbnm", range(44, 51), strict=True)),
    "esc": 1,
    "enter": 28,
    "space": 57,
}

# The keys which are held while another is pressed, and the bit which each sets in the modifiers
MODIFIERS = {
    "shift": (42, 1),
    "ctrl": (29, 4),
    "alt": (56, 8),
    "super": (125, 64),
}

PRESSED, RELEASED = 1, 0


def string(text: str) -> bytes:
    """A string argument of the protocol: its length, itself, a zero, and padding to four bytes."""
    data = text.encode() + b"\0"
    return struct.pack("<I", len(data)) + data + b"\0" * (-len(data) % 4)


class Connection:
    """The wire of Wayland: messages are an object, a size with an opcode, and arguments."""

    def __init__(self, path: str) -> None:
        self.socket = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        self.socket.connect(path)
        self.pending = b""

    def send(
        self, obj: int, opcode: int, payload: bytes = b"", fd: int | None = None
    ) -> None:
        message = struct.pack("<II", obj, ((8 + len(payload)) << 16) | opcode) + payload
        if fd is None:
            self.socket.sendall(message)
        else:
            descriptors = array.array("i", [fd])
            self.socket.sendmsg(
                [message], [(socket.SOL_SOCKET, socket.SCM_RIGHTS, descriptors)]
            )

    def events(self):
        """Yields (object, opcode, arguments) of the messages of the compositor, as they come."""
        while True:
            while len(self.pending) >= 8:
                obj, header = struct.unpack("<II", self.pending[:8])
                size, opcode = header >> 16, header & 0xFFFF
                if len(self.pending) < size:
                    break
                body, self.pending = self.pending[8:size], self.pending[size:]
                yield obj, opcode, body
            data = self.socket.recv(65536)
            if not data:
                return
            self.pending += data


DISPLAY, REGISTRY, CALLBACK, SEAT, MANAGER, KEYBOARD = 1, 2, 3, 4, 5, 6


def find_globals(wire: Connection) -> dict[str, int]:
    """Asks for the globals of the compositor, and returns the names which it gave them."""
    wire.send(DISPLAY, 1, struct.pack("<I", REGISTRY))  # get_registry
    wire.send(DISPLAY, 0, struct.pack("<I", CALLBACK))  # sync
    found: dict[str, int] = {}
    for obj, opcode, body in wire.events():
        if obj == REGISTRY and opcode == 0:  # global
            (name,) = struct.unpack("<I", body[:4])
            (length,) = struct.unpack("<I", body[4:8])
            found[body[8 : 8 + length - 1].decode()] = name
        elif obj == CALLBACK:  # done
            break
    return found


def bind(wire: Connection, name: int, interface: str, new_id: int) -> None:
    wire.send(
        REGISTRY,
        0,
        struct.pack("<I", name) + string(interface) + struct.pack("<II", 1, new_id),
    )


def make_keyboard(wire: Connection) -> None:
    """Makes the virtual keyboard, and gives it the keymap of the `us` layout."""
    found = find_globals(wire)
    bind(wire, found["wl_seat"], "wl_seat", SEAT)
    bind(
        wire,
        found["zwp_virtual_keyboard_manager_v1"],
        "zwp_virtual_keyboard_manager_v1",
        MANAGER,
    )
    wire.send(MANAGER, 0, struct.pack("<II", SEAT, KEYBOARD))  # create_virtual_keyboard
    keymap = (
        subprocess.run(
            ["xkbcli", "compile-keymap", "--layout", "us"],
            capture_output=True,
            check=True,
        ).stdout
        + b"\0"
    )
    with tempfile.TemporaryFile() as file:
        file.write(keymap)
        file.flush()
        # keymap: the format (xkb_v1), the file and its size
        wire.send(KEYBOARD, 0, struct.pack("<II", 1, len(keymap)), fd=file.fileno())


class Typist:
    def __init__(self, wire: Connection) -> None:
        self.wire = wire
        self.time = int(time.monotonic() * 1000) & 0xFFFFFFFF

    def key(self, code: int, state: int) -> None:
        self.time = (self.time + 20) & 0xFFFFFFFF
        self.wire.send(KEYBOARD, 1, struct.pack("<III", self.time, code, state))
        time.sleep(0.05)

    def modifiers(self, mask: int) -> None:
        self.wire.send(KEYBOARD, 2, struct.pack("<IIII", mask, 0, 0, 0))
        time.sleep(0.02)

    def press(self, combination: str) -> None:
        """Presses the modifiers, taps the key, and lets go of the modifiers."""
        *held, name = combination.lower().split("+")
        mask = 0
        for modifier in held:
            code, bit = MODIFIERS[modifier]
            self.key(code, PRESSED)
            mask |= bit
            self.modifiers(mask)
        self.key(KEYS[name], PRESSED)
        self.key(KEYS[name], RELEASED)
        for modifier in reversed(held):
            code, bit = MODIFIERS[modifier]
            self.key(code, RELEASED)
            mask &= ~bit
            self.modifiers(mask)
        time.sleep(0.1)


def main() -> None:
    wire = Connection(sys.argv[1])
    make_keyboard(wire)
    typist = Typist(wire)
    # The compositor takes the keyboard in before the first key
    time.sleep(0.5)
    for combination in sys.argv[2:]:
        if combination.startswith("sleep:"):
            time.sleep(float(combination.removeprefix("sleep:")))
        else:
            typist.press(combination)
    # What the compositor has not read yet is lost with the connection
    time.sleep(0.5)


if __name__ == "__main__":
    main()
