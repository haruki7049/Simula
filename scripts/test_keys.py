#!/usr/bin/env python3
"""Checks that the keys of a keyboard reach the game on the headless display server (`just test-keys`).

The engine tells nothing of the keys there: a keyboard is made with uinput and presses Super,
Shift and Escape, which quits the game, and the game has to quit with the exit code 0.
It needs a seat which no compositor holds (a tty, say), write access to /dev/uinput and
the patched Godot (GODOT=<that godot>), and is skipped, with the reason, without them.
Do not run it on a desktop: the keyboard is a real one for the compositor of the desktop.
"""

import os
import shutil
import signal
import subprocess
import sys
import tempfile
import time
from pathlib import Path

os.chdir(Path(__file__).resolve().parent.parent)


class Skipped(Exception):
    """The test cannot run here, which is not a failure."""


class Failed(Exception):
    """The test ran, and what it checks is not so."""


def press_keys(log: Path) -> None:
    """Makes a keyboard and presses Super, Shift and Escape, once the game has the keyboard."""
    from evdev import UInput
    from evdev import ecodes as e

    keys = [e.KEY_LEFTMETA, e.KEY_LEFTSHIFT, e.KEY_ESC]
    # udev takes a device for a keyboard (ID_INPUT_KEYBOARD), which libinput needs, only if it
    # has the keys of a real one, not just the three which are pressed
    with UInput({e.EV_KEY: list(range(1, 249))}, name="simula-test-keys") as keyboard:
        # libinput hears of the new device through udev, which takes a while: wait until the log
        # of the game says that it has the keyboard
        for _ in range(100):
            if "simula-test-keys: device is a keyboard" in log.read_text(
                errors="replace"
            ):
                break
            time.sleep(0.1)
        time.sleep(0.5)
        for key in keys:
            keyboard.write(e.EV_KEY, key, 1)
            keyboard.syn()
            time.sleep(0.05)
        for key in reversed(keys):
            keyboard.write(e.EV_KEY, key, 0)
            keyboard.syn()
            time.sleep(0.05)
        time.sleep(0.5)


def wait_for(game: subprocess.Popen, log: Path, pattern: str, seconds: int) -> bool:
    """Waits up to the seconds for the pattern to appear in the log, while the game runs."""
    for _ in range(seconds * 10):
        if pattern in log.read_text(errors="replace"):
            return True
        if game.poll() is not None:
            return False
        time.sleep(0.1)
    return False


def explain_failure(log: Path) -> None:
    """Keeps the log of the game, and says what it tells of the keyboard and of the seat."""
    kept = Path(os.environ.get("TMPDIR", "/tmp")) / "simula-test-keys.log"
    shutil.copy(log, kept)
    lines = kept.read_text(errors="replace").splitlines()
    interesting = ("simula-test-keys", "device key", "[libseat]", "Quit is pressed")
    print(f"--- the whole log of the game is in {kept} ---")
    print(
        "--- what the log says of the keyboard which the test made, and of the seat ---"
    )
    for number, line in [
        (n, l) for n, l in enumerate(lines, 1) if any(word in l for word in interesting)
    ][-30:]:
        print(f"{number}:{line}")
    print("--- end of the log of the game ---")
    print("\n".join(lines[-15:]))


def run(log: Path) -> subprocess.Popen:
    """Starts the game in a process group of its own, which is killed as a whole: libseat
    forks an embedded seatd from the game, which a kill of the game alone would leave behind."""
    # HSLIBINPUT_DEBUG: the log of libseat and libinput tells what became of the keyboard
    environment = {**os.environ, "SIMULA_DEBUG": "keys", "HSLIBINPUT_DEBUG": "1"}
    godot = os.environ.get("GODOT", "godot")
    with log.open("wb") as output:
        return subprocess.Popen(
            [
                godot,
                "--display-driver",
                "headless",
                "--rendering-driver",
                "vulkan",
                "--path",
                "./godot",
                "--xr-mode",
                "off",
                "--quit-after",
                "100000",
            ],
            env=environment,
            stdout=output,
            stderr=subprocess.STDOUT,
            start_new_session=True,
        )


def check(log: Path) -> None:
    if not os.access("/dev/uinput", os.W_OK):
        raise Skipped("/dev/uinput cannot be written, so no keyboard can be made")
    try:
        import evdev  # noqa: F401
    except ImportError:
        raise Skipped(
            "python3 with evdev is not found; enter the development shell"
        ) from None
    if os.environ.get("WAYLAND_DISPLAY") or os.environ.get("DISPLAY"):
        raise Skipped(
            "a display is set (WAYLAND_DISPLAY or DISPLAY): this is a desktop, whose compositor would take the keys; run it on a tty"
        )

    game = run(log)
    try:
        if not wait_for(game, log, "Listening on", 30):
            raise Failed("the game does not listen")
        refused = [
            line
            for line in log.read_text(errors="replace").splitlines()
            if "Could not open a seat" in line
        ]
        if refused:
            raise Skipped("no seat can be opened: " + "\n".join(refused))
        if not wait_for(
            game, log, "The keyboards of the seat are read with libinput", 5
        ):
            raise Failed("the game does not read the keyboards of the seat")
        press_keys(log)
        for _ in range(100):
            if game.poll() is not None:
                break
            time.sleep(0.1)
        if game.poll() is None:
            raise Failed(
                "the game is still running 10 seconds after Super, Shift and Escape"
            )
        if game.returncode != 0:
            raise Failed(f"the game quit with the exit code {game.returncode}")
        if "Quit is pressed" not in log.read_text(errors="replace"):
            raise Failed("the game quit, but not by Quit")
    finally:
        if game.poll() is None:
            try:
                os.killpg(game.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            game.wait()


def main() -> int:
    descriptor, name = tempfile.mkstemp()
    os.close(descriptor)
    log = Path(name)
    try:
        check(log)
    except Skipped as reason:
        print(f"test-keys: skipped: {reason}")
        return 0
    except Failed as reason:
        print(f"test-keys: FAILED: {reason}")
        explain_failure(log)
        return 1
    finally:
        log.unlink(missing_ok=True)
    print("test-keys: ok: Super, Shift and Escape quit the game with the exit code 0")
    return 0


if __name__ == "__main__":
    sys.exit(main())
