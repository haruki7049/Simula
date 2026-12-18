#!/usr/bin/env python3
"""Shows the windows of real Wayland clients with a real GPU, and checks that they are drawn (`just smoke-gpu`).

It opens a window of the game on the desktop and needs a GPU, so it cannot run in CI. Clients:
foot (shared memory), vkcube (a DMA-BUF of Vulkan), es2gears_wayland (a DMA-BUF of OpenGL ES),
and both again with the DMA-BUFs copied through the CPU. Each is recorded as a sequence of PNG
files, and the pictures are compared: with a window and without, and, for the clients which move,
now and a little later. A window which does not move has to say in the log why not.

Without a host display (on a tty, say) the plugin starts the game on the headless display server,
which needs a Godot patched to take a rendering driver. Run it with GODOT=<that godot>
GODOT_ARGS="--rendering-driver vulkan"; the clipboard errors which the headless display server
logs are not counted as errors.
"""

import filecmp
import os
import re
import shlex
import shutil
import signal
import subprocess
import sys
import tempfile
import time
from pathlib import Path

os.chdir(Path(__file__).resolve().parent.parent)

GODOT = os.environ.get("GODOT", "godot")
GODOT_ARGS = shlex.split(os.environ.get("GODOT_ARGS", ""))
CLIENTS = ["foot", "vkcube", "es2gears_wayland"]

failures = 0


def ok(message: str) -> None:
    print(f"[SMOKE-GPU] ok: {message}")


def fail(message: str) -> None:
    global failures
    print(f"[SMOKE-GPU] FAILED: {message}")
    failures += 1


def check(condition: bool, passed: str, failed: str) -> bool:
    ok(passed) if condition else fail(failed)
    return condition


def frame(directory: Path, count: int) -> Path | None:
    """The newest picture of a recording, and the one the given number of pictures before it."""
    pictures = sorted(directory.glob("frame*.png"))
    if not pictures:
        return None
    return pictures[-count] if len(pictures) >= count else pictures[0]


def same(first: Path | None, second: Path | None) -> bool:
    return (
        first is not None
        and second is not None
        and filecmp.cmp(first, second, shallow=False)
    )


def changes(directory: Path) -> bool:
    """Whether the picture of a recording has changed: the newest is compared with some which
    are older. A window which is copied through the CPU is updated rarely, so two pictures which
    are close may be the same."""
    newest = frame(directory, 1)
    return any(not same(newest, frame(directory, older)) for older in (15, 30, 60, 90))


def wait_for(pattern: str, path: Path, seconds: int) -> bool:
    """Waits up to the seconds for the pattern to appear in the file."""
    for _ in range(seconds * 10):
        if pattern in path.read_text(errors="replace"):
            return True
        time.sleep(0.1)
    return False


def line_count(path: Path) -> int:
    return path.read_bytes().count(b"\n")


def clean(log: Path, lines: int) -> bool:
    """Looks for errors of the engine in the first lines of a log."""
    for line in log.read_text(errors="replace").splitlines(keepends=True)[:lines]:
        if line.startswith("ERROR: Clipboard is not supported by this display server"):
            continue
        if re.match(r"(ERROR|SCRIPT ERROR)", line):
            return False
    return True


def start_game(directory: Path, quit_after: int, debug: str | None) -> subprocess.Popen:
    environment = {**os.environ, "DEBUG": "1"}
    if debug is not None:
        environment["SIMULA_DEBUG"] = debug
    with (directory / "godot.log").open("wb") as output:
        return subprocess.Popen(
            [
                GODOT,
                *GODOT_ARGS,
                "--path",
                "./godot",
                "--xr-mode",
                "off",
                "--write-movie",
                str(directory / "frame.png"),
                "--fixed-fps",
                "30",
                "--quit-after",
                str(quit_after),
            ],
            env=environment,
            stdout=output,
            stderr=subprocess.STDOUT,
        )


def stop(process: subprocess.Popen, polite: bool) -> None:
    """Stops a process: with an interrupt and some time to quit by itself if polite, and then for good."""
    if polite and process.poll() is None:
        process.send_signal(signal.SIGINT)
        for _ in range(50):
            if process.poll() is not None:
                break
            time.sleep(0.1)
    if process.poll() is None:
        process.kill()
    process.wait()


def baseline(work: Path) -> Path | None:
    """Without a client: starts, listens and quits on its own."""
    directory = work / "baseline"
    directory.mkdir()
    log = directory / "godot.log"
    game = start_game(directory, 90, None)
    game.wait()
    check(
        game.returncode == 0,
        "baseline: the game quits on its own",
        "baseline: the game does not quit with exit code 0",
    )
    check(
        "Listening on" in log.read_text(errors="replace"),
        "baseline: the compositor listens",
        "baseline: the compositor does not listen",
    )
    check(
        clean(log, line_count(log)),
        "baseline: no errors",
        "baseline: errors in the log",
    )
    return frame(directory, 1)


def scenario(
    work: Path,
    empty: Path | None,
    name: str,
    mode: str,
    kind: str,
    moves: str,
    *client: str,
) -> None:
    """With a client: the name, the mode of the DMA-BUFs, how the window is told to be shown,
    whether it moves (yes, no, or explained: it does not, and the log says why), the client."""
    directory = work / name
    directory.mkdir()
    log = directory / "godot.log"
    game = start_game(directory, 100000, "dmabuf=copy" if mode == "copy" else "")
    if not wait_for("Listening on", log, 30):
        fail(f"{name}: the compositor does not listen")
        stop(game, polite=False)
        return
    socket = next(
        (
            match.group(1)
            for line in log.read_text(errors="replace").splitlines()
            if (match := re.search(r"Listening on ([^.]*)\.", line))
        ),
        "",
    )
    with (directory / "client.log").open("wb") as output:
        program = subprocess.Popen(
            ["timeout", "90", *client],
            env={**os.environ, "WAYLAND_DISPLAY": socket},
            stdout=output,
            stderr=subprocess.STDOUT,
        )
    if wait_for("Window 1:", log, 30):
        # Lets the window be drawn for a while
        time.sleep(4)
    lines = line_count(log)
    stop(game, polite=True)
    program.terminate()
    program.wait()

    check(
        re.search(
            rf"Window 1: .* pixels {re.escape(kind)}", log.read_text(errors="replace")
        )
        is not None,
        f"{name}: the window is shown {kind}",
        f"{name}: the window is not shown {kind}",
    )
    check(clean(log, lines), f"{name}: no errors", f"{name}: errors in the log")
    check(
        not same(frame(directory, 1), empty),
        f"{name}: the picture has the window",
        f"{name}: the picture is the same as without a window",
    )
    if moves == "yes":
        check(
            changes(directory),
            f"{name}: the picture changes",
            f"{name}: the picture does not change",
        )
    elif moves == "explained":
        # A window which does not change has to say why in the log
        if changes(directory):
            ok(f"{name}: the picture changes")
        elif "cannot be copied" in log.read_text(errors="replace"):
            ok(f"{name}: the picture does not change, and the log says why")
        else:
            fail(f"{name}: the picture does not change, and the log does not say why")


def main() -> int:
    for tool in CLIENTS:
        if shutil.which(tool) is None:
            print(f"smoke-gpu: {tool} is not found; enter the development shell")
            return 1

    with tempfile.TemporaryDirectory() as directory:
        work = Path(directory)
        empty = baseline(work)
        scenario(
            work,
            empty,
            "foot",
            "import",
            "in shared memory",
            "no",
            "foot",
            "-e",
            "sh",
            "-c",
            "ls --color=always /; sleep 60",
        )
        scenario(work, empty, "vkcube", "import", "as a DMA-BUF", "yes", "vkcube")
        scenario(
            work, empty, "es2gears", "import", "as a DMA-BUF", "yes", "es2gears_wayland"
        )
        scenario(
            work,
            empty,
            "es2gears-copy",
            "copy",
            "in shared memory",
            "yes",
            "es2gears_wayland",
        )
        scenario(
            work,
            empty,
            "vkcube-copy",
            "copy",
            "in shared memory",
            "explained",
            "vkcube",
        )

    if failures == 0:
        print("[SMOKE-GPU] PASS")
        return 0
    print(f"[SMOKE-GPU] FAIL ({failures})")
    return 1


if __name__ == "__main__":
    sys.exit(main())
