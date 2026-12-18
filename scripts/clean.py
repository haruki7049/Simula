#!/usr/bin/env python3
"""Removes the installed plugin libraries (`just clean`)."""

from common import ROOT

if __name__ == "__main__":
    for library in (ROOT / "godot" / "bin" / "linux").glob("*.so"):
        library.unlink()
