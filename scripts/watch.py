#!/usr/bin/env python3
"""Watches the plugin and the library with ghcid (`just watch`)."""

from common import replace_with

replace_with(
    "ghcid", "--command=cabal repl all --enable-multi-repl --repl-options=-fobject-code"
)
