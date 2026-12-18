#!/usr/bin/env python3
"""Opens the Godot editor (`just editor` builds the plugin first)."""

from common import replace_with

replace_with("godot", "--path", "./godot", "--editor")
