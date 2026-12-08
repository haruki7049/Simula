src := shell("cabal list-bin tenpo:tenpo-plugin")

# Build the plugin and install it into godot/bin/<os>.
build: && install-plugin
    cabal build all

# Copy the plugin into godot/bin/linux.
[linux]
install-plugin:
    cp {{src}} ./godot/bin/linux

# Build and run the game.
run: build
    godot --path ./godot {{renderer}}

# Build and open the Godot editor.
editor: build
    godot --path ./godot --editor {{renderer}}

# Without the extension list, Godot crashes on the first import of a project
# whose extension registers a class (godotengine/godot#111645).
#
# Import the Godot project; required once after a fresh checkout.
import: build
    mkdir -p ./godot/.godot
    echo 'res://tenpo.gdextension' > ./godot/.godot/extension_list.cfg
    godot --headless --path ./godot --import

# Run the test suite of the pure functions.
test:
    cabal test all

# Remove the installed plugin libraries.
clean:
    rm --force godot/bin/linux/*.so

# Watch the plugin and the library with ghcid.
watch:
    ghcid --command="cabal repl all --enable-multi-repl --repl-options=-fobject-code"
