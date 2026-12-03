#!/bin/sh

# Focus the desktop of a clicked space item, given its index.  Desktops 1
# to 6 go through cmd - 1 to cmd - 6, the desktop shortcuts of macOS that
# the nix-darwin flake binds, since yabai cannot focus spaces on macOS 27,
# and skhd -k presses them.  Pressing keys takes the Accessibility
# permission of sketchybar.

case $1 in
[1-6]) exec skhd -k "cmd - $1" ;;
*) exec yabai -m space --focus "$1" ;;
esac
