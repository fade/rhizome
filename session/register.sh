#!/bin/bash
# Stop on errors, unset variables, and failures within pipelines.
set -euo pipefail

# Resolve the template relative to this script, regardless of the working directory.
SRC="$(cd "$(dirname "$0")" && pwd)"
launcher="$HOME/.local/bin/rhizome-session"
# The session launcher must be installed before registering it with the login manager.
if [[ ! -x "$launcher" ]]; then
  echo "Run 'make install' first to install $launcher." >&2
  exit 1
fi

# Build the desktop entry in a temporary file and remove it on exit.
entry="$(mktemp)"
trap 'rm -f "$entry"' EXIT

# Substitute the installed launcher path into the desktop-entry template.
python3 - "$SRC/sddm/rhizome.desktop" "$launcher" > "$entry" <<'PY'
import sys
import re
from pathlib import Path

template, launcher = sys.argv[1:]
# Plasma Login and SDDM session wrappers can pass literal quotes to exec.
# Emit a bare command whenever the path needs no desktop-entry escaping.
if re.fullmatch(r"/[a-zA-Z0-9_./+-]+", launcher):
    argument = launcher
else:
    # Escape the Exec argument first, then escape the desktop entry string.
    argument = launcher.replace("%", "%%")
    for character in ('\\', '"', '$', '`'):
        argument = argument.replace(character, '\\' + character)
    argument = argument.replace('\\', '\\\\').replace('\n', r'\n').replace('\r', r'\r')
    argument = f'"{argument}"'
entry = Path(template).read_text()
print(entry.replace("Exec=__HOME__/.local/bin/rhizome-session", f"Exec={argument}"),
      end="")
PY

# Install the entry where Wayland login managers discover sessions.
sudo install -Dm644 "$entry" /usr/share/wayland-sessions/rhizome.desktop
echo "Rhizome (river) registered. Select it at your next login."
