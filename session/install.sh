#!/bin/bash
# Install the rhizome session wiring into your home. No root needed;
# Existing River init and Rhizome configuration files are preserved.
#
#   bash session/install.sh
#
# What lands where:
#   river-init             -> ~/.config/river/init            (river runs it at startup)
#   rhizome-session        -> ~/.local/bin/rhizome-session    (the session entry point)
#   rhizome-cmd            -> ~/.local/bin/rhizome-cmd        (WM IPC helper, needs python3)
#   rhizome-session.target -> ~/.config/systemd/user/         (graphical-session anchor)
#   river-portals.conf     -> ~/.config/xdg-desktop-portal/   (portal backend pins)
#
# NOT done here: display-manager registration. Omarchy+SDDM users run
# session/sddm/install-root.sh with sudo; other setups (greetd, ly,
# lightdm, TTY) point their session at ~/.local/bin/rhizome-session.
set -euo pipefail

SRC="$(cd "$(dirname "$0")" && pwd)"
keyboard_installer=
config_source=
replace_init=false
usage() {
  cat <<'EOF'
Usage: session/install.sh [--laptop-keyboard INSTALLER] [--config FILE] [--replace-init]

--laptop-keyboard runs the workstation's laptop keyboard installer after
installing the session. --config links a personal Rhizome config, backing up
an existing destination. --replace-init replaces an existing River init.
EOF
}
while (($#)); do
  case "$1" in
    --laptop-keyboard|--config)
      option=$1
      if (($# < 2)) || [[ -z $2 ]]; then usage >&2; exit 2; fi
      if [[ $option == --config ]]; then config_source=$2; else keyboard_installer=$2; fi
      shift 2 ;;
    --replace-init) replace_init=true; shift ;;
    --help) usage; exit 0 ;;
    *) usage >&2; exit 2 ;;
  esac
done
if [[ -n $keyboard_installer && ! -x $keyboard_installer ]]; then
  echo "Laptop keyboard installer is not executable: $keyboard_installer" >&2; exit 1
fi
if [[ -n $config_source ]]; then
  [[ -f $config_source ]] || { echo "Config not found: $config_source" >&2; exit 1; }
  config_source="$(cd "$(dirname "$config_source")" && pwd -P)/$(basename "$config_source")"
fi

install -Dm755 "$SRC/rhizome-session" "$HOME/.local/bin/rhizome-session"
install -Dm755 "$SRC/rhizome-cmd"     "$HOME/.local/bin/rhizome-cmd"
init="$HOME/.config/river/init"
if [[ ! -e $init && ! -L $init ]] || $replace_init; then
  if $replace_init && [[ -e $init || -L $init ]]; then
    cp -a --backup=numbered -- "$init" "$init.backup"
    rm -f -- "$init"
  fi
  install -Dm755 "$SRC/river-init" "$init"
else
  echo "; Preserving existing River init: $init"
fi
install -Dm755 "$SRC/rhizome-session.target" \
  "$HOME/.config/systemd/user/rhizome-session.target"
install -Dm644 "$SRC/river-portals.conf" \
  "$HOME/.config/xdg-desktop-portal/river-portals.conf"

if [[ -n $config_source ]]; then
  case ${XDG_CONFIG_HOME:-} in
    /*) config_dir="$XDG_CONFIG_HOME/rhizome" ;;
    *) config_dir="$HOME/.config/rhizome" ;;
  esac
  mkdir -p "$config_dir"
  destination="$config_dir/config.lisp"
  if [[ $(readlink "$destination" 2>/dev/null || :) != "$config_source" ]]; then
    ln -sT --backup=numbered -- "$config_source" "$destination"
  fi
fi
if [[ -n $keyboard_installer ]]; then
  XDG_CONFIG_HOME="$HOME/.config" "$keyboard_installer"
fi

if systemctl --user daemon-reload 2>/dev/null; then
  echo "; systemd user session reloaded (graphical-session anchor ready)"
else
  echo "; no systemd user session — the anchor stays dormant (fine on"
  echo ";  non-systemd distros; river init's systemctl lines no-op too)"
fi

echo "; Done. Pick Rhizome at your greeter, or from a TTY: ~/.local/bin/rhizome-session"
