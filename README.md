# dotfiles

Personal configuration files managed with GNU Stow across multiple machines.

## Machine Profiles

| Profile | OS | Keyboard / Nav | Stow Packages |
| --- | --- | --- | --- |
| `personal-macos` | macOS | `macape` (only) | `alacritty ghostty git nvim zsh macape raycast dji-mic` |
| `work-macos` | macOS | none (unless requested) | `alacritty ghostty git nvim zsh` |
| `linux-omarchy` | Arch / Hyprland | `keyd` + `neru` | `alacritty ghostty git nvim zsh keyd neru scripts` |
| `linux-fedora` | Fedora / Sway | — | `alacritty ghostty git nvim zsh sway kanshi systemd scripts gtk` |
| `devcontainer` | Linux container | none | `re` (target: devcontainer repo) |

See [AGENTS.md](AGENTS.md) for provisioning agent rules.

## Setup Flows

### Personal macOS (`personal-macos`)

Install packages via Homebrew:
```bash
brew bundle
```

Deploy dotfiles:
```bash
stow alacritty ghostty git nvim zsh macape raycast dji-mic
```

Open `Macape.app` once and grant Accessibility permission when prompted (see [macape/README.md](macape/README.md)).

### Linux (Fedora)

Bootstrap system packages and apps (Silverblue only):
```bash
./silver-bootstrap
```

Install GTK theme and dependencies (Workstation/Silverblue):
```bash
./install.sh
```

Deploy dotfiles:
```bash
stow alacritty ghostty git nvim zsh sway kanshi systemd scripts gtk
```

### Dev Container

See [re/README.md](re/README.md) for Restaumatic dev container customizations.

Unlock encrypted files:
```bash
git-crypt unlock
```

Deploy to dev container repo:
```bash
stow re -t /path/to/restaumatic-devcontainer-repo
```

## Structure

Dotfiles are organized by tool/application, each containing config files to be symlinked to `~`:

- `alacritty/`, `ghostty/`, `kitty/` - Terminal emulators
- `nvim/`, `helix/`, `doom/`, `emacs/`, `zed/` - Editors
- `sway/`, `kanshi/` - Wayland compositor (Linux)
- `macape/` - Personal macOS key remapper (`Macape.app`, see [macape/README.md](macape/README.md))
- `keyd/`, `neru/` - Linux keyboard remapping & navigation (Omarchy)
- `raycast/` - macOS launcher config
- `hammerspoon/`, `karabiner/`, `kanata/`, `kmonad/` - Legacy/archived input alternatives (do not deploy alongside `macape` or `keyd`)
- `zsh/` - Shell configuration
- `git/` - Git configuration
- `scripts/` - Custom utilities
- `dji-mic/` - DJI Wireless Mic pull + mount watcher (`dji-mic detect|pull|watch`)
- `re/` - Dev container customizations (encrypted)

## Notes

- Encrypted files managed with git-crypt
- Use `stow` to selectively deploy configurations
- `re/` directory contains work-specific encrypted Docker configurations
