# neru

Homerow-style OS-wide keyboard navigation ([y3owk1n/neru](https://github.com/y3owk1n/neru)) configured for Omarchy (Hyprland + Polish Colemak).

## Install (Arch / Omarchy)

Runtime libraries (most are preinstalled on Omarchy):

```bash
omarchy pkg add cairo wayland libx11 libxtst libxrandr libxrender libxext libxfixes \
  libxkbcommon libei fontconfig tesseract tesseract-data-eng libpipewire wl-clipboard
```

Install binary, man pages, and completions:

```bash
curl -fsSL https://raw.githubusercontent.com/y3owk1n/neru/main/scripts/install.sh | bash
```

Ensure Wayland input permissions (`input` group + `/dev/uinput` access), then enable the login service:

```bash
sudo usermod -aG input "$USER"
neru services install
neru doctor
```

## Deploy Config

```bash
stow neru
# or without stow:
mkdir -p ~/.config/neru && ln -sfn "$PWD/neru/.config/neru/config.toml" ~/.config/neru/config.toml
```

Validate and reload after edits:

```bash
neru config validate
neru config reload
```

## Hyprland Bindings (`~/.config/hypr/bindings.lua`)

```lua
-- Replaces SUPER + SHIFT + E (Email) and SUPER + SHIFT + N (Editor)
o.rebind("SUPER + SHIFT + E", "Neru hints (click)", "neru hints --action left_click")
o.rebind("SUPER + SHIFT + N", "Neru scroll", "neru scroll")
```

## Keymap

### Hints (`Super + Shift + E`)
- Labels: Colemak home row (`arstdhneio`, alternating hands), `segment` (`controls`) on the focused window.
- Finish a label to **left-click immediately**; hold on the final letter for:
  - `Alt` → right-click
  - `Super` → middle-click (new tab)
  - `Ctrl` → `Ctrl + left-click`
- `/` → OCR text search (`vision --search`)
- `Ctrl + Space` → toggle focused window ↔ full screen
- `Ctrl + Tab` → cycle strategy (`segment` → `vision` → `axtree`)
- `Super + Shift + N` → switch to Scroll; `Escape` or `Super + Shift + E` → exit

### Scroll (`Super + Shift + N`)
- `n` / `e` / `i` / `o` → left / down / up / right (smooth scroll + hold-to-repeat)
- `u` / `d` (or `Shift + Space` / `Space`) → page up / page down
- `gg` / `Shift + G` → top / bottom
- `Super + Shift + E` → switch to Hints; `Escape`, `q`, or `Super + Shift + N` → exit
