# keyd

Lightweight `keyd` config for the built-in keyboard (`0001:0001`) on Omarchy (paired with Hyprland's Polish Colemak layout).

## Setup

Install and enable `keyd`:

```bash
omarchy pkg add keyd
sudo systemctl enable --now keyd
```

Validate, install to `/etc/keyd/`, and reload:

```bash
keyd check keyd/default.conf
sudo install -m 644 keyd/default.conf /etc/keyd/default.conf
sudo keyd reload
```

## What It Does

`keyd` operates on physical QWERTY keycodes before XKB applies Colemak:

- **Home-row mods** (`overloadi` 200ms idle guard + `overloadt` 170ms hold):
  - Left hand (`a` `r` `s` `t` / physical `a` `s` `d` `f`): `Meta` / `Alt` / `Ctrl` / `Shift`
  - Right hand (`n` `e` `i` `o` / physical `j` `k` `l` `;`): `Shift` / `Ctrl` / `Alt` / `Meta`
- **Space nav layer** (`overloadt(nav, space, 200)`):
  - Tap `Space` → `Space`
  - Hold `Space` (200ms) + `n` / `e` / `i` / `o` (physical `j` / `k` / `l` `;`) → `Left` / `Down` / `Up` / `Right`

## Companion Hyprland Input (`~/.config/hypr/input.lua`)

```lua
kb_layout = "pl",
kb_variant = "colemak",
kb_options = "caps:escape,shift:both_capslock_cancel",
```
