# Provisioning Agent Guide (`~/.dotfiles`)

Follow these rules when provisioning or configuring a machine from `~/.dotfiles`:

1. **Determine the machine profile first.** Ask or confirm which profile applies before installing packages or running `stow`:
   - `personal-macos` — personal Mac
   - `work-macos` — work Mac
   - `linux-omarchy` — Arch / Hyprland workstation (`keyd` + `neru`)
   - `linux-fedora` — Fedora / Sway workstation
   - `devcontainer` — Restaumatic dev container (`re/`, unlocked via `git-crypt unlock`)

2. **Never install conflicting keyboard remappers on the same host:**
   - `personal-macos`: use **`macape` only** (`brew install --cask jborkowski/macape/macape` + `stow macape`; see `macape/README.md`). Never install or stow `karabiner`, `hammerspoon`, `kanata`, `kmonad`, or `keyd`.
   - `linux-omarchy`: use **`keyd` + `neru`** (see `keyd/README.md` and `neru/README.md`). Never install `macape`.
   - `work-macos` / `devcontainer`: install **no** keyboard remapper unless explicitly requested.

3. **Respect human-only macOS security steps:**
   - On macOS, granting Accessibility permission for `Macape.app` and approving Login Items require manual confirmation by the user in System Settings. Report those steps clearly instead of attempting workarounds.

4. **Stow safely:**
   - Run `stow <pkg>` from `~/.dotfiles` targeting `~` (except `re`, which targets the devcontainer repo with `-t <repo>`).
   - Never delete or overwrite existing local config files without checking diffs first.
