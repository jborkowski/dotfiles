# macape

Lightweight background key remapper for **personal macOS** (`personal-macos` profile only).
Replaces `karabiner`, `hammerspoon`, `kanata`, and `kmonad` on personal macOS — do not install on Linux or work machines unless explicitly requested.

## Install

```bash
brew tap jborkowski/macape https://github.com/jborkowski/macape.git
brew install --cask jborkowski/macape/macape
```

Or build and install from source (`~/sources/macape`):

```bash
just install
```

## Deploy Config

```bash
stow macape
```

Symlinks `~/.config/macape/macape.conf`.

## Post-Install (Manual macOS Steps)

1. Open `/Applications/Macape.app` and grant Accessibility permission in **System Settings → Privacy & Security → Accessibility**.
2. Optionally run **Toggle Macape Login** in Spotlight to launch at login.

## Control (Spotlight `Cmd+Space`)

- **Start Macape** / **Resume Macape**
- **Stop Macape** / **Pause Macape**
- **Restart Macape** / **Reload Macape**
- **Quit Macape** / **Kill Macape**
- **Open Macape Config**
- **Toggle Macape Login**
- **Macape Status**
