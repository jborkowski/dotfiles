# Rex LaunchDaemon (macOS)

Runs `rex server run --tailscale` as a system LaunchDaemon (under your user account) so it starts automatically on boot without requiring a GUI login.

## Usage

From `~/.dotfiles`:

```zsh
stow rex
rex-install-daemon
```

Or run directly without stowing first:

```zsh
~/.dotfiles/rex/.local/bin/rex-install-daemon
```

Options:
- `rex-install-daemon --dry-run` — print the rendered plist without installing
- `rex-install-daemon --uninstall` — stop and remove `/Library/LaunchDaemons/com.superlogical.rex.server.plist`
