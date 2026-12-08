# dotconfig

Personal dotfiles managed with [chezmoi](https://chezmoi.io). The `.chezmoiroot`
file points to `home/`.

Arch Linux uses Niri, Waybar, Vicinae, Ghostty, and Bash with Starship. macOS
uses Homebrew, Rio, and Nushell with Starship. Both install Aporetic, Nerd Font
symbols, Emacs, Git, and CLI tools. Native Windows is retired.

## Bootstrap and updates

```sh
sh -c "$(curl -fsLS get.chezmoi.io)" -- init --apply \
  https://github.com/felipebalbi/dotconfig.git
```

On existing machines, review `chezmoi diff` and run `chezmoi apply`. The package
hook reruns when the rendered package list changes. On Arch, the desktop hook
checks the registered login shell and invokes `chsh` if it needs to switch to
Bash. It also refreshes the font cache and enables the Emacs user unit. Log out
and start a new Niri session to pick up the session environment and startup
commands.

Mod+Return opens Ghostty, and Mod+D opens Vicinae. Arch sets `TERMINAL=ghostty`
for the shell and desktop and selects Ghostty in `~/.config/xdg-terminals.list`
for apps that use `xdg-terminal-exec`. The migration leaves any previously
installed Rio package and user files available for manual cleanup. macOS
continues to use Rio and the platform-specific Nushell configuration under
`~/Library/Application Support/nushell`.

Edit package lists in `home/.chezmoidata/packages.yaml` and the Arch desktop
colors in `home/.chezmoidata/desktop.yaml`. chezmoi renders those colors into
Niri, Waybar, Vicinae, and Ghostty.

## Per-machine Arch settings

Put monitor settings in `~/.config/niri/outputs.kdl`, which Niri loads through
an optional include. For the previous HDMI setup, use this block after checking
the connector and mode with `niri msg outputs`.

```kdl
output "HDMI-A-1" {
    mode "3840x2160@30.000"
    scale 1
    position x=0 y=0
}
```

Put machine-specific Bash exports in `~/.config/bash/local.sh`. Interactive Bash
sources it when readable. Use this for Ledger, GHCup, Coursier, and Quartus
settings where those tools are installed. The bar clock uses the system
timezone.

Niri uses `~/wallpaper/atari.png` by default, currently the preliminary
3840×2160 Quiet Terminal export. To use a different wallpaper, set
`ATARI_WALLPAPER` to its absolute path in the `environment` block of the local
Niri include. Restart the session to reload swaybg.

## Notification integration

The notification daemon is maintained separately. Reserve Niri’s **Mod+Shift+N**
and a bell on the right side of Waybar for opening the notification center. Once
the daemon supplies an installed notification-center command, use that same
command for the Niri binding and the Waybar bell click. Both are currently
unbound.

## Idle and lock

Niri starts the `niri-idle.service` user unit. It locks with gtklock after five
minutes, powers displays off after ten minutes, and wakes them on activity.
It also locks before suspend and on a logind lock request.

Check the service with `systemctl --user status niri-idle.service`. To test an
immediate lock, run `loginctl lock-session` from the Niri session and unlock
normally. To test both idle timers, leave the desktop untouched for ten minutes,
then wake the display and confirm the lock screen still requires a password.

## Session checks

After applying on Arch, run `niri validate`. In a new Niri session, check the
wallpaper crop and monitor scale, the bar height and clock centering on each
output, title truncation, the icon fonts and hover states, and the Vicinae
selection colors. Try Mod+D and Mod+Return, confirm Ghostty starts Bash with
Starship, and open a desktop entry that uses `Terminal=true`. Switch audio sinks
and verify that Waybar mute follows the default sink. Check the Session menu’s
lock action, logout confirmation, and dismissal.
