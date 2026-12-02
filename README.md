# xmoi3bar

A small X11 bar for xmonad, written in Haskell.

## Build

Requires GHC, Cabal, pkg-config, X11, XRandR, Cairo and Pango. The default font is MesloLGS Nerd Font 9.

```sh
cabal build
cabal install exe:xmoi3bar
```

Make sure Cabal's binary directory is on your `PATH`.

## xmonad setup

Copy `XMonad/Xmoi3bar.hs` to the `XMonad` directory in your xmonad configuration directory. Add `aeson`, `bytestring`, `X11`, `xmonad` and `xmonad-contrib` to the dependencies used to build your configuration.

Enable EWMH, docks, `avoidStruts`, urgency tracking and the log hook. For example:

```haskell
import XMonad
import XMonad.Hooks.EwmhDesktops (ewmh)
import XMonad.Hooks.ManageDocks (avoidStruts, docks)
import XMonad.Hooks.UrgencyHook (NoUrgencyHook(..), withUrgencyHook)
import XMonad.Xmoi3bar (xmoi3barLogHook)

main = xmonad $ ewmh $ docks $ withUrgencyHook NoUrgencyHook $ def
  { layoutHook = avoidStruts (layoutHook def)
  , logHook = logHook def >> xmoi3barLogHook
  }
```

In an existing configuration, preserve your hooks and append `xmoi3barLogHook` to `logHook`; keep your existing urgency hook if you have one. Recompile and restart xmonad. Update the copied hook when updating the bar.

## Run

```sh
xmoi3bar --status-command 'i3status'
```

The status command is run through `/bin/sh`, so shell syntax works. Omit the option to show only workspaces. Start the bar from your session startup if you want it to launch automatically.

BSD 2-Clause licensed; see [LICENSE](LICENSE).
