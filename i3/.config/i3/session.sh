#!/bin/sh
# MATE already starts its own agents when i3 runs as its window manager.
case ":${XDG_CURRENT_DESKTOP:-}:" in
    *:MATE:*) exit 0 ;;
esac

xset s 300
xss-lock --transfer-sleep-lock -- i3lock --nofork -c 1e1e2e &
dunst &
/usr/lib/mate-polkit/polkit-mate-authentication-agent-1 &
nm-applet &
blueman-applet &
clipit &

# Keep tap-to-click when no desktop settings daemon is running.
if xinput list --name-only | grep -Fxq 'Elan Touchpad'; then
    xinput set-prop 'Elan Touchpad' 'libinput Tapping Enabled' 1
fi
