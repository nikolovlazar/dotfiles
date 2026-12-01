#!/bin/sh
# Toggle Rex's look for screen recordings over the camera wallpaper.
#   recording.sh on   dark scheme, glass without theme tint, glass panes, no pane fading
#   recording.sh off  back to the everyday look
# Needs Rex › Settings › General › Remote Control.
set -eu
# Raycast/osascript run with a bare PATH; find rex and jq anyway.
PATH="$PATH:/opt/homebrew/bin:$HOME/Library/Application Support/com.superlogical.rex/RexServer/Versions/Current/Rex Server.app/Contents/MacOS"

client=$(rex client ls --json | jq -r '[.clients[] | select(.info.kind == "app" and .connection_state == "connected")] | max_by(.connected_at) | .client_id // empty')
set_() { rex ${client:+-C "$client"} do "client.setting.$1" value="$2" >/dev/null; }

case "${1:-}" in
on)
	set_ interface.appearance.scheme dark
	set_ interface.appearance.style glass
	set_ interface.appearance.tint false
	set_ interface.appearance.glass true
	set_ interface.active_panes.fade off
	;;
off)
	set_ interface.appearance.scheme auto
	set_ interface.appearance.style glass
	set_ interface.appearance.tint true
	set_ interface.appearance.glass false
	set_ interface.active_panes.fade both
	;;
*)
	echo "usage: $0 on|off" >&2
	exit 2
	;;
esac
