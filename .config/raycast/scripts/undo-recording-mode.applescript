#!/usr/bin/osascript

# Required parameters:
# @raycast.schemaVersion 1
# @raycast.title Undo Recording Mode
# @raycast.mode compact

# Optional parameters:
# @raycast.icon 🎥

# Documentation:
# @raycast.description Undo the "Recording Mode" script
# @raycast.author nikolovlazar
# @raycast.authorURL https://raycast.com/nikolovlazar

tell application "System Events"
	-- Show the menu bar
	tell dock preferences to set autohide menu bar to false
	-- Show the icons
	do shell script "defaults write com.apple.finder CreateDesktop -bool TRUE; killall Finder"
	-- Let the dock pop up when you mouse down
	do shell script "defaults delete com.apple.dock autohide-delay; killall Dock"
	-- Ensure the dock remains hidden but can be activated on mouse down
	tell dock preferences to set autohide to true
end tell

-- Rex: back to the everyday look
do shell script "$HOME/.config/rex/recording.sh off"
-- Ghostty: drop the recording config (applies after restarting Ghostty)
do shell script "rm -f $HOME/.config/ghostty/recording-active"

