#!/bin/sh
# Opens a separate Ghostty instance with the recording look (config + recording).
exec open -na Ghostty.app --args --config-file="$HOME/.config/ghostty/recording"
