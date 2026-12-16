#!/usr/bin/env sh

kitty_addrs=$(hyprctl clients -j | jq -r '.[] | select((.class | ascii_downcase | contains("kitty")) and .workspace.name != "special:admin") | .address')

for addr in $kitty_addrs; do
    hyprctl dispatch "hl.dsp.focus({ window = \"address:$addr\" })"
    sleep 0.1
    ydotool type q
done
