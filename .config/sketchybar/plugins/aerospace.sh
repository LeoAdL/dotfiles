#!/usr/bin/env bash

sid="$1"
focused="${FOCUSED_WORKSPACE:-$(aerospace list-workspaces --focused)}"

args=()
if [ "$sid" = "$focused" ]; then
    args+=(background.drawing=on)
else
    args+=(background.drawing=off)
fi

case "$SENDER" in
    aerospace_monitor_change|display_change|system_woke)
        display_id="$(aerospace list-workspaces --all --format '%{workspace} %{monitor-appkit-nsscreen-screens-id}' \
            | awk -v s="$sid" '$1 == s { print $2; exit }')"
        [ -n "$display_id" ] && args+=(display="$display_id")
        ;;
esac

sketchybar --set "$NAME" "${args[@]}"
