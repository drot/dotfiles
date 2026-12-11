#!/bin/sh
# Save the current pane's full history to a file chosen at a prompt.
#
#   save-history.sh CLIENT          open the prompt on CLIENT (bound to prefix C-s)
#   save-history.sh --save CLIENT   write the file (run by the prompt's template)
#
# The pane history and the chosen path travel through per-client tmux buffers,
# so the filename never has to be quoted into a shell command.

script=$0

if [ "$1" != --save ]; then
    client=$1
    history="save-history.$client"
    path_buf="save-history-path.$client"
    exec tmux command-prompt -t "$client" -p "Save history to filename:" \
        -I "~/tmux_history_$(date +%Y%m%d-%H%M%S)" \
        "capture-pane -S - -b '$history' ; set-buffer -b '$path_buf' \"%%%\" ; run-shell \"'$script' --save '$client'\""
fi

client=$2
history="save-history.$client"
path_buf="save-history-path.$client"

f=$(tmux show-buffer -b "$path_buf")
case $f in
    "~") f=$HOME ;;
    "~/"*) f=$HOME/${f#"~/"} ;;
esac

# noclobber makes the create fail if the file already exists.
if (set -C; : > "$f") 2>/dev/null; then
    if out=$(tmux save-buffer -b "$history" "$f" 2>&1); then
        msg="Saved history to $f"
    else
        msg=$out
        rm -f "$f"
    fi
elif [ -e "$f" ]; then
    msg="File already exists, not overwriting: $f"
else
    msg="Cannot create $f"
fi

tmux delete-buffer -b "$history"
tmux delete-buffer -b "$path_buf"
tmux display-message -c "$client" -l "$msg"
