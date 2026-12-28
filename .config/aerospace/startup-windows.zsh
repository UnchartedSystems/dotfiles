#!/bin/zsh -f

aerospace="$HOME/.local/bin/aerospace"
/bin/date
integer moved=0

# Startup can overlap window discovery. Recheck only workspace 1 for
# a short period, including after a failed move or a late connection.
for delay in 0 0.15 0.35 0.75 1; do
    (( delay )) && /bin/sleep "$delay"
    ids=$("$aerospace" list-windows --workspace 1 --format '%{window-id}') || continue
    for id in ${(f)ids}; do
        [[ $id == <-> ]] || continue
        "$aerospace" move-node-to-workspace --window-id "$id" A && (( ++moved ))
    done
done

remaining=$("$aerospace" list-windows --workspace 1 --count) || exit 1
print -r -- "Moved to A: $moved. Windows remaining on workspace 1: $remaining."
[[ $remaining == 0 ]]
