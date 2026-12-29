#!/bin/zsh -f

aerospace="$HOME/.local/bin/aerospace"
rex_app="/Applications/Rex.app"
rex_bundle_id="com.superlogical.rex"
typeset -F SECONDS

rex_windows() {
    "$aerospace" list-windows --monitor all --app-bundle-id "$rex_bundle_id" \
        --format '%{window-id} %{workspace}'
}

focused_workspace() {
    "$aerospace" list-workspaces --focused
}

create_and_activate() {
    /usr/bin/osascript <<'APPLESCRIPT' >/dev/null
tell application "/Applications/Rex.app"
    with timeout of 2 seconds
        perform "client.window.new"
        if not frontmost then activate
    end timeout
end tell
APPLESCRIPT
}

fallback_without_aerospace() {
    /usr/bin/osascript <<'APPLESCRIPT' >/dev/null
with timeout of 2 seconds
    if application "/Applications/Rex.app" is running then
        tell application "/Applications/Rex.app"
            perform "client.window.new"
            if not frontmost then activate
        end tell
    else
        tell application "/Applications/Rex.app" to activate
    end if
end timeout
APPLESCRIPT
}

wait_for_new_window() {
    local timeout=$1 lines line id ws fallback_id=""
    local -F deadline=$(( SECONDS + timeout ))
    while true; do
        if lines=$(rex_windows 2>/dev/null); then
            fallback_id=""
            for line in ${(f)lines}; do
                id=${line%% *}
                ws=${line#* }
                [[ $id == <-> && -z ${seen[$id]} ]] || continue
                if [[ -n $target_ws && $ws == $target_ws ]]; then
                    new_id=$id
                    return 0
                fi
                [[ -z $fallback_id ]] && fallback_id=$id
            done
            if [[ -n $fallback_id ]]; then
                new_id=$fallback_id
                return 0
            fi
        fi
        (( SECONDS < deadline )) || return 1
        /bin/sleep 0.03
    done
}

# Capture intended workspace before waiting on the lock.
target_ws=$(focused_workspace 2>/dev/null)

# Serialize snapshot -> create -> detect -> focus for occasional back-to-back presses.
zmodload zsh/system || exit 1
zsystem flock -t 5 -i 0.01 -f lock_fd "$0" || exit 1

if ! before=$(rex_windows 2>/dev/null); then
    fallback_without_aerospace
    exit $?
fi

typeset -A seen
for line in ${(f)before}; do
    seen[${line%% *}]=1
done

if [[ -z $before ]]; then
    /usr/bin/open "$rex_app" || exit 1
    wait_for_new_window 3.0 || exit 1
else
    create_and_activate || exit 1
    wait_for_new_window 1.5 || exit 1
fi

# Only adjust AeroSpace focus if the user is still on the intended workspace.
current_ws=$(focused_workspace 2>/dev/null)
if [[ -z $target_ws || -z $current_ws || $current_ws == $target_ws ]]; then
    "$aerospace" focus --window-id "$new_id"
fi
