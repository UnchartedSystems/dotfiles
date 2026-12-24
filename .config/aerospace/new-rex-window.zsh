#!/bin/zsh -f

aerospace="$HOME/.local/bin/aerospace"
typeset -F SECONDS

# Serialize creation only. The default one-second lock retry leaves old
# requests stealing focus long after a burst of keypresses has ended.
zmodload zsh/system || exit 1
zsystem flock -t 3 -i 0.01 -f lock_fd "$0" || exit 1
latest="${TMPDIR:-$HOME/Library/Caches}/aerospace-rex-focus"
print -r -- "$$" >| "$latest" || exit 1

finish_burst() {
    # Let the next request start immediately and supersede our focus change.
    zsystem flock -u $lock_fd
    local -F delay=$(( 0.14 - SECONDS ))
    (( delay < 0.03 )) && delay=0.03
    /bin/sleep "$delay"
    [[ $(<"$latest") == $$ ]] || exit 0
}

rex_windows() {
    "$aerospace" list-windows --monitor all --app-bundle-id com.superlogical.rex --format '%{window-id}'
}

create_locally() {
    /usr/bin/osascript -e 'tell application "/Applications/Rex.app"
        perform "client.window.new"
    end tell'
}

activate_rex() {
    /usr/bin/osascript -e 'tell application "/Applications/Rex.app" to activate'
}

wait_for_new_window() {
    local ids id
    local -F deadline=$(( SECONDS + 0.8 ))
    while true; do
        if ids=$(rex_windows); then
            for id in ${(f)ids}; do
                [[ $id == <-> && -z ${seen[$id]} ]] || continue
                new_id=$id
                return 0
            done
        fi
        (( SECONDS < deadline )) || return 1
        /bin/sleep 0.05
    done
}

if ! before=$(rex_windows); then
    create_locally || exit 1
    finish_burst
    activate_rex
    exit $?
fi
typeset -A seen
for id in ${(f)before}; do seen[$id]=1; done

if [[ -z $before ]]; then
    error=$(/usr/bin/open /Applications/Rex.app 2>&1)
else
    error=$("$HOME/.local/bin/rex" -C "Mac Air" --autostart=false --timeout 400ms do client.window.new 2>&1)
fi
result=$?

# Even a failed request may have reached Rex. Check for a window first.
if ! wait_for_new_window; then
    # Acknowledged and timed-out requests can still produce a late window.
    # Only retry creation after an explicit failure.
    case "${result}:${(L)error}" in
        0:*|*timeout*|*timed\ out*|*deadline*) ;;
        *) create_locally && wait_for_new_window ;;
    esac
fi

finish_burst
if [[ -n $new_id ]]; then
    "$aerospace" focus --window-id "$new_id" || activate_rex
else
    activate_rex
fi
