#!/bin/zsh -f

"$HOME/.local/bin/rex" -C "${REX_CLIENT:-Mac Air}" --autostart=false --timeout 400ms \
    do client.window.new >/dev/null
exec /usr/bin/open -a /Applications/Rex.app
