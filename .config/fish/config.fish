alias dotfiles='/usr/bin/git --git-dir=$HOME/.dotfiles/ --work-tree=$HOME'

fish_add_path --path --prepend --move \
    "$HOME/.local/bin" \
    /opt/local/bin \
    /opt/local/sbin \
    /Applications/Obsidian.app/Contents/MacOS

function ec --description "Open a file in a new Emacs frame"
    set -l client /opt/local/bin/emacsclient
    if not $client -e 't' &>/dev/null
        /Applications/Macports/Emacs.app/Contents/MacOS/Emacs --daemon
    end

    if test (count $argv) -eq 0
        $client -n -e "(let ((f (make-frame '((window-system . ns))))) (when (fboundp 'my/home-on-new-frame) (my/home-on-new-frame f)) (select-frame-set-input-focus f))" >/dev/null
    else
        set -l file (path resolve -- $argv[1])
        set -l escaped (string replace -a '\\' '\\\\' -- $file | string replace -a '"' '\\"')
        $client -n -e "(progn (select-frame-set-input-focus (make-frame '((window-system . ns)))) (find-file \"$escaped\"))" >/dev/null
    end
end

# Added by Antigravity CLI installer
set -gx PATH "/Users/dan/.local/bin" $PATH


if status is-interactive
    direnv hook fish | source
end	