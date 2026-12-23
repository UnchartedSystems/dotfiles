function p --description 'List projects or jump to a project by its shortest unique prefix'
    if set -q argv[2]; or test (count $argv) -eq 1 -a -z "$argv[1]"
        echo 'Usage: p [project-prefix]' >&2
        return 2
    end

    set -l root ~/projects
    if not test -d "$root" -a -r "$root" -a -x "$root"
        printf 'p: Cannot access %s\n' "$root" >&2
        return 1
    end

    # Expand afresh, including directory symlinks. Keep each terminal row safe.
    set -l dirs "$root"/*/
    if set -q dirs[1]
        set dirs (string match -rv -- '[[:cntrl:]]' $dirs)
    end
    if not set -q dirs[1]
        printf 'p: No projects in %s\n' "$root" >&2
        return 1
    end
    set -l projects (path basename -- $dirs)

    if not set -q argv[1]
        __p_list_projects stdout $projects
        return
    end

    # An exact name always wins, even when another name starts with it.
    set -l query "$argv[1]"
    if contains -- "$query" $projects
        cd "$root/$query"
        return
    end

    set -l matches (string match -er -- '^'(string escape --style=regex -- "$query") $projects)
    if not set -q matches[1]
        printf 'p: No project starts with %s\n' (string escape -- "$query") >&2
        return 1
    else if set -q matches[2]
        printf 'p: Ambiguous prefix %s\n' (string escape -- "$query") >&2
        __p_list_projects stderr $matches >&2
        return 1
    end
    cd "$root/$matches[1]"
end

function __p_list_projects --argument-names stream
    set -e argv[1]
    # Pipes and Tab completion only need the names.
    if not isatty $stream
        printf '%s\n' $argv
        return
    end

    set -l start '['
    set -l stop ']'
    if test -z "$NO_COLOR"; and test "$TERM" != dumb
        set start (set_color --bold cyan)
        set stop (set_color normal)
    end

    for name in $argv
        set -l prefix ''
        for letter in (string split '' -- "$name")
            set prefix "$prefix$letter"
            set -l hits (string match -rm2 -- '^'(string escape --style=regex -- "$prefix") $argv)
            set -q hits[2]; or break
        end
        string replace -- "$prefix" "$start$prefix$stop" "$name"
    end
end
