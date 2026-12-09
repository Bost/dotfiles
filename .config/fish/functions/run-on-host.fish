# -*- mode: fish -*-

## fish -n run-on-host.fish
## fish_indent --check run-on-host.fish

# Run the commands an agent in the guix shell container of ai-coding-agents
# wrote for the host, outbox/run-on-host.fish, after the user's review.
#
# Why a frozen copy: the agent can write outbox/ at any time, also between the
# review and the run. `fish outbox/run-on-host.fish' would run what is there
# when it starts, not what the user read. So the file is copied once to
# ~/.local/state/ai-coding-agents/outbox-frozen/, out of the container's
# reach, and the review and the run use only that copy. The copies stay, one
# per run, for a later look; each review shows the changes since the last.
#
# Why only printable ASCII: invisible or look-alike characters, e.g. Unicode
# bidi controls ("Trojan Source") or terminal escapes, make code look different
# from what runs.
#
# Why not an Org file any more: outbox/run-on-host.org ran with C-c C-c without
# a prompt (org-confirm-babel-evaluate nil). Besides the visible block, the
# agent could hide code elsewhere in the file, e.g. a `#+PROPERTY: header-args
# :var x=(ELISP)', evaluated for any block. In a fish script, what runs is what
# the user reads.
#
# Usage: run-on-host [FILE]
# FILE: by default ~/dev/ai-coding-agents/outbox/run-on-host.fish
function run-on-host --description "Review and run agent's host commands"
    set --local file ~/dev/ai-coding-agents/outbox/run-on-host.fish
    if set --query argv[1]
        set file $argv[1]
    end
    set --local dir ~/.local/state/ai-coding-agents/outbox-frozen
    set --local me (set_color --bold cyan)run-on-host:(set_color normal)
    set --local red (set_color --bold red)
    set --local green (set_color --bold green)
    set --local yellow (set_color --bold yellow)
    set --local off (set_color normal)
    mkdir --parents --mode=700 $dir
    or return 1
    # Glob matches are sorted: the timestamps make the last one the newest
    set --local previous $dir/run-on-host.*.fish
    set --local frozen $dir/run-on-host.(date +%Y%m%d-%H%M%S).fish
    cp --no-clobber $file $frozen
    or return 1
    echo "$me 🧊 frozen copy   $frozen"
    if grep --perl-regexp --line-number --color=always '[^\t\x20-\x7E]' $frozen
        echo "$me ⛔ $red""refused: not only printable ASCII, see above$off"
        return 1
    end
    if not set --query previous[1]
        echo "$me 🆕 no previous copy"
    else if cmp --silent $previous[-1] $frozen
        echo "$me 🟰 no changes since $previous[-1]"
    else
        echo "$me 🔀 changes since $previous[-1]:"
        diff --unified $previous[-1] $frozen | bat --language=diff
    end
    bat --language=fish $frozen
    read --prompt-str "$me ❓ $yellow""run it? [y/N]$off " answer
    or return 1
    switch $answer
        case y
        case ''
            echo "$me 🚫 not run (Enter: the default, N)"
            return 1
        case '*'
            echo "$me 🚫 not run (\"$answer\": only y runs it)"
            return 1
    end
    echo "$me 🚀 running $frozen"
    # Without the user's config.fish and functions: only programs on PATH,
    # e.g. git-apply
    fish --no-config $frozen
    set --local code $status
    if test $code -eq 0
        echo "$me ✅ $green""done$off"
    else
        echo "$me ❌ $red""failed, exit status $code$off"
    end
    return $code
end
