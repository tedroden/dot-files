# PATH — this file is the source of truth. --path modifies $PATH directly
# instead of persisting to the fish_user_paths universal variable.
# One call keeps the listed order (first = highest priority); --move
# reorders entries already inherited from a parent shell or tmux.
fish_add_path --path --move \
    $HOME/.local/bin \
    /opt/homebrew/bin /opt/homebrew/sbin \
    $HOME/code/filament/devscripts/cli/bin \
    $HOME/.cargo/bin

if status is-interactive

    # Editor — terminal emacs directly (avoids hangs with emacsclient)
    set -gx EDITOR "emacs -nw"
    set -gx VISUAL "emacs -nw"

    # Emacs aliases
    alias emacs="emacs -nw"
    alias e="emacs -nw"
    alias ec="emacsclient -t"

    # ls
    alias ls="ls --color"
    alias l="ls -lah"

    # Docker
    alias dps='docker ps --format "table {{.ID}}\t{{.Image}}\t{{.Status}}\t{{.Names}}"'
    alias dc='docker compose'

    # Git
    alias git-undo-commit='git reset --soft HEAD~1'

    # Tmux project sessions
    function tmux_project
        set -l project_path $argv[1]
        set -l project_name (basename $project_path)
        set -l socket_name "./.tmux-$project_name"

        cd $project_path; or return
        if not tmux -S $socket_name a
            tmux -S $socket_name
        end
    end

    alias tmfh='tmux_project ~/code/fancyhands/fh'
    alias tfil='tmux_project ~/code/filament'
    alias tcode='tmux_project ~/code'

    # pyenv
    if type -q pyenv
        pyenv init - | source
    end

    # nvm
    set -gx NVM_DIR "$HOME/.nvm"

    # bun
    set -gx BUN_INSTALL "$HOME/.bun"

    # cmd+p (sent as Alt-p by Ghostty) → previous command, no " &| less" pager
    function fish_user_key_bindings
        bind \ep up-or-search
    end

end
