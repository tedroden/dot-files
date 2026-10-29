if status is-interactive

    # PATH
    fish_add_path /opt/homebrew/bin /opt/homebrew/sbin
    fish_add_path $HOME/.local/bin
    fish_add_path $HOME/code/mem
    fish_add_path $HOME/code/filament/devscripts/cli/bin
    fish_add_path $HOME/.cargo/bin
#    fish_add_path $HOME/code/fancyhands/google-cloud-sdk/bin

    # Editor — terminal emacs directly (avoids hangs with emacsclient)
    set -gx EDITOR "emacs -nw"
    set -gx VISUAL "emacs -nw"

    # Emacs aliases
    alias emacs="emacs -nw"
    alias e="emacsclient -t -a 'emacs -nw'"
    alias ec="emacsclient -t"
    alias emacs-daemon="emacs --daemon"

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
