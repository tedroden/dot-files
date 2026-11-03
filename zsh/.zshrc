# shellcheck shell=bash
# -*- mode: sh -*-

# Enable Powerlevel10k instant prompt. Should stay close to the top of ~/.zshrc.
# Initialization code that may require console input (password prompts, [y/n]
# confirmations, etc.) must go above this block; everything else may go below.
# shellcheck disable=SC2296  # ${(%):-%n} is zsh prompt-expansion syntax
if [[ -r "${XDG_CACHE_HOME:-$HOME/.cache}/p10k-instant-prompt-${(%):-%n}.zsh" ]]; then
  source "${XDG_CACHE_HOME:-$HOME/.cache}/p10k-instant-prompt-${(%):-%n}.zsh"
fi



# This uses oh-my-zsh, mostly for the built in completions and themes.
#
# Goals:
#
# 1. disable the aliases.
# 2. Setup nvm and penv (and gcloud sdk)
#

# Path to your oh-my-zsh installation.
ZSH="$HOME/.oh-my-zsh"

# ZSH_THEME="kphoen"
# shellcheck disable=SC2034
# ZSH_THEME="agnoster"
ZSH_THEME="powerlevel10k/powerlevel10k"
# ZSH_THEME="miloshadzic"
# Set list of themes to pick from when loading at random
# Setting this variable when ZSH_THEME=random will cause zsh to load
# a theme from this variable instead of looking in $ZSH/themes/
# If set to an empty array, this variable will have no effect.
# shellcheck disable=SC2034
ZSH_THEME_RANDOM_CANDIDATES=()

# shellcheck disable=SC2034  # read by zsh-autosuggestions
ZSH_AUTOSUGGEST_STRATEGY=(history completion)

# Case-sensitive completion.
# shellcheck disable=SC2034
CASE_SENSITIVE="true"

# update automatically without asking
zstyle ':omz:update' mode auto

# I'll set my own aliases. I don't need 1000 undocumented ones.
zstyle ':omz:*' aliases no

# Uncomment the following line to display red dots whilst waiting for completion.
# You can also set it to another string to have that shown instead of the default red dots.
# e.g. COMPLETION_WAITING_DOTS="%F{yellow}waiting...%f"
# Caution: this setting can cause issues with multiline prompts in zsh < 5.7.1 (see #5765)
# shellcheck disable=SC2034
COMPLETION_WAITING_DOTS="true"

# shellcheck disable=SC2034
plugins=(gnu-utils docker colored-man-pages gh aws docker  nvm zsh-autosuggestions )
#  history-search-multi-word
zstyle ":history-search-multi-word" page-size "8"

source "$ZSH/oh-my-zsh.sh"

source <(fzf --height 40% --layout reverse --border --zsh)


unsetopt share_history

# User configuration
# Set the homebrew paths.
export PATH="${HOME}/.local/bin:/opt/homebrew/bin:/opt/homebrew/sbin:$PATH"

# emacs — reuse the running Emacs server (instant). If no server is running,
# `-a ""` starts a daemon once, so later invocations are instant too. The old
# `-a "emacs -nw"` fallback instead paid a full cold start every single time.
export EDITOR="emacsclient -t -a ''"
export VISUAL="emacsclient -t -a ''"
alias emacs="emacs -nw"
alias e="emacsclient -t -a ''"
alias ec="emacsclient -t"
alias emacs-daemon="emacs --daemon"

# ls
alias ls="ls --color=auto"
alias l="ls -lah"

# nvm
export NVM_DIR="${HOME}/.nvm"
[ -s "$NVM_DIR/nvm.sh" ] && \. "$NVM_DIR/nvm.sh"  # This loads nvm
[ -s "$NVM_DIR/bash_completion" ] && \. "$NVM_DIR/bash_completion"  # works with zsh

# pyenv
eval "$(pyenv init -)"

# gcloud
CLOUDSDK_HOME="${HOME}/code/deps/google-cloud-sdk"

# The next line updates PATH for the Google Cloud SDK.
if [ -f "${CLOUDSDK_HOME}/path.zsh.inc" ]; then . "${CLOUDSDK_HOME}/path.zsh.inc"; fi

# The next line enables shell command completion for gcloud.
if [ -f "${CLOUDSDK_HOME}/completion.zsh.inc" ]; then . "${CLOUDSDK_HOME}/completion.zsh.inc"; fi

# custom aliases

# Function to start/attach tmux session for a project
tmux_project() {
    local project_path="$1"
    local project_name
    project_name=$(basename "$project_path")
    local socket_name="./.tmux-${project_name}"

    cd "$project_path" || return
    if ! tmux -S "$socket_name" a; then
        tmux -S "$socket_name"
    fi
}

# Create tmux project aliases
alias tmfh='tmux_project ~/code/fancyhands/fh'
alias tfil='tmux_project ~/code/filament'
alias tcode='tmux_project ~/code'


# docker aliases
alias dps='docker ps --format "table {{.ID}}\t{{.Image}}\t{{.Status}}\t{{.Names}}"'
alias dc='docker compose'

alias git-undo-commit='git reset --soft HEAD~1'

export PATH="$HOME/code/mem:$PATH"

# Shell completion for mem command
eval "$(_MEM_COMPLETE=zsh_source mem)"

set -o physical

### BEGIN FILAMENT init.sh
export PATH="/Users/tedroden/code/filament/devscripts/cli/bin:$PATH"
### END FILAMENT init.sh


# bun completions
[ -s "/Users/tedroden/.bun/_bun" ] && source "/Users/tedroden/.bun/_bun"

# bun
export BUN_INSTALL="$HOME/.bun"
export PATH="$BUN_INSTALL/bin:$PATH"

# To customize prompt, run `p10k configure` or edit ~/.p10k.zsh.
[[ ! -f ~/.p10k.zsh ]] || source ~/.p10k.zsh

### BEGIN FILAMENT completions
[ -f "/Users/tedroden/.config/filament/completions/filament.zsh" ] && . "/Users/tedroden/.config/filament/completions/filament.zsh"
### END FILAMENT completions
