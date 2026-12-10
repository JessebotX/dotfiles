#!/bin/sh

export XDG_CONFIG_HOME="${HOME}/.config"
export XDG_CACHE_HOME="${HOME}/.cache"
export XDG_DATA_HOME="${HOME}/.local/share"
export XDG_STATE_HOME="${HOME}/.local/state"

export EDITOR="nvim"
export PATH="${PATH}:${HOME}/.local/bin"

alias e="${EDITOR}"
alias cls="clear"
alias rmdir="rm -r"

if [ -x '/usr/bin/dircolors' ]; then
    test -r '~/.dircolors' && eval "$(dircolors -b ~/.dircolors)" || eval "$(dircolors -b)"
    alias l='ls -A --color=auto'
    alias ls='ls -A --color=auto'
    alias ll='ls -lAho --color=auto'
    alias dir='dir --color=auto'
    alias vdir='vdir --color=auto'

    alias grep='grep --color=auto'
    alias fgrep='fgrep --color=auto'
    alias egrep='egrep --color=auto'
fi

### Go programming language
export GOPATH="${XDG_DATA_HOME}/go"
export GOMODCACHE="${XDG_CACHE_HOME}/go/mod"
export PATH="${PATH}:/usr/local/go/bin:${GOPATH}/bin"

### GTK 2
export GTK2_RC_FILES="$XDG_CONFIG_HOME/gtk-2.0/gtkrc":"$XDG_CONFIG_HOME/gtk-2.0/gtkrc.mine"

### Helix
export HELIX_RUNTIME="${USER_SYS}/helix/runtime"

### Kitty terminal
# NOTE: use `kitten ssh` since `ssh` is broken on kitty
if [ "${KITTY_WINDOW_ID}" ]; then
   alias ssh="kitten ssh"
fi

### Neovim
if [ -n "$(command -v nvim)" ]; then
   alias vim="nvim"
fi

### Rust
export CARGO_HOME="${XDG_DATA_HOME}/cargo"
export RUSTUP_HOME="${XDG_DATA_HOME}/rustup"

if [ -f "${CARGO_HOME}/env" ]; then
    . "${CARGO_HOME}/env"
fi

### TeXLive
export TEXMFHOME="${XDG_DATA_HOME}/texmf"
export TEXMFVAR="${XDG_CACHE_HOME}/texlive/texmf-var"
export TEXMFCONFIG="${XDG_CONFIG_HOME}/texlive/texmf-config"

### wget
export WGETRC="${XDG_CONFIG_HOME}/wgetrc"
alias wget="wget --hsts-file=${XDG_CACHE_HOME:-${HOME}/.cache}/wget-hsts"

### xdg-open
if [ -n "$(command -v xdg-open)" ]; then
    alias o="xdg-open"
fi

### yazi
y() {
    local tmp="$(mktemp -t "yazi-cwd.XXXXXX")" cwd
    yazi "$@" --cwd-file="$tmp"
    IFS= read -r -d '' cwd < "$tmp"
    [ -n "$cwd" ] && [ "$cwd" != "$PWD" ] && cd -- "$cwd"
    rm -f -- "$tmp"
}

alias fj="yazi"
alias ff="y"
