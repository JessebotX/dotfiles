# .bashrc

case $- in
   *i*) ;;
   *) return ;;
esac

if [ -f "${XDG_CONFIG_HOME:-$HOME/.config}/shell/profile.sh" ]; then
   . "${XDG_CONFIG_HOME:-$HOME/.config}/shell/profile.sh"
fi

if [ -f "${XDG_CONFIG_HOME:-$HOME/.config}/shell/local-profile.sh" ]; then
   . "${XDG_CONFIG_HOME:-$HOME/.config}/shell/local-profile.sh"
fi

bind 'TAB:menu-complete'
bind 'set show-all-if-ambiguous on'
bind 'set completion-ignore-case on'

shopt -s checkwinsize
shopt -s histappend

if ! shopt -oq posix; then
   if [ -f "/usr/share/bash-completion/bash_completion" ]; then
      . "/usr/share/bash-completion/bash_completion"
   elif [ -f "/etc/bash_completion" ]; then
      . "/etc/bash_completion"
   fi
fi

# Ignore commands that duplicate and starting with space in history
HISTCONTROL=ignoreboth

HISTSIZE=1000
export HISTFILE="${XDG_STATE_HOME}/bash/history"
HISTFILESIZE=2000

# make less(1) more friendly for non-text input files, see lesspipe(1)
[ -x /usr/bin/lesspipe ] && eval "$(SHELL=/bin/sh lesspipe)"
