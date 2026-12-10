# Running bash

if [ -n "${BASH_VERSION}" ]; then
   if [ -f "${HOME}/.bashrc" ]; then
      . "${HOME}/.bashrc"
   fi
fi

if [ -f "${XDG_CONFIG_HOME:-$HOME/.config}/shell/profile.sh" ]; then
   . "${XDG_CONFIG_HOME:-$HOME/.config}/shell/profile.sh"
fi

if [ -f "${XDG_CONFIG_HOME:-$HOME/.config}/shell/local-profile.sh" ]; then
   . "${XDG_CONFIG_HOME:-$HOME/.config}/shell/local-profile.sh"
fi
