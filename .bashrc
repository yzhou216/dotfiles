# .bashrc

# Source global definitions
if [ -f /etc/bashrc ]; then
  . /etc/bashrc
fi

# Local customized path and environment settings
if [ -f ~/.bash_local ]; then
  . ~/.bash_local
fi

# User specific environment
if [[ $PATH != *"$HOME/.local/bin:$HOME/bin:"* ]]; then
  PATH="$HOME/.local/bin:$HOME/bin:$PATH"
fi
export PATH

# Uncomment the following line if you don't like systemctl's auto-paging feature:
# export SYSTEMD_PAGER=

if [ -d ~/.bashrc.d ]; then
  for rc in ~/.bashrc.d/*; do
    if [ -f "$rc" ]; then
      . "$rc"
    fi
  done
fi

unset rc

# Better cd
shopt -s cdspell
# autocd needs bash 4, which /bin/bash of macOS predates
shopt -s autocd 2>/dev/null

# User specific aliases and functions

# Color for ls: GNU, BusyBox and recent BSD ls take --color, and older BSD
# ls takes -G, which GNU ls reads as --no-group instead
if command ls --color=auto -d / >/dev/null 2>&1; then
  alias ls='ls --color=auto'
elif command ls -G -d / >/dev/null 2>&1; then
  alias ls='ls -G'
fi

alias info='info --vi-keys'
alias emacs='emacs --no-window-system'
alias shfmt='shfmt --indent 2 --write'
alias golines='golines --max-len=80 --tab-len=8 --write-output'

# Helix (steelix) in place of Vim, and RustPython in place of Python, where
# they are installed
if command -v hx >/dev/null; then
  alias vim='hx'
fi
if command -v rustpython >/dev/null; then
  alias python='rustpython'
  alias python3='rustpython'
fi

alias 'nh-switch'='nh os switch -- --impure'
nixos-switch() {
  local root=sudo
  command -v doas >/dev/null && root=doas
  "$root" nixos-rebuild switch --flake ~/.config/flake --impure
}

# Update package from the root of Nixpkgs repo
nixpkgs-update() {
  local update_script=maintainers/scripts/update.nix
  if [ -f "$update_script" ]; then
    nix-shell "$update_script" --argstr package "$@"
  else
    printf '%s: not in Nixpkgs root\n' "${FUNCNAME[0]}"
  fi
}

nsh() {
  if [ "$#" -eq 0 ]; then
    echo "Error: No packages specified"
    return 1
  fi

  local packages=()
  for package in "$@"; do
    packages+=("nixpkgs#$package")
  done

  nix shell "${packages[@]}"
}

# set VIM as default editor
export VISUAL=vim
export EDITOR="$VISUAL"

# Syntax highlighting for less using GNU Source-highlight
if command -v src-hilite-lesspipe.sh >/dev/null 2>&1; then
  export LESSOPEN="| src-hilite-lesspipe.sh %s"
  export LESS=' -R '
fi

# Syntax highlighting for cat using GNU Source-highlight
cat() {
  if [ $# -eq 0 ]; then
    command cat
  elif [ $# -eq 1 ] && [ -t 1 ] && [ -f "$1" ]; then
    source-highlight -f esc -i "$1" 2>/dev/null || command cat "$@"
  else
    command cat "$@"
  fi
}

# autograder, once, where it is checked out
if [ -d ~/autograder ] && [[ ":$PATH:" != *":$HOME/autograder:"* ]]; then
  PATH=~/autograder:$PATH
fi
