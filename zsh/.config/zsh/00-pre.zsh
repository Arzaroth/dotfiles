#  ______                            _               _
# (_____ \                      _   (_)_            | |
#  _____) )___ ___  ____  ____ | |_  _| |_ _   _  _ | | ____
# |  ____/ ___) _ \|    \|  _ \|  _)| |  _) | | |/ || |/ _  )
# | |   | |  | |_| | | | | | | | |__| | |_| |_| ( (_| ( (/ /
# |_|   |_|   \___/|_|_|_| ||_/ \___)_|\___)____|\____|\____)
#                        |_|

# ---- Shell options ----
setopt re_match_pcre
setopt extended_glob
setopt auto_cd
setopt nohashdirs
setopt interactivecomments
unsetopt beep

bindkey \^U backward-kill-line
bindkey \^H backward-kill-word

# ---- OMZ knobs ----
typeset -gx HYPHEN_INSENSITIVE=true
typeset -gx COMPLETION_WAITING_DOTS=true
typeset -gx ENABLE_CORRECTION=true

typeset -gx HIST_STAMPS="yyyy-mm-dd"
typeset -gx HISTSIZE=50000000
typeset -gx SAVEHIST=10000000
typeset -gx HISTFILE="${HOME}/.zsh_history"

# ---- Source the shared profile ----
[[ -r "${HOME}/.profile" ]] && source "${HOME}/.profile"

autoload -Uz add-zsh-hook

_report_cwd() {
    print -n "\e]1337;CurrentDir=${PWD}\a"
}
add-zsh-hook precmd _report_cwd

# A TUI killed with its ssh connection never turns its modes off. The kitty
# keyboard stack is per screen, so pop it on both sides of leaving the alternate
# one. 1047 rather than 1049, which would also move the cursor.
_reset_terminal_modes() {
    [[ -t 1 && $TERM != (dumb|linux) ]] || return 0
    print -n '\e[?1000l\e[?1002l\e[?1003l\e[?1004l\e[?1005l\e[?1006l\e[?1015l\e[?1016l'
    print -n '\e[<99u\e[?1047l\e[<99u\e[>4m\e[?25h'
}
add-zsh-hook precmd _reset_terminal_modes

if [[ -n $GHOSTTY_RESOURCES_DIR && $TERM == xterm-ghostty && -z $ZELLIJ && -z $TMUX ]]; then
    source "$GHOSTTY_RESOURCES_DIR"/shell-integration/zsh/ghostty-integration
fi
