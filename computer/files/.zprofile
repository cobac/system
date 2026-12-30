export SSH_AUTH_SOCK="${XDG_RUNTIME_DIR:-/run/user/$(id -u)}/ssh-agent.socket"

if [[ -o interactive && -z $WAYLAND_DISPLAY && -z $DISPLAY && $XDG_VTNR == 1 && ! -e ~/.no-sway ]] && (( $+commands[sway] )); then
    export SSH_ASKPASS="$HOME/.local/bin/ssh-askpass-who"
    export XDG_CURRENT_DESKTOP=sway
    export XDG_SESSION_TYPE=wayland
    exec sway
fi
