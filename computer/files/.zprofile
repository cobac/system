if [[ -o interactive && -z $WAYLAND_DISPLAY && -z $DISPLAY && $XDG_VTNR == 1 && ! -e ~/.no-sway ]] && (( $+commands[sway] )); then
    export XDG_CURRENT_DESKTOP=sway
    export XDG_SESSION_TYPE=wayland
    exec sway
fi
