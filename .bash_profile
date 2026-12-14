# .bash_profile

# Start the local graphical session once per boot (or when gpulayout requests a restart).
# If X exits without a restart marker, stay on tty1 for recovery.
if [[ -z ${SSH_TTY:-} && -z ${DISPLAY:-} && ${XDG_VTNR:-0} == 1 && -n ${XDG_RUNTIME_DIR:-} ]]; then
    if [[ ! -e $XDG_RUNTIME_DIR/qtile-autostart-attempted || -e $XDG_RUNTIME_DIR/displayctl/restart-x ]]; then
        touch "$XDG_RUNTIME_DIR/qtile-autostart-attempted"
        rm -f "$XDG_RUNTIME_DIR/displayctl/restart-x"
        while true; do
            /usr/bin/startx
            if [[ -e $XDG_RUNTIME_DIR/displayctl/restart-x ]]; then
                rm -f "$XDG_RUNTIME_DIR/displayctl/restart-x" && [[ ! -e $XDG_RUNTIME_DIR/displayctl/restart-x ]] && continue
            fi
            break
        done
    fi
fi

if [[ -f ~/.bashrc ]]; then
    source ~/.bashrc
fi
