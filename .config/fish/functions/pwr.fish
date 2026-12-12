function pwr --description 'Toggle power-save mode'
    set -l state "$HOME/.cache/pwr"
    set -l boot_id (cat /proc/sys/kernel/random/boot_id)

    mkdir -p "$HOME/.cache"

    if test -f "$state"; and test (cat "$state") = "$boot_id"
        niri msg action power-on-monitors; or return
        openrgb -p on; or return
        rm -f "$state"
    else
        openrgb -p off; or return
        niri msg action power-off-monitors; or return
        echo "$boot_id" > "$state"
    end
end
