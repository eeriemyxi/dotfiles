function cbpaste
    set -l tmp (mktemp --suffix=.png)
    if wl-paste --type image/png > $tmp 2>/dev/null
        catbox $tmp $argv
    else
        echo "No PNG image found in clipboard." >&2
    end
    rm -f $tmp
end
