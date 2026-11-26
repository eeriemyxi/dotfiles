export MANPATH="/usr/local/man:$MANPATH"
export LANG=en_US.UTF-8
export EDITOR="emacs"
export SUDO_EDITOR="nvim"
export XDG_CONFIG_HOME="$HOME/.config/"
export TERM="xterm-256color"

# https://mise.jdx.dev/installing-mise.html
# export PATH=$HOME/.local/share/mise/shims:$PATH

# Nim
# https://nim-lang.org/install.html
export PATH=$HOME/Documents/tools/nim/bin:$PATH
export PATH=$HOME/.nimble/bin:$PATH

# https://github.com/eeriemyxi/sper
export SPER_LICENSE_DIR="$HOME/Documents/licenses"

# https://github.com/jarun/nnn/
# theme (gruvbox)
BLK="08" CHR="0E" DIR="0C" EXE="0A" REG="0F" HARDLINK="0F" SYMLINK="0D" MISSING="09" ORPHAN="09" FIFO="0B" SOCK="0C" OTHER="0F"
export NNN_FCOLORS="$BLK$CHR$DIR$EXE$REG$HARDLINK$SYMLINK$MISSING$ORPHAN$FIFO$SOCK$OTHER"
export NNN_PLUG='f:fzplug;n:kak_open'

# Distrobox
export PATH=$HOME/.distrobox/bin:$PATH

# Android
export ANDROID_HOME=$HOME/.android/sdk
export PATH=$PATH:$ANDROID_HOME/platform-tools
export GRADLE_USER_HOME=$HOME/.config/gradle
export PATH=$PATH:$ANDROID_HOME/ndk/28.0.12674087/toolchains/llvm/prebuilt/linux-x86_64/bin
export PATH=$PATH:$HOME/Documents/tools/kotlin-language-server/server/build/install/server/bin

export PATH=$HOME/.local/bin:$PATH
export PATH=/var/lib/flatpak/exports/bin:$PATH

# Wine
export WINEPREFIX=$HOME/.wineprefixes/home
export WINEARCH=win64

export SSH_AUTH_SOCK="$XDG_RUNTIME_DIR/ssh-agent.socket"

export XCURSOR_THEME=Bibata-Modern-Ice
export XCURSOR_SIZE=24


# Added by Antigravity CLI installer
export PATH="/home/myxi/.local/bin:$PATH"
