#!/usr/bin/env bash
# zsh fuzzy caps autocomplete and Plugins
autoload -Uz compinit && compinit
zstyle ':completion:*' matcher-list 'm:{a-z}={A-Za-z}'
source /opt/homebrew/share/zsh-autosuggestions/zsh-autosuggestions.zsh
source /opt/homebrew/share/zsh-syntax-highlighting/zsh-syntax-highlighting.zsh

export VISUAL="nano"
export LESSHISTFILE=-
export SHELL_SESSIONS_DISABLE=1
export OLLAMA_HOST="100.112.227.27:11434"
export OLLAMA_NO_CLOUD=1
export HOMEBREW_CASK_OPTS="--appdir=~/Applications"
export PATH=$HOME/.local/bin:/opt/homebrew/sbin:/opt/homebrew/bin:$HOME/Qt/6.10.3/macos/bin:$PATH
eval "$(brew shellenv)"

# named directories
export ic="/Users/leaf/Library/Mobile Documents/com~apple~CloudDocs/"
export sf="/Users/leaf/Documents/College/"
export sd="/Volumes/Leafs Media"

# quit the Emacs behind emacs-ghostty-web (same as M-x kill-emacs)
alias emacs-stop='emacsclient -q -e "(kill-emacs)" 2>/dev/null'

# My fun tools
alias q='qlmanage -p'
alias ani-cli='ani-cli -q 1080'
alias tailscale='/Applications/Tailscale.app/Contents/MacOS/Tailscale'
alias fixapp='xattr -dr com.apple.quarantine'
alias backupbrew='brew bundle dump --global --force'
alias update='brew update && brew upgrade --yes --quiet && \
      echo "\033[34m==>\033[0m Updating TLDR pages..." && tldr --update && \
      echo "\033[34m==>\033[0m Updating global Node.js..." && npm install -g npm@latest && npm update -g'
alias upskills='npx -y skills update --global'
alias upnode='npx -y npm-check-updates --cooldown 7d -u && npm install'
alias fixnode='brew unlink node && brew link --overwrite node'
mkicon() {
  xcrun actool "$1" --compile . --platform macosx --minimum-deployment-target 26.0 --app-icon "${1%.*}" --output-partial-info-plist ./partial.plist
}
shrinkpdf() {
  if [ "$#" -lt 2 ]; then
    echo "Usage: shrinkpdf <input.pdf> <output.pdf> [screen|ebook|printer]"
    return 1
  fi
  local preset="${3:-ebook}"
  gs -sDEVICE=pdfwrite -dCompatibilityLevel=1.4 -dPDFSETTINGS="/$preset" -dNOPAUSE -dQUIET -dBATCH \
    -sOutputFile="$2" \
    "$1"
}

# My BSD utils
alias myip='ifconfig | grep "inet "'
alias ctar='tar -czvf'
alias xtar='tar -xzvf'
alias ttar='tar -tzvf'
