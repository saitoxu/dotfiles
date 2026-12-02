# ------------------------------
# Loader
# ------------------------------
# 読み込み順: zsh/common.zsh → zsh/profiles/${DOTFILES_PROFILE}.zsh → ~/.zshrc.local
# profile は ~/.dotfiles_profile に work / personal のいずれかを書いて指定する

DOTFILES_DIR="${HOME}/dotfiles"

source "${DOTFILES_DIR}/zsh/common.zsh"

if [ -r "${HOME}/.dotfiles_profile" ]; then
  DOTFILES_PROFILE="$(tr -d '[:space:]' < "${HOME}/.dotfiles_profile")"
fi

if [ -n "${DOTFILES_PROFILE}" ] && [ -r "${DOTFILES_DIR}/zsh/profiles/${DOTFILES_PROFILE}.zsh" ]; then
  source "${DOTFILES_DIR}/zsh/profiles/${DOTFILES_PROFILE}.zsh"
else
  echo "[dotfiles] profile が未設定です: ~/dotfiles/dotfiles.sh deploy --profile <work|personal>" >&2
fi

# マシン固有の設定（git 管理外）
if [ -r "${HOME}/.zshrc.local" ]; then
  source "${HOME}/.zshrc.local"
fi

# iTerm2で新しいタブを開いたらZellijを起動する（Zellijの中では起動しない）
if [[ -z "$ZELLIJ" && "$TERM_PROGRAM" == "iTerm.app" ]] && (( $+commands[zellij] )); then
  exec zellij
fi

# vim: set ft=sh :
