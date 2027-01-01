export EDITOR=nvim VISUAL=nvim
export BAT_THEME="Catppuccin Mocha"
export LESSOPEN='|~/.lessfilter %s'

alias ls=eza la='eza -a'

# fzf
export FZF_DEFAULT_COMMAND='fd --type f --strip-cwd-prefix --hidden --follow --exclude .git'
export FZF_DEFAULT_OPTS="--layout=reverse --height 70% --info=inline --border --margin=1 --padding=1 \
--color=bg+:#313244,bg:#1e1e2e,spinner:#f5e0dc,hl:#f38ba8 \
--color=fg:#cdd6f4,header:#f38ba8,info:#cba6f7,pointer:#f5e0dc \
--color=marker:#f5e0dc,fg+:#cdd6f4,prompt:#cba6f7,hl+:#f38ba8"
export FZF_CTRL_T_COMMAND=$FZF_DEFAULT_COMMAND
export FZF_CTRL_T_OPTS="
--preview 'bat --color=always --style=numbers {}'
--bind 'ctrl-/:change-preview-window(down|hidden|)'"
export FZF_CTRL_R_OPTS="
--preview 'echo {}' --preview-window up:3:hidden:wrap
--bind 'ctrl-/:toggle-preview'
--bind 'ctrl-y:execute-silent(echo -n {2..} | pbcopy)+abort'
--color header:italic
--header 'Press CTRL-Y to copy command into clipboard'"
export FZF_ALT_C_COMMAND='fd --type d --strip-cwd-prefix --hidden --follow --exclude .git'
export FZF_ALT_C_OPTS="--preview 'eza --tree --level=2 --color=always {}'"

# Plugins: listed in ~/.zsh_plugins.txt
fpath=(/opt/homebrew/opt/antidote/share/antidote/functions $fpath)
autoload -Uz antidote
# kind:defer plugins: don't redraw the prompt (a starship run) after each one
zstyle ':antidote:bundle:*' defer-options '-p'

# One completion dump per zsh version: /bin/zsh and Homebrew's can't share one
ZSH_COMPDUMP=${XDG_CACHE_HOME:-$HOME/.cache}/zsh/zcompdump-$ZSH_VERSION
zstyle ':zephyr:plugin:*' use-cache yes
zstyle ':zephyr:plugin:homebrew:alias' skip yes
zstyle ':zephyr:plugin:completion' immediate yes
# Homebrew git's _git shadows zsh's own, which the fzf-tab git previews rely on
autoload -Uz /usr/share/zsh/*/functions/_git
# Bind zsh-vi-mode's keys while it loads, so fzf's below win
ZVM_INIT_MODE=sourcing

antidote load
# zephyr's directory plugin turns these on: > would refuse to overwrite and
# * would match dotfiles, also in Claude Code, which copies these options
setopt clobber no_glob_dots
# brew shellenv exports it, and nested shells would then rebuild the completion dump
typeset +x FPATH
# cached-eval (zephyr) reruns the command once its output is 20 hours old
cached-eval fzf --zsh 2>/dev/null

# Prompt: ~/.config/starship.toml
cached-eval starship init zsh --print-full-init
unset RPROMPT
# Collapse past prompts to the bare symbol
transient-prompt() { PROMPT='%F{green}❯%f ' zle reset-prompt; }
autoload -Uz add-zle-hook-widget && add-zle-hook-widget line-finish transient-prompt

# fzf-tab previews. The format must come after zephyr's: $group is the formatted text
zstyle ':completion:*' format '[%d]'
zstyle ':fzf-tab:*' switch-group ',' '.'
zstyle ':fzf-tab:complete:*:*' fzf-preview 'less ${(Q)realpath}'
zstyle ':fzf-tab:complete:(kill|ps):argument-rest' fzf-preview \
    '[[ $group == "[process ID]" ]] && ps -p $word -o command= -ww'
zstyle ':fzf-tab:complete:(kill|ps):argument-rest' fzf-flags --preview-window=down:3:wrap
zstyle ':fzf-tab:complete:git-(add|diff|restore):*' fzf-preview 'git diff $word | delta'
zstyle ':fzf-tab:complete:git-log:*' fzf-preview 'git log --color=always $word'
zstyle ':fzf-tab:complete:git-show:*' fzf-preview 'git show --color=always $word | delta'
zstyle ':fzf-tab:complete:git-help:*' fzf-preview 'git help $word | bat -plman --color=always'
zstyle ':fzf-tab:complete:git-checkout:*' fzf-preview \
    'case "$group" in
"[modified file]") git diff $word | delta ;;
"[recent commit object name]") git show --color=always $word | delta ;;
*) git log --color=always $word ;;
esac'
zstyle ':fzf-tab:complete:brew-(install|uninstall|search|info):*-argument-rest' fzf-preview 'brew info $word'
zstyle ':fzf-tab:complete:tldr:argument-*' fzf-preview 'tldr --color always $word'
zstyle ':fzf-tab:complete:-command-:*' fzf-preview \
    'tldr --color always "$word" 2>/dev/null || MANWIDTH=$FZF_PREVIEW_COLUMNS man "$word" 2>/dev/null || which "$word" || echo "${(P)word}"'

[[ $INSIDE_EMACS == ghostel* ]] && source "$EMACS_GHOSTEL_PATH/etc/shell/ghostel.zsh"
[[ -r ~/.venv/bin/activate ]] && source ~/.venv/bin/activate

# API keys for the travel-hacker plugin live in one pass entry (KEY=value lines),
# so launching costs a single gpg decrypt; only claude gets them
claude() {
    local -a keys=(${(f)"$(pass show travel-hacker 2>/dev/null)"})
    (($#keys)) && local -x $keys
    command claude "$@"
}
