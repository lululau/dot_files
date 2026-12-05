[[ `uname` == Darwin ]] && ulimit -n 200000
ulimit -u 2128

setopt +o nomatch

[[ $TERM == "tramp" || $TERM == "dumb" ]] && unsetopt zle && PS1='$ ' && return

# Path to your oh-my-zsh configuration.
if { uname | grep -q Linux; } && [ -e $HOME/liuxiang ] ; then
    ZSH=$HOME/liuxiang/.oh-my-zsh
    export CONFIGDIR=$HOME/liuxiang/.config
else
    ZSH=$HOME/.oh-my-zsh
    export CONFIGDIR=$HOME/.config
fi

# Set name of the theme to load.
# Look in ~/.oh-my-zsh/themes/
# Optionally, if you set this to "random", it'll load a random theme each
# time that oh-my-zsh is loaded.
# ZSH_THEME="liuxiang"
# ZSH_THEME="spaceship"

# Set to this to use case-sensitive completion
#CASE_SENSITIVE="true"

# Comment this out to disable bi-weekly auto-update checks
DISABLE_AUTO_UPDATE="true"

# Uncomment to change how often before auto-updates occur? (in days)
# export UPDATE_ZSH_DAYS=13

# Uncomment following line if you want to disable colors in ls
# DISABLE_LS_COLORS="true"

# Uncomment following line if you want to disable autosetting terminal title.
# DISABLE_AUTO_TITLE="true"

# Uncomment following line if you want to disable command autocorrection
# DISABLE_CORRECTION="true"

# Uncomment following line if you want red dots to be displayed while waiting for completion
# COMPLETION_WAITING_DOTS="true"

# Uncomment following line if you want to disable marking untracked files under
# VCS as dirty. This makes repository status check for large repositories much,
# much faster.
# DISABLE_UNTRACKED_FILES_DIRTY="true"

# Which plugins would you like to load? (plugins can be found in
# ~/.oh-my-zsh/plugins/*)
# Custom plugins may be added to ~/.oh-my-zsh/custom/plugins/
# plugins=(git autojump battery colorize colored-man command-not-found compleat cp
#          cpanm encode64 gem github gnu-utils go golang history jruby macports
#          mvn mysql-macports node npm macos perl pip python rails rake rsync ruby
#          rvm safe-paste scala screen svn terminalapp terminitor textmate themes
#          bundler httpie ack2 funcfind gemcd alibas vagrant tmux)

UNBUNDLED_COMMANDS=(rubocop)

plugins=(autojump
         autopair
         brew
         compleat
         common-aliases
         copybuffer
         zsh-docker-aliases
         gemcd
         git
         macos
         rails
         tmux
         # tmux-pane-words
         virtualenv
         project-root
         # kubectl
         zsh-autosuggestions
         # zsh-brew-services
         # zsh-completions
         you-should-use
         fzf-tab
        )

[ -z "$INSIDE_EMACS" ] && plugins+=(fast-syntax-highlighting)

export ZSH_COMPDUMP="${HOME}/.zcompdump"

source $ZSH/oh-my-zsh.sh

fpath=(~/.zsh/functions $fpath)
autoload -U zmv zcp zln

# Customize to your needs...

[ -e $CONFIGDIR/.zsh-aliases.zsh ] && source $CONFIGDIR/.zsh-aliases.zsh || source $HOME/.zsh-aliases.zsh
# unalias fd

# Linux Specific Config
if uname | grep -q Linux; then
    if [ -e $HOME/liuxiang/.zshrc ]; then
        export SHELL=/home/deploy/liuxiang/local/bin/zsh
        alias tmux='tmux -L liuxiang -f /home/deploy/liuxiang/.tmux.conf'
        alias vim="vim -u ~/liuxiang/.vimrc"
        export SCREENRC=$HOME/liuxiang/.screenrc
    fi
    alias ta='tmux attach -t'
    alias tad='tmux attach -d -t'
    alias ts='tmux new-session -s'
    alias tl='tmux list-sessions'
    alias tksv='tmux kill-server'
    alias tkss='tmux kill-session -t'
    alias e='emacsclient -t'
    alias gls=ls
    alias gsed=sed
fi

bindkey '^Xk' autosuggest-clear
bindkey '^X^k' autosuggest-clear
bindkey "^X^X" vi-cmd-mode

compdef _ack2_completion ack

function powerline_precmd() {
  export PS1="$(~/.powerline-shell.py $? --shell zsh 2> /dev/null)"
}

function install_powerline_precmd() {
  for s in "${precmd_functions[@]}"; do
    if [ "$s" = "powerline_precmd" ]; then
      return
    fi
  done
  precmd_functions+=(powerline_precmd)
}

function zz() {
  if [ "$TERM2NARROW" = 'true' ]; then
    TERM2NARROW=false
  else
    TERM2NARROW=true
  fi
}

# install_powerline_precmd

stty -ixon -ixoff


function omz_termsupport_preexec () {
  emulate -L zsh
  setopt extended_glob
  local CMD=${1[(wr)^(*=*|sudo|ssh|rake|-*)]:gs/%/%%}
  local LINE="${2:gs/%/%%}"
  title $ZSH_THEME_TERM_TAB_TITLE_IDLE $ZSH_THEME_TERM_TITLE_IDLE
}


function jj() {
  cd "$({dirs -pl; j -s | sed -n '/^_______/!p; /^_______/q'  | cut -d$'\t' -f2; } | fzf)"
}

# function rm() {
#   echo '~~~~ Use mm instead in interactvie shell!  ~~~~'
#   echo
#   mm --help
# }

set -o interactivecomments


function poe() {
  if [ "$1" = "active" -o "$1" = "a" -o "$1" = use ]; then
    source $(poetry env info --path)/bin/activate
  elif [ "$1" = "deactive" -o "$1" = "d" -o "$1" = unuse ]; then
    deactivate
  else
    poetry "$@"
  fi
}

function poea() {
  poe active
}

# function gi() { curl -L -s https://www.gitignore.io/api/$@ ;}

autoload -U perl-subs
zle -N perl-subs
bindkey '^xs' perl-subs

source $HOME/.space.zsh

source $ZSH/functions/zce.zsh

export FZF_TMUX=1
export FZF_TMUX_HEIGHT=40%
export FZF_DEFAULT_OPTS="-x -m --history=$HOME/.fzf_history --history-size=10000 --bind 'ctrl-n:down,ctrl-p:up,alt-n:next-history,alt-p:previous-history,ctrl-l:jump,alt-a:select-all,ctrl-alt-j:half-page-down,ctrl-alt-k:half-page-up,alt-j:page-down,alt-k:page-up',ctrl-t:top"

[ -f ~/.fzf.zsh ] && source ~/.fzf.zsh

# function command_not_found_handler() {
#   if echo -n "$1" | grep -q '^-[0-9]\{1,2\}$'; then
#     num=$1
#     shift
#     CLICOLOR_FORCE= ls -l "$@" | tail $num
#   elif echo -n "$1" | grep -q '^[0-9]\{1,2\}$'; then
#     num=$1
#     shift
#     CLICOLOR_FORCE= ls -l "$@" | head -$num
#   elif [ $# -eq 1  ]; then
#     if echo $1 | grep -q  '^[0-9]\{6\}$'; then
#       alibas Unode221-boss.et2 "$1"
#     elif echo $1 | grep -q  '^[0-9]\{7\}$'; then
#       alibas web"${1:0:1}" "${1:1}"
#     elif echo $1 | grep -q  '^[0-9]\{8\}$'; then
#       if [ "${1:0:1}" = w ]; then
#           alibas web"${1:1:1}" "${1:2}"
#       elif [ "${1:0:1}" = j ]; then
#           alibas job"${1:1:1}" "${1:2}"
#       elif [ "${1:0:1}" = d ]; then
#           alibas db"${1:1:1}" "${1:2}"
#       fi
#     elif echo "$1" | grep -q '^ '; then
#       ruby_exp=$(echo "$1" | perl -e '$x = join("", <>); $x =~ s/#(?!{)(.*?)#(?!{)/;system(%{$1});/gs; print $x')
#       ruby -e "$ruby_exp"
#     else
#         return 127
#     fi
#   else
#     return 127
#   fi
# }


precmd() {
  pwd > /tmp/iterm2_pwd
  printf '\e]51;E"update-pwd" "%s/"\e\\' "$PWD"
}

if [[ "$TERM" == "dumb" ]]
then
  unsetopt zle
  unsetopt prompt_cr
  unsetopt prompt_subst
  unfunction precmd
  unfunction preexec
  PS1='$ '
fi
export ZSH_AUTOSUGGEST_HIGHLIGHT_STYLE='fg=8'
export ZSH_THEME_TERM_TAB_TITLE_IDLE="%20<..<%~%<<" #20 char left truncated PWD
# White background, black text for global aliases
(( $+FAST_HIGHLIGHT_STYLES )) && FAST_HIGHLIGHT_STYLES[global-alias]='bg=green,fg=black'


# for shell-pop
if [ -n "$INSIDE_EMACS" ]
   export ZSH_AUTOSUGGEST_HIGHLIGHT_STYLE='fg=102'
then
  # alias ag='ag --color-match=33'
  # chpwd() { print -P "\033AnSiTc %d" }
  # print -P "\033AnSiTu %n"
  # print -P "\033AnSiTc %d"
  source $HOME/.zlogin
fi

# source ~/.xsh

if [ -z "$INSIDE_EMACS" ]; then
  if { uname | grep -q Linux; } && [ -e $HOME/liuxiang ] ; then
    source $HOME/liuxiang/.iterm2_shell_integration.zsh
  else
    source ~/.iterm2_shell_integration.zsh
  fi
fi

function sat() {
  lines=$[$(tput lines) - 4]
  cat $@ | head -n $lines
}

function hat() {
  lines=$[$(tput lines)/2 - 2]
  cat $@ | head -n $lines
}

function px() {
  if [ "$1" = on ]; then
    export http_proxy=http://127.0.0.1:1087;export https_proxy=http://127.0.0.1:1087;
    echo "http_proxy=$http_proxy\nhttps_proxy=$https_proxy"
  elif [ "$1" = off ]; then
    unset http_proxy; unset https_proxy
    echo "http_proxy=$http_proxy\nhttps_proxy=$https_proxy"
  elif [ "$1" =~ '^[0-9]+$' ]; then
    export http_proxy=http://127.0.0.1:$1;export https_proxy=http://127.0.0.1:$1;
    echo "http_proxy=$http_proxy\nhttps_proxy=$https_proxy"
  elif [ "$2" =~ '^[0-9]+$' ]; then
    export http_proxy=http://$1:$2;export https_proxy=http://$1:$2;
    echo "http_proxy=$http_proxy\nhttps_proxy=$https_proxy"
  else
    echo "http_proxy=$http_proxy\nhttps_proxy=$https_proxy"
  fi
}

source $HOME/.oh-my-zsh/custom/plugins/zsh-histdb/sqlite-history.zsh
autoload -Uz add-zsh-hook
add-zsh-hook precmd histdb-update-outcome
# source $HOME/.oh-my-zsh/custom/plugins/zsh-histdb/histdb-interactive.zsh
# bindkey '^r' _histdb-isearch

_zsh_autosuggest_strategy_histdb_top() {
  local query="PRAGMA case_sensitive_like = 1; select commands.argv from
history left join commands on history.command_id = commands.rowid
left join places on history.place_id = places.rowid
where commands.argv LIKE '$(sql_escape $1)%'
group by commands.argv
order by places.dir != '$(sql_escape $PWD)', count(*) desc limit 1"
  suggestion=$(_histdb_query "$query")
}

_zsh_autosuggest_strategy_histdb_recent() {
  local query="PRAGMA case_sensitive_like = 1; select commands.argv from
history left join commands on history.command_id = commands.rowid
left join places on history.place_id = places.rowid
where commands.argv LIKE '$(sql_escape $1)%'
order by history.start_time desc limit 1"
  suggestion=$(_histdb_query "$query")
}

ZSH_AUTOSUGGEST_STRATEGY=histdb_recent

# source ~/.profile
if [ -e ~/.jenv/bin ]; then
  export PATH="$HOME/.jenv/bin:$PATH"
  eval "$(jenv init -)"
fi

eval "$(starship init zsh)"

# 窄终端（宽度 < 90，如 tmux 分屏）时切换精简 starship 配置：
# 去掉所有语言/包版本号模块，目录截短为 fish 风格
precmd_starship_width() {
  if (( ${COLUMNS:-90} < 90 )); then
    export STARSHIP_CONFIG="$HOME/.config/starship-narrow/starship.toml"
  else
    unset STARSHIP_CONFIG
  fi
}
autoload -Uz add-zsh-hook
add-zsh-hook precmd precmd_starship_width
precmd_starship_width  # 首次立即生效

[ -e "$HOME/Library/Preferences/org.dystroy.broot/launcher/bash/br" ] && source $HOME/Library/Preferences/org.dystroy.broot/launcher/bash/br

# Do not start a new empty ssh-agent over a forwarded agent.
# Only start a local agent when none is available (no ForwardAgent).
if [ -n "$SSH_CLIENT" ] && { [ -z "$SSH_AUTH_SOCK" ] || [ ! -S "$SSH_AUTH_SOCK" ]; }; then
  eval "$(ssh-agent)" &>/dev/null
fi

zle-keymap-select () {
  zle reset-prompt
  case $KEYMAP in
    vicmd) printf "\e[2 q";;
    viins|main) printf "\e[5 q";;
  esac
}
zle -N zle-keymap-select


me() {
  local file="$1"
  if [ -z "$file" ]; then
    file="$PWD"
  fi
  local host_name=$HOST
  printf "\e]51;E\"find-remote-file\" \"%s\" \"%s\"\e\\" "$file" "$host_name"
}

sme() {
  local file="$1"
  if [ -z "$file" ]; then
    file="$PWD"
  fi
  local host_name=$HOST
  printf "\e]51;E\"sudo-find-remote-file\" \"%s\" \"%s\"\e\\" "$file" "$host_name"
}


autoload -U +X bashcompinit && bashcompinit
complete -o nospace -C /usr/local/bin/bitcomplete bit

function set_vim_cursor_type() {
  echo "$3" | grep -q '^\(vim\|vi\|nvim\|=vim\)' && echo -ne '\e[2 q'
}

preexec_functions+=(set_vim_cursor_type)

HISTDB_GHOSTEL_SESSION=$RANDOM

function save_history_to_ghostel() {
  local cmd="${1[0, -2]}"
  for boring in "${_BORING_COMMANDS[@]}"; do
    [[ "$cmd" == "$boring"* ]] && return 0
  done
  local pwd=$PWD
  local started=$(date +%s)
  local host_name=$HOST
  printf "\e]51;E\"save-zsh-history\" \"%s\" \"%s\" \"%s\" \"%s\" \"%s\"\e\\" "$HISTDB_GHOSTEL_SESSION" "$host_name" "$cmd" "$pwd" "$started"
  return 0
}

function update_history_outcome_to_ghostel() {
  local retval=$?
  local finished=$(date +%s)
  local host_name=$HOST
  printf "\e]51;E\"update-zsh-history-outcome\" \"%s\" \"%s\" \"%s\" \"%s\"\e\\" "$HISTDB_GHOSTEL_SESSION" "$host_name" "$retval" "$finished"
}

# autoload -Uz add-zsh-hook
add-zsh-hook precmd update_history_outcome_to_ghostel
zshaddhistory_functions+=(save_history_to_ghostel)

function download() {
  local file=$1
  if [ "$file[1]" != "/" ]; then
    file="$PWD/$file"
  fi
  printf "\e]51;E\"download\" \"%s\"\e\\" "$file"
}

function upload() {
  printf "\e]51;E\"upload\" \"%s\"\e\\" "$PWD"
}

function helm-dired-history-update() {
  emacsclient -n -q --eval "(helm-dired-history--update \"$PWD\")" &> /dev/null
}

function recentf-add-file() {
  local first_arg=$1
  local arg
  for arg (${(z)first_arg}); do
    if [ -d $arg ]; then
      emacsclient -n -q --eval "(helm-dired-history--update \"${(Q)arg:a}\")" &> /dev/null
    elif [ -f "$arg" ]; then
      emacsclient -n -q --eval "(recentf-add-file \"${(Q)arg:a}\")" &> /dev/null
    fi
  done
}

# chpwd_functions+=(helm-dired-history-update)
# preexec_functions+=(recentf-add-file)

# textra
export TEXTRA_INSTALL="$HOME/.textra"
export PATH="$TEXTRA_INSTALL/bin:$PATH"


zstyle ':fzf-tab:*' fzf-command ftb-tmux-popup


### Codex CLI setup - start
# export CODEX_CLI_PATH=$HOME/.cli-co-pilot
# source "$CODEX_CLI_PATH/scripts/zsh_plugin.zsh"
# bindkey '^G' create_completion
### Codex CLI setup - end

# # Shell-GPT integration ZSH v0.1
# _sgpt_zsh() {
#   if [[ -n "$BUFFER" ]]; then
#     _sgpt_prev_cmd=$BUFFER
#     BUFFER+="⌛"
#     zle -I && zle redisplay
#     BUFFER=$(sgpt sh "$_sgpt_prev_cmd")
#     zle end-of-line
#   fi
# }
# zle -N _sgpt_zsh
# bindkey '^X^G' _sgpt_zsh

# Shell-GPT integration ZSH v0.1

# function _xplr_cd() {
#   setopt localoptions pipefail 2> /dev/null
#   local result="$(<$TTY xplr)"
#   if [ -e "$result" ]; then
#     dir=$result
#     if [ -f $dir ]; then
#       dir=$(dirname "$dir")
#     fi
#     cd "$dir"
#     zle -K main
#     zle redisplay
#     local ret=$?
#     reset-prompt
#     typeset -f zle-line-init >/dev/null && zle zle-line-init
#     omz_termsupport_precmd
#     return $ret
#   fi
# }
# zle -N _xplr_cd
# bindkey $'\ex' _xplr_cd

function _xplr_cd2() {
  local result="$(xplr)"
  if [ -e "$result" ]; then
    dir=$result
    if [ -f "$dir" ]; then
      dir=$(dirname "$dir")
    fi
    cd "$dir"
  fi
}

function yy() {
	local tmp="$(mktemp -t "yazi-cwd.XXXXXX")"
	yazi "$@" --cwd-file="$tmp"
	if cwd="$(cat -- "$tmp")" && [ -n "$cwd" ] && [ "$cwd" != "$PWD" ]; then
		cd -- "$cwd"
	fi
	command rm -f -- "$tmp"
}

bindkey -s $'\ex' 'yy\n'

goto_tmux_last_pwd.widget() {
  local value=$(tmux show-environment -g TMUX_LAST_PWD 2> /dev/null | cut -d= -f2)
  if [ -d "$value" ]; then
    cd "$value"
  fi
  zle -K main
  local ret=$?
  reset-prompt
  typeset -f zle-line-init >/dev/null && zle zle-line-init
  omz_termsupport_precmd
  return $ret
}

zle -N goto_tmux_last_pwd.widget


goto_project_root.widget() {
  local value=$(project_root)
  if [ -d "$value" ]; then
    cd "$value"
  fi
  zle -K main
  local ret=$?
  reset-prompt
  typeset -f zle-line-init >/dev/null && zle zle-line-init
  omz_termsupport_precmd
  return $ret
}

zle -N goto_project_root.widget

# Also bind to alt+-
bindkey '^x^o^a' goto_tmux_last_pwd.widget

# Also bind to alt+shift+p
bindkey '^x^o^b' goto_project_root.widget


setopt ignore_eof
function exit-tmux-or-shell() {
    if [ -n "$BUFFER" ]; then
        zle delete-char
    else
        if [ -n "$TMUX" ]; then
            tmux detach-client
        else
            exit
        fi
    fi
}
zle -N exit-tmux-or-shell
bindkey '^d' exit-tmux-or-shell

eval "$(luarocks path --lua-version 5.1)"

# . "$HOME/.grit/bin/env"

# [ -f $HOMEBREW_PREFIX/share/forgit/forgit.plugin.zsh ] && source $HOMEBREW_PREFIX/share/forgit/forgit.plugin.zsh

[[ "$TERM_PROGRAM" == "kiro" ]] && . "$(kiro --locate-shell-integration-path zsh)"

export SCRCPY_SERVER_PATH=/Applications/极空间.app/Contents/Resources/app.asar.unpacked/bin/platform-tools/scrcpy-server
export PATH=$PATH:/Applications/极空间.app/Contents/Resources/app.asar.unpacked/bin/platform-tools
export PAGER='nvim +Man!'

# OpenClaw Completion
if [ -f "$HOME/.openclaw/completions/openclaw.zsh" ]; then
  source "$HOME/.openclaw/completions/openclaw.zsh"
fi

# opencli completion
if [ -f "$HOME/.zsh/completions/_opencli" ]; then
  fpath=($HOME/.zsh/completions $fpath)
fi

export NVM_DIR="$HOME/.config/nvm"
[ -s "$NVM_DIR/nvm.sh" ] && \. "$NVM_DIR/nvm.sh"  # This loads nvm
[ -s "$NVM_DIR/bash_completion" ] && \. "$NVM_DIR/bash_completion"  # This loads nvm bash_completion

# --- OSC 7 CWD report for Emacs ghostel buffers (added 2026-10-29) ---
# 给 ghostel buffer 报告工作目录：ghostel 解析 OSC 7 后更新 buffer 的
# default-directory，dired-jump 即可落到真实 CWD。覆盖两个场景：
# 1) 本地/远端 tmux 内的 zsh（ghostel 自动注入只作用于它直接 spawn 的
#    shell，进不了 tmux pane；tmux 会吞裸 OSC，需 DCS passthrough 包装，
#    ~/.tmux.conf 已开 allow-passthrough）；
# 2) 本机作为 ssh 目标时被 ghostel 连入（此时走的就是这份 .zshrc）。
# 本地 ghostel 直跑 zsh 的场景无需此块（ghostel 经 ZDOTDIR bootstrap 自动
# 注入自带集成）。不用 add-zsh-hook 而直接 precmd_functions+= 注册：
# 部分服务器 .zshrc vterm 段的旧笔误会覆写 add-zsh-hook，直连写法在
# 任何机器上都稳，保持全机队同一份块。
if (( ! $+functions[_lx_osc7_report] )); then
  _lx_osc7_report() {
    # dumb/空 TERM（TRAMP、串口控制台等）下不要吐转义序列
    [[ $TERM == dumb || -z $TERM ]] && return 0
    local host
    host=$(command hostname 2>/dev/null) || host=$HOST
    [[ -n $host ]] || host=$HOST
    if [[ -n $TMUX ]]; then
      builtin printf '\ePtmux;\e\e]7;kitty-shell-cwd://%s%s\a\e\\' "$host" "$PWD"
    else
      builtin printf '\e]7;kitty-shell-cwd://%s%s\a' "$host" "$PWD"
    fi
  }
  precmd_functions+=(_lx_osc7_report)
fi

# In an SSH terminal, open this Mac's paths in the connecting Ghostel's Emacs.
# Keep the existing ~/bin/ee behavior for local sessions.
ee() {
  emulate -L zsh
  local tmux_ssh
  if [[ -n $TMUX && -n $TMUX_PANE ]]; then
    tmux_ssh=$(command tmux show-environment -t "$TMUX_PANE" SSH_CONNECTION 2>/dev/null)
  fi
  if [[ -z $SSH_CONNECTION && $tmux_ssh != SSH_CONNECTION=* ]]; then
    command ee "$@"
    return $?
  fi
  if (( $# != 1 )); then
    print -u2 'usage: ee FILE_OR_DIRECTORY'
    return 2
  fi
  if [[ ! -e $1 ]]; then
    print -u2 -- "ee: path does not exist: $1"
    return 1
  fi

  local absolute_path=${1:A} encoded
  encoded=$(builtin printf '%s' "$absolute_path" | command base64 | command tr -d '\n') || return 1
  if [[ -n $TMUX ]]; then
    builtin printf '\ePtmux;\e\e]52;e;ee %s\a\e\\' "$encoded"
  else
    builtin printf '\e]52;e;ee %s\a' "$encoded"
  fi
}
