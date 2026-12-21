############################################
#           Helper Functions
############################################

# colors
_color_red='\033[1;31m'
_color_green='\033[1;32m'
_color_yellow='\033[1;33m'
_color_blue='\033[1;34m'
_color_magenta='\033[1;35m'
_color_cyan='\033[1;36m'
_color_reset='\033[0m'

_print_error() {
    2>&1 echo -e "${_color_red}${@}${_color_reset}"
}

_print_info() {
    echo -e "${_color_cyan}${@}${_color_reset}"
}

_print_warning() {
    2>&1 echo -e "${_color_yellow}${@}${_color_reset}"
}

# functions to add paths to the PATH variable and avoid duplicates
_remove_from_path(){
    local dir="$1"
    [ -n "$dir" ] || return
    if [ -n "${ZSH_VERSION:-}" ]; then
        # zsh's path array is tied to PATH. Compare literally, including wildcards.
        local entry
        local -a kept
        kept=()
        for entry in "${path[@]}"; do
            [[ "$entry" == "$dir" ]] || kept+=("$entry")
        done
        path=("${kept[@]}")
        export PATH
        return
    fi
    PATH="$(printf %s "$PATH" | tr ':' '\n' | grep -Fxv "$dir" | paste -sd: -)"
    export PATH="$PATH"
}

_add_to_path(){
    local dir="$1"
    [ -n "$dir" ] || return
    _remove_from_path "$dir"
    PATH="${PATH:+$PATH:}$dir"
    export PATH="$PATH"
}

_push_to_path(){
    local dir="$1"
    [ -n "$dir" ] || return
    _remove_from_path "$dir"
    PATH="$dir${PATH:+:$PATH}"
    export PATH="$PATH"
}

#######################################
# => PATH
#######################################

# wrapper function to manage the path env and avoid duplicates
path(){
    case "$1" in
        ls)   printf '%s\n' "$PATH" | tr ':' '\n' ;;
        add)  [ -n "$2" ] && _add_to_path "$2" ;;
        push) [ -n "$2" ] && _push_to_path "$2" ;;
        rm)   [ -n "$2" ] && _remove_from_path "$2" ;;
        *)    1>&2 echo "usage: path [ls|add|push|rm] <dir>" ;;
    esac
}

#######################################
# => Codex
#######################################

codex(){
    local arg use_inline=0 use_local=0
    [[ $# -eq 0 || "$1" == -* || "$1" == resume ]] && use_inline=1
    # TUI's SessionStart hook needs the pane environment; the shared daemon loses it.
    [[ ${HERDR_ENV:-} == 1 && -n ${HERDR_SOCKET_PATH:-} && -n ${HERDR_PANE_ID:-} ]] && use_local=1
    for arg in "$@"; do
        case "$arg" in
            --) break ;;
            --no-alt-screen) use_inline=0 ;;
            --no-daemon) use_local=0 ;;
        esac
    done
    local -a options=()
    (( use_inline )) && options+=(--no-alt-screen)
    (( use_local )) && options+=(--no-daemon)
    command codex "${options[@]}" "$@"
}

#######################################
# => tmux
#######################################
# _tmux_has_session() {
#     tmux list-sessions -F '#{session_name}' 2>/dev/null | grep -Fxq "${1}"
# }

## shortcut to create,attach or switch tmux sessions
# t() {
#     local _session="${1}"
#
#     if [ -z "${_session}" ]; then
#         _print_warning "tmux sessions:"
#         tmux list-sessions -F '#{?session_attached,●,} #{session_name}	#{session_windows} windows	(created #{t:session_created})' 2>/dev/null | \
#             column -t -s '	' || \
#             _print_warning "There are no sessions"
#         return
#     fi
#     shift
#     if [ -n "$TMUX" ]; then
#         if _tmux_has_session "${_session}"; then
#             # _print_info "Switching to ${_session} session..."; sleep 1
#             tmux switch-client -t "${_session}" "${@}"
#             return
#         else
#             # _print_info "Creating new session ${_session}..."; sleep 1
#             tmux new-session -d -s "${_session}" \; switch-client -t "${_session}" "${@}"
#             return
#         fi
#     fi
#     # _print_info "Creating or switching to ${_session} session..."; sleep 1
#     tmux new-session -A -s ${_session} "${@}"
# }

# lazy alias for smug
# mug(){
#     [ -z "${1}" ] && {
#         _print_info "smug config files:"
#             command smug list && return
#     }
#     command smug "${@}"
# }


# tmux & zoxide functions
# zoxide interactive query, tmux split vertical and cd
vv() {
  local _dir
  _dir=$(zoxide query -i) || return
  tmux split-window -h -c "${_dir}"
}

# zoxide interactive query, tmux split horizontal and cd
hh() {
  local _dir
  _dir=$(zoxide query -i) || return
  tmux split-window -v -c "${_dir}"
}

# }}} --end tmux functions


#######################################
# => python
#######################################
# {{{

# create flake config
# flake8-mkconfig(){
#     cat <<__EOF__ > .flake8
# [flake8]
# ignore = E116
# # E116: unexpected indentation (comment)
# # E402:  Module level import not at top of file
# __EOF__
#     echo ".flake8 was created"
# }

uv(){
    # Add --seed by default when calling 'uv venv' without extra args
    if [[ "$1" == "venv" && $# -eq 1 ]]; then
        command uv venv --seed
    else
        command uv "$@"
    fi
    if [[ $? -eq 0 && "$1" == "init" && "$2" != "--help" ]]; then
        cat <<__EOF__ > .pyrightconfig.json
{
  "typeCheckingMode": "basic",
  "reportMissingImports": true,
  "reportMissingModuleSource": true,
  "venvPath": ".",
  "venv": ".venv",
  "extraPaths": ["./src"]
}
__EOF__
    fi
}

# Django - runserver
pmrs() { PORT=${1:-8000}; python manage.py runserver 0.0.0.0:${PORT}    }
pmrsp() { PORT=${1:-8000}; python manage.py runserver_plus 0.0.0.0:${PORT}  }


# virtualenvwrapper like functions using 'uv' as backend
export WORKON_HOME="${WORKON_HOME:-$HOME/.virtualenvs}"

workon() {
  if [ $# -eq 0 ]; then
    lsvirtualenv
    return 0
  fi
  local venv_name="$1"
  local venv_path="$WORKON_HOME/$venv_name"
  if [ ! -d "$venv_path" ]; then
    _print_error "Virtualenv '$venv_name' not found in $WORKON_HOME"
    return 1
  fi
  source "$venv_path/bin/activate"
}

mkvirtualenv() {
  if [ $# -eq 0 ]; then
    echo "Usage: mkvirtualenv [uv_venv_args...] <name>" >&2
    return 1
  fi
  mkdir -p "$WORKON_HOME"
  local venv_name uv_args
  if [ -n "$ZSH_VERSION" ]; then
    venv_name="${@[-1]}"
    uv_args=("${@[1,-2]}")
  else
    venv_name="${@: -1}"
    uv_args=("${@:1:$#-1}")
  fi
  local venv_path="$WORKON_HOME/$venv_name"
  if [ -d "$venv_path" ]; then
    _print_error "Virtualenv '$venv_name' already exists"
    return 1
  fi
  uv venv "${uv_args[@]}" --seed "$venv_path" && workon "$venv_name"
}

rmvirtualenv() {
  if [ $# -eq 0 ]; then
    echo "Usage: rmvirtualenv <name>" >&2
    return 1
  fi
  local venv_name="$1"
  local venv_path="$WORKON_HOME/$venv_name"
  if [ ! -d "$venv_path" ]; then
    _print_error "Virtualenv '$venv_name' not found"
    return 1
  fi
  rm -rf "$venv_path" && _print_info "Removed virtualenv '$venv_name'"
}

lsvirtualenv() {
  find "$WORKON_HOME" -mindepth 1 -maxdepth 1 -type d -exec basename {} \; 2>/dev/null
}

# Tab completion for workon/rmvirtualenv
_virtualenvs() {
  local -a venvs
  venvs=($(lsvirtualenv))
  _describe 'virtualenvs' venvs
}
compdef _virtualenvs workon rmvirtualenv


# find venvs under current directory
_find_venvs() {
    find . -path '*/bin/activate' -type f 2>/dev/null | sed 's|/bin/activate$||' | sort -u
}

# Find and activate uv-created python virtual environments relative to cwd
activate() {
    setopt localoptions ksharrays
    local -a venvs
    local target v

    case "$1" in
        -h|--help) echo "usage: activate [-l|--ls] [venv]"; return 0 ;;
        -l|--ls)   _find_venvs; return 0 ;;
    esac

    venvs=("${(@f)$(_find_venvs)}")

    [[ ${#venvs[@]} -eq 0 ]] && { _print_warning "No venvs found under $(pwd)"; return 1; }

    if [[ -n "$1" ]]; then
        [[ -f "$1/bin/activate" ]] && target="$1"
        [[ -z "$target" ]] && for v in "${venvs[@]}"; do
            [[ "$v" == "$1" || "${v##*/}" == "$1" ]] && { target="$v"; break; }
        done
        [[ -z "$target" ]] && { _print_warning "Venv '$1' not found"; return 1; }
    elif [[ ${#venvs[@]} -eq 1 ]]; then
        target="${venvs[0]}"
    elif command -v fzf >/dev/null 2>&1; then
        target=$(printf '%s\n' "${venvs[@]}" | fzf --prompt="Activate venv > " --height=40% --reverse)
        [[ -z "$target" ]] && return 1
    else
        _print_warning "Multiple venvs found. Install fzf or use 'activate <name>':"
        printf '  %s\n' "${venvs[@]}"
        return 1
    fi

    _print_info "Activating $target"
    source "$target/bin/activate"
}

# }}} -- end python functions


#######################################
# => fzf
#######################################
# {{{

# fd - cd to selected directory
fcd() {
  local dir
  # dir=$(find ${1:-.} -type d 2>/dev/null | fzf --prompt="Cd to > ")
  dir=$(find ${1:-.} -type d ! \( -path '*/.venv*' -o -path '*/node_modules*' -o -path '*/.git*' \) | fzf --prompt="Cd to > ")
  [[ -n "$dir" ]] && cd "$dir"
}
alias ccd='fcd'


# fkill - kill process
fkill() {
  local pid=$(ps -eo pid,comm --no-headers | \
      fzf --prompt="Kill process > " --header="Select a process" --preview='ps -p {1} -o pid,ppid,cmd' \
      --preview-window=up:3:wrap | \
      awk '{print $1}')

  [[ -z "$pid" ]] && return

  kill "${pid}" && _print_info "Process killed <${pid}>"
}

# fh - repeat history
fh() {
    eval $( ([ -n "$ZSH_NAME" ] && fc -l 1 || history) \
        | fzf +s --tac | sed 's/ *[0-9]* *//')
}

# fzf / yay - search and install packages
fyay() {
    selected=$(comm -23 \
        <(expac -S '%n\t%d' | sort) \
        <(expac '%n' | sort | sed 's/$/\t/') | \
        awk -F'\t' '{ printf "\033[1;36m%s\033[0m\t\033[1;33m%s\033[0m\n", $1, $2 }' | \
        fzf --ansi \
            --prompt="Available (not installed) > " \
            --header="Select a package to install" \
            --preview='pacman -Si $(echo {} | cut -f1 | sed "s/\x1b\[[0-9;]*m//g")' \
            --delimiter='\t' \
            --with-nth=1,2 \
            --border \
            --height=60% \
            --layout=reverse \
            --preview-window=right:40%
    )
    [[ -z "${selected}" ]] && return
    pkg=$(echo "$selected" | cut -f1 | sed 's/\x1b\[[0-9;]*m//g')
    yay -S "${pkg}"
}

# fzf / yay - search and remove installed packages
fyay_rm() {
    selected=$(expac '%n\t%v\t%d' | sort | \
        awk -F'\t' '{
            printf "\033[1;36m%s\033[0m\t\033[0;32m%s\033[0m\t\033[1;33m%s\033[0m\n", $1, $2, $3
        }' | \
            fzf --ansi \
            --prompt="Installed packages > " \
            --header="Select a package to remove" \
            --delimiter='\t' \
            --with-nth=1,2,3 \
            --preview='pacman -Qi $(echo {} | cut -f1 | sed "s/\x1b\[[0-9;]*m//g")' \
            --border \
            --height=60% \
            --layout=reverse \
            --preview-window=right:40%
        )
        [[ -z "$selected" ]] && return
        pkg=$(echo "$selected" | cut -f1 | sed 's/\x1b\[[0-9;]*m//g')
        yay -Rsn "$pkg"
}
# }}} -- end fzf functions


#######################################
# => git
#######################################

# creates ignore files for git
gi() {
    curl -L -s https://www.gitignore.io/api/${@}
}

# function to open nvim Diffview for a git file
gitdiff() {
    # [ $# -eq 0 ] && { _print_warning "usage: gitdiff <file>"; return 1; }
    nvim +"DiffviewOpen ${*}"

}

#######################################
# => nvim
#######################################
nn() {
    local file
    local _noignore

    while [[ $# -gt 0 ]]; do
        case "$1" in
            -a|--all)
                _noignore="true"
                shift ;;
            *)
                break ;;
        esac
    done

    FZF_DEFAULT_COMMAND="rg --files --hidden -L -g '!.git'"
    [[ -n "$_noignore" ]] && FZF_DEFAULT_COMMAND+=" --no-ignore"
    fzf --preview "bat --style=numbers --color=always {}" \
        --height=40% --layout=reverse --border \
        --prompt="Open file > "  \
        --query "$*" | xargs -r nvim
}

# fzf nvim :oldfiles (recently opened files)
nz(){
    local _oldfiles
    _oldfiles=$(nvim --headless \
        -c 'lua for _, f in ipairs(vim.v.oldfiles) do if vim.fn.filereadable(f) == 1 then print(f) end end' \
        +q 2>&1 | tr -d '\r' | grep '^/')
    [[ -z "$_oldfiles" ]] && { _print_warning "No oldfiles found"; return 1; }

    if [ -z "$1" ]; then
        nvim "$(echo "$_oldfiles" | head -1)"
        return
    fi
    echo "$_oldfiles" | \
        fzf --preview "bat --style=numbers --color=always {}" --query "${*}" | xargs nvim
}


#######################################
# => utils
#######################################

# lgrep : ls -l with grep
lgrep() {
    if [ $# -eq 0 ]; then
        ls -lAh --color=auto
    else
        ls -lAh --color=auto | grep --color=always -i "$*"
    fi
}


# man with colors
man() {
    if command -v bat >/dev/null 2>&1; then
        MANWIDTH=$(tput cols)
        TERM=xterm-256color command man "$@" \
            | col -bx \
            | bat --language=man \
            --style=plain \
            --paging=always \
            --terminal-width=$MANWIDTH \
            --theme=TwoDark
    else
        TERM=xterm-256color command man "$@"
    fi
}

# expac function to search packages
pacq(){
    _yellow='\033[1;33m'
    _reset='\033[0m'
    _cyan='\033[1;36m'
     expac -Ss "%r/%n %v\t%d ${1}" \ |
         awk -F'\t' '{ printf "\033[1;36m%s\033[0m\t\033[1;33m%s\033[0m\n", $1, $2 }'

}

# function to edit config files
conf(){
    [ -z "${1}" ] && { 2>&1 printf "usage: conf [zsh|tmux|slate|i3|vim|nvim|emacs]"; return 1}
    case "${1}" in
        zsh)
            "${EDITOR}" \
                ~/.zshrc ~/.aliases.sh \
                ~/.completions.sh ~/.exports.sh ~/.functions.sh
            ;;
        nvim)
            cd ~/.config/nvim/
            "${EDITOR}" init.lua
            ;;
        vim)   "${EDITOR}" ~/.vimrc            ;;
        tmux)  "${EDITOR}" ~/.tmux.conf        ;;
        slate) "${EDITOR}" ~/.slate            ;;
        i3)    "${EDITOR}" ~/.config/i3/config ;;
        emacs) "${EDITOR}" ~/.emacs.d/init.el  ;;
    esac
}

# create dir and cd to it
take() { mkdir -p $1; cd $1 }

# cli calculator
calc() { echo "${@}" | bc -l }

# set proxy envs
setproxy() {
    p=${1}; np=${2:-localhost}
    NO_PROXY=$np; HTTP_PROXY=$p;
    HTTPS_PROXY=$p; FTP_PROXY=$p;
    export HTTP_PROXY HTTPS_PROXY \
        FTP_PROXY NO_PROXY;
}

# unset proxy
noproxy() {
    unset http_proxy https_proxy ftp_proxy no_proxy \
        HTTP_PROXY HTTPS_PROXY FTP_PROXY NO_PROXY;
    printf "unset proxy!\n";
}

# youtube-dl, download mp3
ymp3(){
    youtube-dl --extract-audio --audio-format mp3 \
        --audio-quality 5 --ignore-errors "${@}"
}

# cheat.sh - get command line cheatsheets
cheat(){
    curl -s "https://cheat.sh/${1}?style=perldoc"
}


# SSH over socks5 proxy (using dynamic port forwarding)
# e.g.
#  - using default port(4000):
#    $ ssh-socks5 <host> -l <user>
#
#  - using a custom port:
#    $ SOCKS_PORT=4444 ssh-socks5 <host> -l <user>
#
ssh-socks5(){
    [ $# -lt 1 ] && {
        >&2 printf "usage: ssh-socks5 <host> [ssh options]...\n\n"
        >&2 printf "  Note: Default socks port <4000>. If you want to change it then change the 'SOCKS_PORT' environment variable"
        return 1
    }
    SOCKS_PORT=${SOCKS_PORT:-4000}
    ssh -o ProxyCommand='nc -X 5 -x 127.0.0.1:'${SOCKS_PORT}' %h %p' -q  $*
}

scp-socks5(){
    [ $# -lt 2 ] && {
        >&2 printf "usage: scp-socks5 <file> <host> [ssh options]...\n\n"
        >&2 printf "  Note: Default socks port <4000>. If you want to change it then change the 'SOCKS_PORT' environment variable\n\n"
        return 1
    }
    SOCKS_PORT=${SOCKS_PORT:-4000}
    scp -o ProxyCommand='nc -X 5 -x 127.0.0.1:'${SOCKS_PORT}' %h %p' $*
}

oil() {
    local _left="${1:-.}"
    local _right="${2}"

    if [ -n "$_right" ]; then
        nvim -c "Oil $_left" -c "botright vsplit" -c "Oil $_right"
    else
        nvim -c "Oil $_left"
    fi
}
