#!/bin/zsh

# Copyright © 2020-2026 Michael Shields
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

# The shebang line is for the benefit of shfmt.

# Re-sourcing must not duplicate pending tasks. Ctrl-C can leave the queue
# without a handler, since zsh-defer removes it before running each batch.
# In that case resume the queue, retrying the interrupted task first.
if (( ${_startup_pending:-0} && $+functions[_zsh-defer-schedule] &&
    ${#_zsh_defer_tasks} )); then
    if [[ -z ${zsh_defer_options+x} &&
        "$(zle -F -L)" != *' _zsh-defer-resume'* ]]; then
        _zsh-defer-schedule 0
    fi
    return
fi

# https://donottrack.sh
export DO_NOT_TRACK=1

# Keep PATH free of duplicates so re-sourcing this file (common while editing
# config) doesn't accumulate repeated entries. -U keeps the first occurrence,
# which is the one PATH lookup already uses, so resolution is unchanged.
typeset -U path PATH

# Cache generated initialization scripts until the tool or its configuration
# changes. Print COMMAND's output from NAME, rebuilding it when missing or
# older than any WATCH file. If rebuilding fails, say so and run COMMAND.
#
# A watch is compared by status-change time, which is when the file arrived.
# Its modification time can predate the cache: dpkg keeps the packaged one,
# and a Homebrew bottle keeps its build time. The comparison does not follow
# symlinks: Homebrew remakes the link in its bin directory on every install, so
# the link's own status-change time marks the install. A watch that does not
# exist is ignored, so a config file created later still counts once it does.
#
# usage: _startup_cached NAME WATCH... -- COMMAND...
zmodload -F zsh/stat b:zstat
_startup_cached() {
    local cache="${XDG_CACHE_HOME:-$HOME/.cache}/zsh/$1" watch
    local -a watches
    local -A cache_stat watch_stat
    shift
    while [[ "$1" != -- ]]; do
        watches+=("$1")
        shift
    done
    shift
    local fresh=0
    if zstat -H cache_stat -- "$cache" 2>/dev/null && (( cache_stat[size] > 0 )); then
        fresh=1
        for watch in "${watches[@]}"; do
            if zstat -L -H watch_stat -- "$watch" 2>/dev/null &&
                (( watch_stat[ctime] >= cache_stat[mtime] )); then
                fresh=0
                break
            fi
        done
    fi
    # Build into a temporary file and rename it into place, so a shell killed
    # mid-rebuild, or two shells rebuilding at once, cannot leave a truncated
    # cache for the next startup to eval.
    if (( ! fresh )) && ! { command mkdir -p -- "${cache:h}" &&
        "$@" >"$cache.$$" && command mv -f -- "$cache.$$" "$cache"; }; then
        print -u2 -r -- "zshrc: cannot rebuild $cache from: $*"
        command rm -f -- "$cache.$$" "$cache"
        "$@"
        return
    fi
    print -r -- "$(<"$cache")"
}

# brew shellenv's output comes from the script that formats it as much as
# from brew itself.
if [[ -d /opt/homebrew ]]; then
    eval "$(_startup_cached brew-shellenv /opt/homebrew/bin/brew \
        /opt/homebrew/Library/Homebrew/cmd/shellenv.sh -- \
        /opt/homebrew/bin/brew shellenv)"
fi
if [[ -x /usr/local/bin/brew ]]; then
    eval "$(_startup_cached brew-shellenv-intel /usr/local/bin/brew \
        /usr/local/Homebrew/Library/Homebrew/cmd/shellenv.sh -- \
        /usr/local/bin/brew shellenv)"
fi
# /home is an autofs mount on macOS, where probing it waits tens of
# milliseconds on every start.
if [[ "$OSTYPE" == linux* && -x /home/linuxbrew/.linuxbrew/bin/brew ]]; then
    eval "$(_startup_cached brew-shellenv-linux \
        /home/linuxbrew/.linuxbrew/bin/brew \
        /home/linuxbrew/.linuxbrew/Homebrew/Library/Homebrew/cmd/shellenv.sh -- \
        /home/linuxbrew/.linuxbrew/bin/brew shellenv)"
fi

export HOMEBREW_NO_AUTO_UPDATE=1
export HOMEBREW_NO_ENV_HINTS=1

# On the Mac, ~/.local/bin holds uv's python shims, which must not shadow
# Homebrew's python.
if [[ "$OSTYPE" == linux* ]]; then
    export PATH="$HOME/bin:$HOME/.local/bin:$PATH"
else
    export PATH="$HOME/bin:$PATH"
fi

# Path to your oh-my-zsh installation.
export ZSH="$HOME/.oh-my-zsh"

zstyle ':omz:update' mode disabled

# Using Starship prompt instead of oh-my-zsh theme
# See config in ~/.config/starship.toml
ZSH_THEME=""

# Uncomment the following line to use case-sensitive completion.
CASE_SENSITIVE="true"

# Uncomment the following line to use hyphen-insensitive completion.
# Case-sensitive completion must be off. _ and - will be interchangeable.
HYPHEN_INSENSITIVE="true"

# Uncomment the following line to disable bi-weekly auto-update checks.
# DISABLE_AUTO_UPDATE="true"

# Uncomment the following line to automatically update without prompting.
# DISABLE_UPDATE_PROMPT="true"

# Uncomment the following line to change how often to auto-update (in days).
# export UPDATE_ZSH_DAYS=13

# Uncomment the following line if pasting URLs and other text is messed up.
# DISABLE_MAGIC_FUNCTIONS=true

# Uncomment the following line to disable colors in ls.
# DISABLE_LS_COLORS="true"

# Uncomment the following line to disable auto-setting terminal title.
# DISABLE_AUTO_TITLE="true"

# Uncomment the following line to enable command auto-correction.
# ENABLE_CORRECTION="true"

# Uncomment the following line to display red dots whilst waiting for completion.
COMPLETION_WAITING_DOTS="true"

# Uncomment the following line if you want to disable marking untracked files
# under VCS as dirty. This makes repository status check for large repositories
# much, much faster.
# DISABLE_UNTRACKED_FILES_DIRTY="true"

# Uncomment the following line if you want to change the command execution time
# stamp shown in the history command output.
# You can set one of the optional three formats:
# "mm/dd/yyyy"|"dd.mm.yyyy"|"yyyy-mm-dd"
# or set a custom format using the strftime function format specifications,
# see 'man strftime' for details.
# HIST_STAMPS="mm/dd/yyyy"
HIST_STAMPS="yyyy-mm-dd"

# Would you like to use another custom folder than $ZSH/custom?
# ZSH_CUSTOM=/path/to/new-custom-folder

# On macOS, always create a new Emacs frame when running emacsclient. Otherwise,
# we might reuse a frame from another workspace, causing an undesired workspace
# switch.
#
# The oh-my-zsh emacsclient wrapper tries to look for "suitable" frames, but
# Emacs does not seem to have any awareness of workspaces -- or at least, that
# isn't exposed as a frame properties. In particular, unminimized frames on
# other workspaces have (visibility . t).
#
# This does correctly count the Emacs frames in the current workspace:
#
#     osascript -e 'tell application "System Events" to count (every window of process "Emacs")')
#
# but it requires granting accessibility permissions to osascript, which seems
# risky.
if [[ "$OSTYPE" == darwin* ]]; then
    export EDITOR="$ZSH/plugins/emacs/emacsclient.sh --create-frame"
elif [[ "$OSTYPE" == linux* ]]; then
    # An empty --alternate-editor starts the Emacs daemon if none is running.
    export EDITOR='emacsclient --tty --alternate-editor='
    # git and edit-command-line read VISUAL first, and .profile sets it to vi.
    # Only here is EDITOR a terminal editor, which is what programs that prefer
    # VISUAL, such as crontab and visudo, expect; the macOS one opens a GUI frame.
    export VISUAL="$EDITOR"
fi

# Asking about the merge commit message is unnecessary, since in the
# rare cases where I want to edit it, there is always --amend.
export GIT_MERGE_AUTOEDIT=no

# Emacs shell dir tracking; see comments in term.el.
if [ -n "$INSIDE_EMACS" ]; then
    chpwd() {
        echo -n '\032/'
        pwd
    }
fi

# Even in 2020, macOS 10.15.6 doesn't fully support UTF-8 by default.
# In particular, pbcopy doesn't work correctly.  The fix for this is
# very obscure.  Because users deserve choice, it can be fixed using a
# file or using an environment variable, neither of which is a
# standard macOS preference mechanism.  Let's just do both.
#
# https://developer.apple.com/documentation/corefoundation/cfstringbuiltinencodings/utf8
# https://superuser.com/questions/82123/mac-whats-cfusertextencoding-for
if [[ "$OSTYPE" == darwin* ]]; then
    export __CF_USER_TEXT_ENCODING="$UID:134217984:134217984"
fi

# Needed by Terraform:
export KUBE_CONFIG_PATH="$HOME/.kube/config"

[[ -z "$TTY" ]] || export GPG_TTY="$TTY"

# Not in .zshenv, which would hand the token to every non-interactive zsh.
if [[ "$OSTYPE" == linux* && -e "$HOME/.config/secrets/CLAUDE_CODE_OAUTH_TOKEN" ]]; then
    CLAUDE_CODE_OAUTH_TOKEN="$(<"$HOME/.config/secrets/CLAUDE_CODE_OAUTH_TOKEN")" &&
        export CLAUDE_CODE_OAUTH_TOKEN
fi
if [[ "$OSTYPE" == linux* && -f /etc/cog-gateway ]]; then
    export GH_TOKEN=cog
fi

if [ -d "$HOME/.cargo" ]; then
    PATH="$PATH:$HOME/.cargo/bin"
fi

# Homebrew's rustup is keg-only and puts its cargo/rustc proxies here, not in
# ~/.cargo/bin (it no longer ships rustup-init).
if [[ -n "$HOMEBREW_PREFIX" && -d "$HOMEBREW_PREFIX/opt/rustup/bin" ]]; then
    PATH="$PATH:$HOMEBREW_PREFIX/opt/rustup/bin"
fi

# This is what `go env GOPATH` would print, without starting the toolchain;
# it only differs if GOPATH is ever pinned with `go env -w`.
if whence go >/dev/null; then
    PATH="$PATH:${GOPATH:-$HOME/go}/bin"
fi

export FZF_DEFAULT_OPTS="--color hl:red:bold,selected-hl:red:bold,current-hl:red:bold"

export FZF_ALT_C_COMMAND=""
export FZF_CTRL_T_COMMAND="fd --type f --hidden --exclude .git"

export FZF_CTRL_R_OPTS="--height 16 --layout reverse --border none --color bg:#eeeeee"
export FZF_CTRL_T_OPTS="$FZF_CTRL_R_OPTS"

# fzf-tab configuration
zstyle ':fzf-tab:*' fzf-command fzf
zstyle ':fzf-tab:*' fzf-flags --height 16 --layout=reverse --border=none --color bg:#eeeeee --bind "one:accept"
zstyle ':fzf-tab:*' switch-group ',' '.'
zstyle ':fzf-tab:*' continuous-trigger '/'
# Make Enter only accept completion without executing command
zstyle ':fzf-tab:*' accept-line ''
zstyle ':fzf-tab:*' prefix ''
zstyle ':completion:*:descriptions' format '[%d]'

# zoxide, but call it j instead of z, because of autojump muscle memory and
# because the z key is poorly placed for this.
export ZOXIDE_CMD_OVERRIDE=j

# Starship owns the prompt; AWS otherwise adds a right prompt when loaded late.
SHOW_AWS_PROMPT=false

plugins=(
    aws
    colorize
    direnv
    docker
    emacs
    fzf
    fzf-tab
    gcloud
    git
    git-auto-fetch
    git-prompt-watcher
    kubectl
    starship
    zoxide
)

if [[ "$TERM_PROGRAM" == "iTerm.app" ]]; then
    zstyle :omz:plugins:iterm2 shell-integration yes
    plugins+=(iterm2)
    # Unless preset, the shell integration forks `hostname -f` at load and
    # before every prompt; zsh already knows the answer.
    export iterm2_hostname="$HOST"
fi

# The rest of this file loads oh-my-zsh from $ZSH, so stop when its libraries
# are missing. This file is sourced, so use return: exit would close the
# terminal.
_startup_libs=("$ZSH"/lib/*.zsh(N))
if (( ! ${#_startup_libs} )); then
    print -u2 -r -- "zshrc: no oh-my-zsh libraries in $ZSH/lib"
    unset _startup_libs
    return 1
fi

# The Git plugin only needs the installed version during initialization.
git() {
    if (( $# == 1 )) && [[ "$1" == version ]]; then
        _startup_cached git-version "$commands[git]" -- command git version
    else
        command git "$@"
    fi
}

# starship's init script also forks `starship prompt --continuation` for
# PROMPT2 every time it is evaluated; bake that into the cached copy. Unlike
# the rest of the script, that value depends on the configuration.
_startup_starship_init() {
    setopt localoptions pipefail
    command starship init zsh | command sed '/^PROMPT2=/d' &&
        print -r -- "PROMPT2=${(qq)$(command starship prompt --continuation)}"
}
starship() {
    if (( $# == 2 )) && [[ "$1" == init && "$2" == zsh ]]; then
        _startup_cached starship-init "$commands[starship]" \
            "${STARSHIP_CONFIG:-$HOME/.config/starship.toml}" -- \
            _startup_starship_init
    else
        command starship "$@"
    fi
}

fzf() {
    case "$*" in
    --version | --zsh)
        _startup_cached "fzf-${1#--}" "$commands[fzf]" -- command fzf "$1"
        ;;
    *)
        command fzf "$@"
        ;;
    esac
}

# The command name is part of the generated script, so it is in the key.
zoxide() {
    if [[ "$*" == "init --cmd $ZOXIDE_CMD_OVERRIDE zsh" ]]; then
        _startup_cached "zoxide-init-$ZOXIDE_CMD_OVERRIDE" "$commands[zoxide]" -- \
            command zoxide "$@"
    else
        command zoxide "$@"
    fi
}

# Load OMZ libraries explicitly: options, history and basic editing must be
# established in the main shell before zsh-defer's local execution scope.
# Completion initialization and individual plugins are queued below.
: ${ZSH_CUSTOM:="$ZSH/custom"}
: ${ZSH_CACHE_DIR:="${XDG_CACHE_HOME:-$HOME/.cache}/oh-my-zsh"}
: ${ZSH_COMPDUMP:="${ZDOTDIR:-$HOME}/.zcompdump-${HOST%%.*}-$ZSH_VERSION"}
[[ -d "$ZSH_CACHE_DIR/completions" ]] || command mkdir -p "$ZSH_CACHE_DIR/completions"
typeset -U fpath
fpath=("$ZSH/functions" "$ZSH/completions" "$ZSH_CUSTOM/functions"
    "$ZSH_CUSTOM/completions" "$ZSH_CACHE_DIR/completions" $fpath)
for _startup_name in $plugins; do
    if [[ -d "$ZSH_CUSTOM/plugins/$_startup_name" ]]; then
        fpath=("$ZSH_CUSTOM/plugins/$_startup_name" $fpath)
    elif [[ -d "$ZSH/plugins/$_startup_name" ]]; then
        fpath=("$ZSH/plugins/$_startup_name" $fpath)
    fi
done

# Preserve completion registrations made by libraries and our own commands
# before compinit exists. Quoting each argument preserves spaces and options.
typeset -ga _startup_compdefs=()
compdef() { _startup_compdefs+=("${(j: :)${(q)@}}") }

_startup_source() {
    local startup_file="$1"
    if [[ -f "$ZSH_CUSTOM/$startup_file" ]]; then
        source "$ZSH_CUSTOM/$startup_file"
    elif [[ -f "$ZSH/$startup_file" ]]; then
        source "$ZSH/$startup_file"
    else
        print -u2 -r -- "zshrc: missing $startup_file"
        return 1
    fi
}
for _startup_file in $_startup_libs; do
    _startup_source "lib/${_startup_file:t}"
done
unset _startup_file _startup_libs _startup_name
[[ -z "$LS_COLORS" ]] || zstyle ':completion:*' list-colors "${(s.:.)LS_COLORS}"

# Environment changes and navigation must be ready for the first command.
# The cached Starship initialization is small; keeping it and iTerm together
# avoids swapping out a prompt while a command is being entered.
for _startup_name in direnv starship zoxide; do
    _startup_source "plugins/$_startup_name/$_startup_name.plugin.zsh"
done
unset _startup_name

# Starship's right prompt is empty with this configuration.
_startup_starship_config="${STARSHIP_CONFIG:-$HOME/.config/starship.toml}"
if [[ ! -r "$_startup_starship_config" || "$(<"$_startup_starship_config")" != *right_format* ]]; then
    unset RPROMPT
fi
unset _startup_starship_config
if [[ "$TERM_PROGRAM" == "iTerm.app" ]]; then
    _startup_source plugins/iterm2/iterm2.plugin.zsh
    source "$HOME/.iTerm2/shell_integration.zsh"
fi

for _startup_file in "$HOME/.zsh.d/"*.zsh(N); do source "$_startup_file"; done
unset _startup_file

# zsh expands an alias in a function definition, so a leftover cx alias would
# make the definition in _startup_overrides a parse error that stops this file.
unalias cx 2>/dev/null || true

# Apply our overrides before the first prompt and again before each deferred
# plugin yields, so loading Git never changes gc or shadows our gcl function.
_startup_overrides() {
    unalias gcl md 2>/dev/null || true
    # usage: _read_secret LAUNCHER NAME DESCRIPTION
    # Sets REPLY to ~/.config/secrets/NAME, trimmed as cog's secret installer
    # trims it, so that the file which cog installs in a VM works here too.
    _read_secret() {
        setopt localoptions extendedglob
        local secret_file=$HOME/.config/secrets/$2
        REPLY=$(<"$secret_file") || return 1
        REPLY=${${REPLY//$'\r'/}##[[:space:]]##}
        REPLY=${REPLY%%[[:space:]]##}
        if [[ -z $REPLY || $REPLY == *[[:space:]]* ]]; then
            REPLY=
            print -ru2 -- "$1: $secret_file must hold only the $3"
            return 1
        fi
    }
    # usage: _agent_run LAUNCHER COMMAND [ARGS...]
    # An agent's cf acts only with the API token in
    # ~/.config/secrets/CLOUDFLARE_API_TOKEN, whose permissions are what limit
    # the agent. Its sandbox cannot read cf's own login, and the other Cloudflare
    # credentials, some of which outrank the token, are left out.
    _agent_run() {
        local launcher=$1 REPLY= token_file=$HOME/.config/secrets/CLOUDFLARE_API_TOKEN
        shift
        # -e is false for a dangling symlink, which must stop the launch rather
        # than start the agent without its token.
        if [[ -e $token_file || -L $token_file ]]; then
            _read_secret "$launcher" CLOUDFLARE_API_TOKEN 'Cloudflare API token' || return 1
        fi
        (
            unset CLOUDFLARE_API_TOKEN CLOUDFLARE_API_KEY CLOUDFLARE_EMAIL CF_API_TOKEN CF_API_KEY CF_EMAIL \
                CLOUDFLARE_API_HEADERS CLOUDFLARE_ACCESS_CLIENT_{ID,SECRET} WRANGLER_CF_AUTHORIZATION_TOKEN
            [[ -z $REPLY ]] || export CLOUDFLARE_API_TOKEN=$REPLY
            "$@"
        )
    }
    # Start Claude with a per-session tmpdir and sandbox write permit for it.
    # $1 is the launcher's name and $2 more settings JSON, starting with a comma.
    _claude_start() {
        local launcher=$1 extra=$2 tmpdir exit_code
        local -a nonempty
        shift 2
        # Debian's /tmp is a tmpfs in RAM, which agents' builds and scratch files
        # fill; /var/tmp is on disk, and systemd-tmpfiles ages out what a session
        # leaves there.
        tmpdir=$(mktemp -d "${${TMPDIR:-/var/tmp}%/}/claude.XXXXXX") || return 1
        # A throwaway environment's managed settings choose the permission mode
        # and turn the sandbox off, and the flags below would override them.
        if [[ "$OSTYPE" == linux* && -e "${DOTFILES_THROWAWAY_MARKER:-/etc/cog-throwaway}" ]]; then
            _agent_run "$launcher" env TMPDIR="$tmpdir" claude --model=opus --effort high --settings "{\"ultracode\":true$extra}" "$@"
        else
            # Permit sandbox writes to this session's tmpdir; scoped to this run only.
            # cg's key is in claude's environment, which sandboxed commands inherit
            # unless the sandbox unsets it.
            local sandbox="\"filesystem\":{\"allowWrite\":[\"$tmpdir\"]},\"credentials\":{\"envVars\":[{\"name\":\"ANTHROPIC_AUTH_TOKEN\",\"mode\":\"deny\"}]}"
            _agent_run "$launcher" env TMPDIR="$tmpdir" claude \
                --model=opus --effort high \
                --permission-mode=auto \
                --settings "{\"ultracode\":true$extra,\"sandbox\":{$sandbox}}" "$@"
        fi
        exit_code=$?
        nonempty=($tmpdir(NF))
        (( $#nonempty )) || rmdir -- "$tmpdir"
        return $exit_code
    }
    # On a Mac where cog proxy enable has run, c reaches Anthropic through cog's
    # gateway with an account from its pool, and holds only the placeholder.
    # The proxy URL holds a key, so it goes to claude in the environment of a
    # subshell and never in an argument.
    c() {
        # Linux skips the file test below: test_the_throwaway_check_forks_nothing
        # allows one -e test there, the marker test in _claude_start.
        if [[ $OSTYPE != darwin* ]]; then
            _claude_start c '' "$@"
            return
        fi
        local proxy_file=$HOME/.config/secrets/cog/proxy-url proxy_state
        if [[ ! -e $proxy_file && ! -L $proxy_file ]]; then
            _claude_start c '' "$@"
            return
        fi
        # With HTTPS_PROXY set, a proxy that does not listen would leave claude
        # and everything it starts with no HTTPS at all.
        proxy_state=$(cog proxy status) || {
            print -ru2 -- "c: cog proxy status failed with $proxy_file in place: run cog proxy enable to repair it, or cog proxy disable (or delete the file if cog is gone) for the Mac's own login"
            return 1
        }
        if [[ $proxy_state != listening\ * ]]; then
            print -ru2 -- "c: $proxy_file exists, but cog proxy status says: $proxy_state; run cog proxy enable to repair it, or cog proxy disable for the Mac's own login"
            return 1
        fi
        (
            # A trace would print the key.
            unsetopt xtrace
            local proxy_url
            # return, not exit: exit in a subshell runs zshexit_functions.
            proxy_url=$(<"$proxy_file") || return 1
            if [[ -z $proxy_url || $proxy_url == *[[:space:]]* ]]; then
                print -ru2 -- "c: $proxy_file must hold only the proxy URL"
                return 1
            fi
            # These outrank the placeholder or choose another provider.
            unset ANTHROPIC_AUTH_TOKEN ANTHROPIC_API_KEY ANTHROPIC_CUSTOM_HEADERS ANTHROPIC_BASE_URL \
                CLAUDE_CODE_USE_{BEDROCK,VERTEX,FOUNDRY,ANTHROPIC_AWS,ANTHROPIC_GOOGLE_CLOUD,MANTLE,GATEWAY}
            # Claude Code, Bun and curl read the lower-case names first. The
            # sandbox sends its commands' connections on through HTTPS_PROXY
            # unless NO_PROXY names the host, and the gateway tunnels only to
            # port 443, so github.com is named for git over ssh.
            export NO_PROXY="${no_proxy:+$no_proxy,}${NO_PROXY:+$NO_PROXY,}localhost,127.0.0.1,::1,[::1],github.com"
            unset https_proxy no_proxy
            export HTTPS_PROXY=$proxy_url
            export NODE_EXTRA_CA_CERTS=$HOME/.local/state/cog/ca.pem
            export CLAUDE_CODE_OAUTH_TOKEN=cog
            _claude_start c '' "$@"
        )
    }
    alias cw='c --worktree'

    # The variables go in --settings, where they outrank the env in
    # ~/.claude/settings.json; exports would not.
    cg() {
        local REPLY key
        # In a Lima VM the file holds cog's placeholder, which the gateway on
        # the Mac replaces with the key.
        _read_secret cg FIREWORKS_API_KEY 'Fireworks API key' || return 1
        key=$REPLY
        local model='accounts/fireworks/models/glm-5p3[1m]' slot
        local settings_env="\"ANTHROPIC_BASE_URL\":\"https://api.fireworks.ai/inference\",\"CLAUDE_CODE_SUBAGENT_MODEL\":\"$model\",\"CLAUDE_CODE_SUBAGENT_MODEL_FORCE\":\"1\""
        for slot in OPUS SONNET HAIKU FABLE; do
            settings_env+=",\"ANTHROPIC_DEFAULT_${slot}_MODEL\":\"$model\",\"ANTHROPIC_DEFAULT_${slot}_MODEL_NAME\":\"GLM-5.3\""
        done
        (
            # Claude Code would send these to Fireworks, or choose another provider.
            unset CLAUDE_CODE_OAUTH_TOKEN ANTHROPIC_API_KEY ANTHROPIC_CUSTOM_HEADERS \
                CLAUDE_CODE_USE_{BEDROCK,VERTEX,FOUNDRY,ANTHROPIC_AWS,ANTHROPIC_GOOGLE_CLOUD,MANTLE}
            export ANTHROPIC_AUTH_TOKEN=$key
            _claude_start cg ",\"env\":{$settings_env}" "$@"
        )
    }
    alias cgw='cg --worktree'

    cx() { _agent_run cx codex "$@" }
    # An alias completes as the command it names, and a function needs its own
    # registration.
    compdef _codex cx
    alias cxw='cx --worktree'

    alias count='sort | uniq -c | sort -n'

    alias drit='docker run -it --rm'

    # The plugin's aliases open GUI frames; te opens a terminal frame.
    if [[ "$OSTYPE" == linux* ]] && (( $+aliases[te] )); then
        alias emacs=te e=te
    fi

    alias gc='gcloud'

    alias gdi='git diff refs/remotes/origin/HEAD'
    alias gg='ghist'
    alias ggp='ghist --patch'
    alias ggs='ghist --stat'
    alias glf='git ls-files'
    alias gmf='git merge --ff-only'

    alias kc='kubectl'
    alias kcy='kubectl -o yaml'

    if whence freshl >/dev/null; then
        alias l='freshl'
    else
        alias l='ls -lA'
    fi
    alias lr='l -R'

    alias lc='limactl'
    alias lcp='limactl copy'
    # limactl's own completion offers only local files to limactl copy, which
    # also takes INSTANCE:PATH of a running instance. Lima decides which are
    # running from driver state and pid files, so the names come from limactl
    # list.
    if whence limactl >/dev/null; then
        _limactl_copy() {
            local subcommand=${${words[2,CURRENT-1]:#-*}[1]}
            if [[ $subcommand == (copy|cp) && $PREFIX != (-*|*:*) ]]; then
                local listing
                # With no instances, limactl list warns on stderr, which would
                # land in the command line.
                listing=$(limactl list --format '{{if eq .Status "Running"}}{{.Name}}{{end}}' 2>/dev/null) || return
                local -a instances=(${(f)listing})
                _alternative 'instances:instance:compadd -S : -q -a instances' 'files:file:_files'
            else
                # Loading limactl's completion file registers _limactl for
                # limactl in place of this function.
                { _limactl "$@" } always { compdef _limactl_copy limactl }
            fi
        }
        compdef _limactl_copy limactl
    fi

    function md {
        if [ $# -ne 1 ] || [ -z "$1" ]; then
            echo "Usage: md <directory>" >&2
            return 1
        fi
        mkdir -p -- "$1" && cd -- "$1"
    }

    # https://docs.brew.sh/Homebrew-and-Python
    p() {
        if [ -n "$VIRTUAL_ENV" ]; then
            "$VIRTUAL_ENV/bin/python" "$@"
        else
            "$HOMEBREW_PREFIX/opt/python/libexec/bin/python" "$@"
        fi
    }

    r() {
        setopt localoptions pipefail
        rg --pretty --line-buffered "$@" | less -R -E --redraw-on-quit
    }

    if [[ "$OSTYPE" == linux* ]]; then
        # There is no pbcopy; tmux or the terminal itself sets the clipboard.
        function pc {
            if [[ -n "$TMUX" ]]; then
                tmux load-buffer -w -
            else
                printf '\e]52;c;%s\a' "$(base64 | tr -d '\n')"
            fi
        }
    elif [ -x /usr/bin/pbcopy ]; then
        alias pc=pbcopy
        alias pv=pbpaste
    fi

    alias s='$PAGER'

    whence tf >/dev/null || alias tf='tofu'
    alias tfa='tf apply'
    alias tfi='tf init'
    alias tfia='tfi && tfa'
    alias tfp='tf plan -refresh=false'
    alias tfpr='tf plan -refresh=true'
}
_startup_overrides

_startup_completion() {
    # An OMZ update, a changed fpath, or provisioning that swaps one generated
    # completion for another can replace completion names or registrations
    # without changing their count. Check all three, while keeping compinit's
    # ownership checks and checks for added/removed files. The Git lookup
    # happens after the first prompt along with the rest of this task.
    local revision="$(command git -C "$ZSH" rev-parse HEAD 2>/dev/null)"
    local -a generated=("$ZSH_CACHE_DIR"/completions/_*(N:t))
    local metadata="# dotfiles revision: $revision fpath: $fpath generated: $generated"
    local -a dump_lines
    [[ ! -r "$ZSH_COMPDUMP" ]] || dump_lines=("${(@f)$(<"$ZSH_COMPDUMP")}")
    if [[ "${dump_lines[-1]-}" != "$metadata" ]]; then
        command rm -f -- "$ZSH_COMPDUMP" "$ZSH_COMPDUMP.zwc"
    fi
    autoload -Uz compinit
    # Despite its name, compinit sets _comp_secure=yes when compaudit fails
    # and -i excludes insecure entries. Reset it before each initialization.
    unset _comp_secure
    compinit -i -d "$ZSH_COMPDUMP" || return
    if [[ "$_comp_secure" == yes ]]; then
        handle_completion_insecurities
    fi
    dump_lines=("${(@f)$(<"$ZSH_COMPDUMP")}")
    [[ "${dump_lines[-1]-}" == "$metadata" ]] || print -r -- "$metadata" >>"$ZSH_COMPDUMP"
    local definition
    for definition in "${_startup_compdefs[@]}"; do
        eval "compdef $definition"
    done
    unset _startup_compdefs
}

_startup_plugin() {
    # zsh-defer uses LOCAL_TRAPS; the watcher's signal handlers must survive
    # this call. Options themselves are established synchronously above.
    unsetopt localtraps
    if [[ "$1" == git-prompt-watcher ]] && (( $+functions[_stop_git_watcher] )); then
        _stop_git_watcher
        chpwd_functions=("${(@)chpwd_functions:#_check_git_repo_change}")
        zshexit_functions=("${(@)zshexit_functions:#_git_prompt_watcher_exit}")
    fi
    _startup_source "plugins/$1/$1.plugin.zsh"
    local result=$?
    _startup_overrides
    # The initial zle-line-init already happened before this task was run.
    if [[ "$1" == git-auto-fetch && -n ${zsh_defer_options+x} ]] &&
        (( $+functions[git-fetch-all] )); then
        git-fetch-all
    fi
    return $result
}

_startup_finish() {
    local startup_file
    for startup_file in "$ZSH_CUSTOM"/*.zsh(N); do source "$startup_file"; done
    _startup_overrides
    unfunction git starship _startup_starship_init fzf zoxide _startup_cached
    unfunction _startup_source _startup_completion _startup_plugin _startup_overrides _startup_enqueue _startup_finish
    _startup_pending=0
}

# The installer owns downloads; opening a terminal never requires the network.
# A missing dependency or a `zsh -ic command` still gets a fully initialized
# shell, using the same tasks synchronously.
if [[ -o interactive && -o zle && -t 0 && -z ${ZSH_EXECUTION_STRING:-} &&
    -r "${ZSH_DEFER_DIR:-$HOME/.local/share/zsh-defer}/zsh-defer.plugin.zsh" ]]; then
    source "${ZSH_DEFER_DIR:-$HOME/.local/share/zsh-defer}/zsh-defer.plugin.zsh"
    # Upstream registers a plain function, where PENDING/KEYS_QUEUED_COUNT
    # are unavailable. Register its existing widget so typing takes priority
    # between tasks. This substitution becomes a no-op if upstream fixes it.
    functions[_zsh-defer-schedule]=${functions[_zsh-defer-schedule]/'zle -F $fd _zsh-defer-resume'/'zle -F -w $fd _zsh-defer-resume'}
    # Redisplay without rerunning precmd (direnv and Starship) after every
    # plugin. Keep output and errors visible.
    _startup_enqueue() { zsh-defer -a +r "$@" }
else
    _startup_enqueue() { "$@" }
fi
_startup_pending=1
# Completion comes first; keep plugin order (especially fzf before fzf-tab).
# Tasks run cooperatively in this shell: typing can interrupt the queue
# between tasks, but cannot preempt a task that has already started.
_startup_enqueue _startup_completion
for _startup_name in $plugins; do
    case "$_startup_name" in
        direnv|starship|iterm2|zoxide) continue ;;
    esac
    _startup_enqueue _startup_plugin "$_startup_name"
done
unset _startup_name
_startup_enqueue _startup_finish
