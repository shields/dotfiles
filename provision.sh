#!/bin/bash

set -euo pipefail

# Copyright © 2018-2026 Michael Shields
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

unset CDPATH
cd "$(dirname "$0")"
dotfiles_root=$PWD
user=$(id -un)

uname_s=$(uname -s)
case $uname_s in
Darwin) os=macos ;;
Linux) os=linux ;;
*)
    echo "provision.sh: unsupported OS $uname_s; only macOS and Linux are supported" >&2
    exit 1
    ;;
esac

if [[ $os == linux && $(id -u) -eq 0 ]]; then
    echo "provision.sh: run as a regular user with sudo access; Homebrew refuses to run as root" >&2
    exit 1
fi

source provision/modules.sh
source provision/cli-tools.sh
if [[ $os == macos ]]; then
    source provision/macos.sh
fi

# Homebrew's prefix is not chosen until later, so look in each place it can be.
have_brew=0
brew_found=
for brew_candidate in /opt/homebrew/bin/brew /usr/local/bin/brew /home/linuxbrew/.linuxbrew/bin/brew; do
    if [[ -x $brew_candidate ]]; then
        have_brew=1
        brew_found=$brew_candidate
        break
    fi
done
selection_file=$HOME/.config/dotfiles/brew-modules
modules_status=0
modules_resolve "$os" "$dotfiles_root/brew" "$selection_file" "$have_brew" "$@" || modules_status=$?
if [[ $modules_status -eq 3 && $have_brew -eq 1 ]]; then
    echo "brew bundle cleanup would uninstall:" >&2
    # With stdin on a terminal, brew asks whether to proceed and uninstalls on y;
    # reading /dev/null makes this only a preview.
    HOMEBREW_DOTFILES_BREW_MODULES=${modules_selection:-none} "$brew_found" bundle cleanup --file="$dotfiles_root/Brewfile" >&2 </dev/null || true
fi
if [[ $modules_status -ne 0 ]]; then
    exit "$modules_status"
fi
# Before the selection is saved, so that rerunning the same command retries a
# failed removal, and before brew bundle cleanup removes rustup with dev.
if [[ -n $modules_dropped && $have_brew -eq 1 ]]; then
    rustup_prefix=$("$brew_found" --prefix rustup)
    HOMEBREW_DOTFILES_BREW_MODULES=${modules_selection:-none} PATH="${brew_found%/*}:$rustup_prefix/bin:$PATH" \
        dropped_packages_remove "$dotfiles_root/brew" "$modules_dropped"
fi
modules_persist "$selection_file" "$modules_selection"
# Brew drops empty HOMEBREW_* variables, so an empty selection is written as none.
export HOMEBREW_DOTFILES_BREW_MODULES=${modules_selection:-none}

if [[ $os == linux ]]; then
    sudo "$dotfiles_root/provision/linux-system.sh" "$user"
fi

if [[ $os == macos ]]; then
    macos_emudhra_workaround
fi

# Install Homebrew (which will take tens of minutes).
if [[ $os == linux ]]; then
    HOMEBREW_PREFIX="/home/linuxbrew/.linuxbrew"
    if [[ ! -x $HOMEBREW_PREFIX/bin/brew ]]; then
        install_script=$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)
        NONINTERACTIVE=1 /bin/bash -c "$install_script"
    fi
else
    # Use path selection logic from https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh
    # We will install full Xcode later from the Mac App Store.
    UNAME_MACHINE="$(/usr/bin/uname -m)"
    if [[ ${UNAME_MACHINE} == "arm64" ]]; then
        HOMEBREW_PREFIX="/opt/homebrew"
        HOMEBREW_REPOSITORY="${HOMEBREW_PREFIX}"
    else
        HOMEBREW_PREFIX="/usr/local"
        HOMEBREW_REPOSITORY="${HOMEBREW_PREFIX}/Homebrew"
    fi
    if [[ ! -d $HOMEBREW_REPOSITORY ]]; then
        # CI=1 suppresses confirmation prompts.
        CI=1 /bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"
    fi
fi

eval "$($HOMEBREW_PREFIX/bin/brew shellenv)"

brew analytics off

if [[ $os == macos ]]; then
    macos_preflight
fi

# Oh My Zsh installation. This is the interesting part of
# https://raw.github.com/ohmyzsh/ohmyzsh/master/tools/install.sh
if [[ ! -d "$HOME/.oh-my-zsh" ]]; then
    git clone --depth=1 https://github.com/ohmyzsh/ohmyzsh "$HOME/.oh-my-zsh"
fi
"$HOME/.oh-my-zsh/tools/upgrade.sh" -v minimal

# Install or update the deferred startup scheduler.
if [[ ! -d "$HOME/.local/share/zsh-defer" ]]; then
    git clone --depth=1 https://github.com/romkatv/zsh-defer "$HOME/.local/share/zsh-defer"
else
    git -C "$HOME/.local/share/zsh-defer" pull --ff-only
fi

# Install or update fzf-tab plugin
if [[ ! -d "$HOME/.oh-my-zsh/custom/plugins/fzf-tab" ]]; then
    git clone --depth=1 https://github.com/Aloxaf/fzf-tab "$HOME/.oh-my-zsh/custom/plugins/fzf-tab"
else
    (cd "$HOME/.oh-my-zsh/custom/plugins/fzf-tab" && git pull)
fi

# Install or update git-prompt-watcher plugin
if [[ ! -d "$HOME/.oh-my-zsh/custom/plugins/git-prompt-watcher" ]]; then
    git clone --depth=1 https://github.com/shields/git-prompt-watcher "$HOME/.oh-my-zsh/custom/plugins/git-prompt-watcher"
else
    (cd "$HOME/.oh-my-zsh/custom/plugins/git-prompt-watcher" && git pull)
fi

brew update

# Debian gives a new account /etc/skel's .bashrc and .profile, and in a Lima VM
# Lima's boot script appends a block from "# Lima BEGIN" to "# Lima END" to
# those and to .zshrc, creating whichever is missing: an account whose home
# directory existed first has no skeleton copies. Chezmoi reports each file as
# a conflict. Remove one only while, without Lima's blocks, it is the
# skeleton's copy or empty, so that a file of the user's own stays. The lines
# after a "# Lima BEGIN" that no "# Lima END" follows may be the user's, so awk
# fails there, which under pipefail keeps the file.
if [[ $os == linux ]]; then
    for startup_name in .bashrc .profile .zshrc; do
        startup_file=$HOME/$startup_name
        for pristine in "/etc/skel/$startup_name" /dev/null; do
            if [[ -f $startup_file && ! -L $startup_file ]] &&
                awk '/^# Lima BEGIN$/ { lima = 1 } !lima { print } /^# Lima END$/ { lima = 0 } END { exit lima }' "$startup_file" |
                cmp -s "$pristine" -; then
                rm -- "$startup_file"
            fi
        done
    done
fi

# Before the package installers, which read files that chezmoi installs: npm,
# which runs for brew bundle and cargo_install_global, reads ignore-scripts
# from ~/.npmrc.
brew install chezmoi
if ! chezmoi --source "$dotfiles_root" --less-interactive --error-on-conflict apply; then
    echo "provision.sh: chezmoi apply failed; run 'make diff' and resolve any conflicts as described in README.md" >&2
    exit 1
fi

# Dotfiles that configure only this repository, each named by the path its
# copy in $HOME has. The two .emacs.d files are tracked in home/dot_emacs.d.
repo_only_paths=(
    .editorconfig .gitignore .prettierignore .ruff.toml
    .codex/README.md .codex/instructions.md
    .emacs.d/AGENTS.md .emacs.d/provision.el
)
# Dotfiles that this repository installed once and no longer does. Keep at
# least one entry: bash 3.2 expands an empty array as unset under set -u.
retired_paths=(
    .claude/skills/ty-lsp/.claude-plugin/plugin.json
    .claude/skills/ty-lsp/.lsp.json
)

# Copy the dotfiles that chezmoi does not manage, right after the ones it does:
# .claude/settings.json runs hooks that chezmoi installs.
copy_paths=(
    '.*' ':(exclude).github' ':(exclude).chezmoi*'
    ':(exclude).agents/AGENTS.md'
    ':(exclude).agents/skills/bughunt/SKILL.md'
    ':(exclude).agents/skills/deep-search/SKILL.md'
    ':(exclude).agents/skills/deep-search/references/known-item.md'
    ':(exclude).agents/skills/deep-search/references/lost-page.md'
    ':(exclude).agents/skills/deep-search/references/provenance.md'
    ':(exclude).agents/skills/deep-search/references/synthesis.md'
    ':(exclude).agents/skills/transcribe/SKILL.md'
    ':(exclude).bash_profile'
    ':(exclude).bashrc'
    ':(exclude).claude/CLAUDE.md'
    ':(exclude).claude/hooks/dependency_guard.py'
    ':(exclude).claude/skills/bughunt'
    ':(exclude).claude/skills/deep-search'
    ':(exclude).claude/skills/transcribe'
    ':(exclude).claude/statusline.sh'
    ':(exclude).codex/AGENTS.md'
    ':(exclude).codex/hooks.json'
    ':(exclude).codex/hooks/git_guard.py'
    ':(exclude).codex/rules/no-push.rules'
    ':(exclude).codex/rules/protect-repositories.rules'
    ':(exclude).config/alacritty/alacritty.toml'
    ':(exclude).config/bat/config'
    ':(exclude).config/emacs-plus/build.yml'
    ':(exclude).config/ghostty/config'
    ':(exclude).config/git/ignore'
    ':(exclude).config/herdr-app/settings.json'
    ':(exclude).config/herdr-app/themes/shields.json'
    ':(exclude).config/repomix/repomix.config.json'
    ':(exclude).config/starship.toml'
    ':(exclude).config/yt-dlp/config'
    ':(exclude).emacs.d/early-init.el'
    ':(exclude).emacs.d/init.el'
    ':(exclude).emacs.d/lisp/init-ai.el'
    ':(exclude).emacs.d/lisp/init-calc.el'
    ':(exclude).emacs.d/lisp/init-calendar.el'
    ':(exclude).emacs.d/lisp/init-compile.el'
    ':(exclude).emacs.d/lisp/init-completion.el'
    ':(exclude).emacs.d/lisp/init-core.el'
    ':(exclude).emacs.d/lisp/init-debug.el'
    ':(exclude).emacs.d/lisp/init-dired.el'
    ':(exclude).emacs.d/lisp/init-display.el'
    ':(exclude).emacs.d/lisp/init-doc.el'
    ':(exclude).emacs.d/lisp/init-editing.el'
    ':(exclude).emacs.d/lisp/init-eglot.el'
    ':(exclude).emacs.d/lisp/init-extras.el'
    ':(exclude).emacs.d/lisp/init-files.el'
    ':(exclude).emacs.d/lisp/init-keybindings.el'
    ':(exclude).emacs.d/lisp/init-magit.el'
    ':(exclude).emacs.d/lisp/init-modeline.el'
    ':(exclude).emacs.d/lisp/init-prog-modes.el'
    ':(exclude).emacs.d/lisp/init-search.el'
    ':(exclude).emacs.d/lisp/init-spell.el'
    ':(exclude).emacs.d/lisp/init-terminal.el'
    ':(exclude).emacs.d/lisp/init-text-modes.el'
    ':(exclude).emacs.d/shields-theme.el'
    ':(exclude).gitconfig'
    ':(exclude).gnupg/gpg-agent.conf'
    ':(exclude).iTerm2/shell_integration.zsh'
    ':(exclude).inputrc'
    ':(exclude).mailrc'
    ':(exclude).npmrc'
    ':(exclude).profile'
    ':(exclude).ripgreprc'
    ':(exclude).ssh/config'
    ':(exclude).tmux.conf'
    ':(exclude).vimrc'
    ':(exclude).wgetrc'
    ':(exclude).zprofile'
    ':(exclude).zsh.d/eff_short_wordlist_2_0.NOTICE'
    ':(exclude).zsh.d/eff_short_wordlist_2_0.txt'
    ':(exclude).zsh.d/gcl.zsh'
    ':(exclude).zsh.d/wt.zsh'
    ':(exclude).zshenv'
    ':(exclude).zshrc'
    ':(exclude)Library/Application Support/desktoppr/navy_blue.png'
    ':(exclude)Library/Fonts/CommitMonoShieldsNerdFont-Bold.otf'
    ':(exclude)Library/Fonts/CommitMonoShieldsNerdFont-BoldItalic.otf'
    ':(exclude)Library/Fonts/CommitMonoShieldsNerdFont-Italic.otf'
    ':(exclude)Library/Fonts/CommitMonoShieldsNerdFont-Regular.otf'
    ':(exclude)Library/Keyboard Layouts/Shields.keylayout'
    ':(exclude)Library/LaunchAgents/com.msrl.dotfiles.clean-downloads.plist'
    ':(exclude)Library/LaunchAgents/com.msrl.dotfiles.docker-prune.plist'
    ':(exclude)Library/LaunchAgents/com.msrl.dotfiles.ssh-add.plist'
    ':(exclude)Library/LaunchAgents/com.msrl.emacs.plist'
    ':(exclude)bin/$'
    ':(exclude)bin/chrome-tabs-to-markdown'
    ':(exclude)bin/clean_downloads.py'
    ':(exclude)bin/docker-prune'
    ':(exclude)bin/ghfork'
    ':(exclude)bin/git-add-upstream'
    ':(exclude)bin/pager'
    ':(exclude)bin/review-with'
    ':(exclude)bin/ssh-keygen-keychain'
    ':(exclude)bin/zpl-print'
)
for repo_only_path in "${repo_only_paths[@]}"; do
    copy_paths+=(":(exclude)$repo_only_path")
done
case $os in
macos)
    copy_paths+=(
        Library
    )
    ;;
linux)
    copy_paths+=(
        ':(exclude).CFUserTextEncoding'
        ':(exclude).iTerm2/com.googlecode.iterm2.plist'
        ':(exclude).config/karabiner'
    )
    ;;
esac
git ls-files -z -- "${copy_paths[@]}" | tar --null -cf - -T - | (cd "$HOME" && tar xvf -)

# A home provisioned by an older version of this script may hold copies of these
# paths. Remove one only if its content was committed here, at any path, so that
# a file of the user's own stays, and then each directory that it leaves empty.
for stale_path in "${repo_only_paths[@]}" "${retired_paths[@]}"; do
    stale_copy=$HOME/$stale_path
    # Under a symlinked directory, the path in $HOME can be the checkout's own file.
    if [[ ! -f $stale_copy || -L $stale_copy || $stale_copy -ef $stale_path ]]; then
        continue
    fi
    stale_blob=$(git hash-object -- "$stale_copy")
    stale_commit=$(git log --all --format=%H -1 --find-object="$stale_blob")
    if [[ -n $stale_commit ]]; then
        rm -- "$stale_copy"
        stale_dir=${stale_copy%/*}
        # rmdir fails on a symlink to a directory, even an empty one.
        while [[ $stale_dir != "$HOME" && ! -L $stale_dir && -z $(ls -A -- "$stale_dir") ]]; do
            rmdir -- "$stale_dir"
            stale_dir=${stale_dir%/*}
        done
    fi
done

if [[ $os == linux && -f /etc/cog-gateway ]]; then
    rm -f "$HOME/.codex/rules/no-push.rules"
fi

# brew bundle finds cargo only on the PATH brew was started with. Without it,
# the cargo entries install the rust formula, which cleanup then removes.
# Homebrew asks before it installs dependencies, which rustup has on Linux.
# cargo_install_global needs node, which brew bundle has not yet installed on a
# new machine.
if modules_has "$modules_selection" dev; then
    brew install --yes rustup node
    rustup_prefix=$(brew --prefix rustup)
    export PATH="$rustup_prefix/bin:$PATH"
    rustup update stable
    rustup default stable >/dev/null
fi

cargo_crates=$(brew bundle list --cargo)
for cargo_crate in $cargo_crates; do
    cargo_install_global "$cargo_crate"
done

# Homebrew bundle sync. Edit brew/*.Brewfile to change what is installed, or
# use `brew bundle add --file=brew/<module>.Brewfile`.
# Bundle's --upgrade-formulae keeps casks in the Chrome-filtered step below:
# https://docs.brew.sh/Manpage#bundle-subcommand
# Upgrade selection checks both full and short formula names.
brew_formulae=$(brew bundle list --formula | awk -F/ '{print $0; if (NF > 1) print $NF}' | paste -sd, -)
brew bundle --force --no-upgrade --upgrade-formulae="$brew_formulae" | (grep -v '^Using ' || true)
brew bundle cleanup --force
# Suppress upgrade of Chrome since it doesn't like to be upgraded while running.
brew outdated --greedy-auto-updates --cask --quiet | sed '/^google-chrome$/d' | xargs -r brew upgrade --cask --yes
brew autoremove

npm_packages=$(brew bundle list --npm)
for npm_package in $npm_packages; do
    npm_install_global "$npm_package"
done
go_packages=$(brew bundle list --go)
for go_package in $go_packages; do
    go_install_global "$go_package"
done

# Only .zshrc exports DO_NOT_TRACK, and cf reports every run without it.
if modules_has "$modules_selection" cloud; then
    DO_NOT_TRACK=1 completion_install cf cf complete zsh
else
    completion_remove cf
fi
# Homebrew's ghist installs its zsh completion in site-functions, which a copy
# in the completion cache would shadow.
completion_remove ghist

# The image build mounts Homebrew's download cache to keep it for the next
# build, which --prune=all would empty.
if [[ -n ${DOTFILES_KEEP_BREW_DOWNLOADS-} ]]; then
    brew cleanup
else
    brew cleanup --prune=all
fi

# The same cache that .zshenv selects, for a run started outside zsh.
if [[ $HOME/src -ef /Volumes/Data/src ]]; then
    export UV_CACHE_DIR=${UV_CACHE_DIR:-/Volumes/Data/uv-cache.noindex}
fi
uv cache prune

go clean -modcache

if modules_has "$modules_selection" dev; then
    rustup_prune_toolchains 30
    bun pm cache rm
fi

if [[ $os == macos ]]; then
    # On Linux, /var/run/docker.sock can exist without the user being able to
    # use it, which docker-prune's socket check cannot tell.
    "$HOME/bin/docker-prune"
    macos_xcode
    macos_login_shell
    macos_emudhra_workaround
    macos_claude_model_pricing
fi

# Plugins!
export PIP_DISABLE_PIP_VERSION_CHECK=1
if modules_has "$modules_selection" data; then
    llm install --upgrade llm-{gemini,anthropic,perplexity,cmd,openai-plugin} | (grep -v '^Requirement already satisfied:' || true)
fi
if modules_has "$modules_selection" cloud; then
    gcloud --quiet components update
fi

if [[ $os == macos ]]; then
    macos_defaults
fi

# Emacs setup
emacs --batch --script home/dot_emacs.d/provision.el
if [[ $os == macos ]]; then
    macos_emacs_app
fi

# Bootstrap TLS trust to GitHub SSH trust.
if [ ! -f "$HOME/.ssh/known_hosts" ] || ! grep -q '^github\.com ' "$HOME/.ssh/known_hosts"; then
    mkdir -p "$HOME/.ssh"
    curl -s -L \
        -H "Accept: application/vnd.github+json" \
        -H "X-GitHub-Api-Version: 2022-11-28" \
        https://api.github.com/meta |
        jq -r '.ssh_keys[]' |
        sed -e 's/^/github.com /' >>"$HOME/.ssh/known_hosts"
fi

# Go setup. Tools (goimports, etc.) are installed to GOPATH's bin directory via
# the Brewfile's `go` entries; only Go's own settings belong here.
go telemetry on

# Globally available MCP servers for Claude Code and Codex.
add_user_mcp_server() {
    local name="$1"
    shift

    claude mcp remove "$name" -s user 2>/dev/null || true
    claude mcp add "$name" -s user -- "$@"
    codex mcp remove "$name" 2>/dev/null || true
    codex mcp add "$name" -- "$@"
}

if [[ $os == macos ]]; then
    add_user_mcp_server playwright npx @playwright/mcp@latest --headless
else
    playwright_version=$(npm view @playwright/mcp version)
    add_user_mcp_server playwright npx "@playwright/mcp@$playwright_version" --headless --browser chromium
    npx -y -p "@playwright/mcp@$playwright_version" playwright install chromium
    # The browser's system libraries come from apt, so this needs root, and a
    # second password prompt where sudo asks for one. root's PATH leaves out the
    # user's own bin directories and puts the user-owned Homebrew prefix last, so
    # only node and npx come from it. sudo drops DEBIAN_FRONTEND, so env sets it
    # for the apt-get that Playwright runs.
    sudo -v
    sudo env DEBIAN_FRONTEND=noninteractive PATH="/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin:$HOMEBREW_PREFIX/bin" npx -y -p "@playwright/mcp@$playwright_version" playwright install-deps chromium

    # Debian's zsh is the login shell, so that a broken Linuxbrew cannot lock out
    # logins. It takes over only after chezmoi has installed its startup files: a
    # zsh login without them runs zsh-newuser-install, which can write a ~/.zshrc
    # that chezmoi apply then refuses to replace. Here sudo still remembers the
    # password it just asked for.
    login_shell=$(getent passwd "$user" | cut -d: -f7)
    if [[ $login_shell != /usr/bin/zsh ]]; then
        sudo chsh -s /usr/bin/zsh "$user"
    fi
fi
uv run --project "$dotfiles_root" --no-dev python "$dotfiles_root/tools/configure_codex.py" "$HOME/.codex/config.toml"

if [[ $os == linux ]]; then
    mkdir -p "$HOME/.config/git"
    for credential_url in https://github.com https://gist.github.com; do
        # A gateway guest uses the helper for github.com that cog sets in
        # ~/.config/git/config, and this loop would replace it with the gh helper.
        if [[ $credential_url == https://github.com && -f /etc/cog-gateway ]]; then
            continue
        fi
        git config --file "$HOME/.config/git/config" "credential.$credential_url.helper" '!gh auth git-credential'
    done

    # Without hasCompletedOnboarding, Claude Code ignores CLAUDE_CODE_OAUTH_TOKEN.
    # A repository is trusted only by its own entry, not a parent directory's,
    # and `claude -p` ignores its permissions.allow until it is.
    claude_json=$HOME/.claude.json
    if [[ ! -s $claude_json ]]; then
        (umask 077 && printf '{}\n' >"$claude_json")
    fi
    claude_json_new=$(mktemp "$claude_json.XXXXXX")
    if ! jq --arg root "$dotfiles_root" \
        '.hasCompletedOnboarding = true | .projects[$root].hasTrustDialogAccepted = true' \
        "$claude_json" >"$claude_json_new" || [[ ! -s $claude_json_new ]]; then
        rm -f "$claude_json_new"
        echo "provision.sh: cannot update $claude_json" >&2
        exit 1
    fi
    mv "$claude_json_new" "$claude_json"
fi

if [[ $os == macos ]]; then
    macos_finish
fi
