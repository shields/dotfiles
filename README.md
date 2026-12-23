<!--
Copyright © 2020, 2022, 2026 Michael Shields

Licensed under the Apache License, Version 2.0 (the "License");
you may not use this file except in compliance with the License.
You may obtain a copy of the License at

    http://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License.
-->

# dotfiles

Configuration for macOS and Debian machines: the shell, git, Emacs, Vim, the
terminals, and the Claude Code and Codex agents. `provision.sh` installs it,
together with the packages it needs.

## macOS provisioning

1. `git clone https://github.com/shields/dotfiles.git ~/src/github.com/shields/dotfiles`
   (macOS offers to install git with the command line tools the first time you
   run it)
1. In System Settings > Privacy & Security > Full Disk Access, turn on
   access for the terminal app, then quit and reopen it
1. `cd ~/src/github.com/shields/dotfiles`
1. `./provision.sh`
1. Reboot

Additional steps not yet automated:

- Open Karabiner-Elements and grant permissions
- Open Chrome and sign in
- Open System Settings and add Karabiner-Elements under Login Items &
  Extensions

Many preferences can be translated to `defaults write` settings using
`tools/diff_defaults.py`.

## Dotfile preview and apply

Chezmoi reads its source files from `home/`, selected by `.chezmoiroot`. Each
file installs at the path its name gives it: chezmoi turns `dot_` into a leading
`.` and drops the `private_`, `executable_`, `exact_` and `symlink_` prefixes
and the `.tmpl` suffix, which say how to install the file.
`chezmoi --source "$PWD" managed` lists the paths it installs on this machine:
`home/.chezmoiignore` leaves the files that need a Mac out elsewhere. `~/.zsh.d`
holds only managed files, since `.zshrc` sources every `*.zsh` there, so apply
reports any other file in it as a conflict to remove. Where a `private_`
directory such as `~/.ssh` exists with a mode other than 0700, the first apply
reports a conflict.

Edit the source files and, from this checkout, run:

```sh
make diff
make apply
```

Both targets use this checkout explicitly, so they work from git worktrees too.
Chezmoi reads the working files, including uncommitted and untracked files in
`home/`. Keep only deployable configuration there, apart from the files that
`home/.chezmoiignore` never installs. Use `./provision.sh` to install the other
dotfiles.

Chezmoi is in the base Brewfile module; on an existing machine, install it
with `brew install chezmoi` before the first preview. `provision.sh` applies
these files before installing packages. Both it and `make apply` fail if an
existing file conflicts, including on the first adoption. After reviewing
`make diff`, resolve the differences in the source files or use:

```sh
chezmoi --source "$PWD" --less-interactive apply
```

That command asks before replacing conflicting files. To keep edits made
directly to an installed, untemplated file, use
`chezmoi --source "$PWD" re-add ~/.config/bat/config` (substituting its path)
and review the git diff. For `.gitconfig`, edit its template or use
`chezmoi --source "$PWD" merge ~/.gitconfig`. The templates for
`~/.agents/AGENTS.md`, `~/.claude/CLAUDE.md` and `~/.codex/AGENTS.md` only
include `.agents/AGENTS.md`, `.claude/CLAUDE.md` and `.codex/instructions.md`
from the checkout, and `re-add` skips a templated file without an error, so
make an edit to one of those installed files in the checkout's file instead.

## Brewfile modules

What `provision.sh` installs with Homebrew is split into modules,
`brew/<module>.Brewfile`. The `Brewfile` in the root only loads `base`, the
operating system's own module (`macos` or `linux`) and the optional modules
that are selected.

| Module  | Contents                                                                                                       |
| ------- | -------------------------------------------------------------------------------------------------------------- |
| `base`  | Always installed: git, gh, shell tools, Python, Node, Go, uv, and the Claude Code and Codex casks.             |
| `dev`   | Linters, formatters, language servers, compilers and other development tools, and the cargo, go and npm tools. |
| `cloud` | Cloud and Kubernetes command-line tools, including the Google Cloud CLI and Cloudflare's `cf` (from npm).      |
| `data`  | Databases, R, mail and sync tools.                                                                             |
| `media` | Image, audio and video tools.                                                                                  |
| `macos` | Always installed on macOS: casks, Mac App Store apps, GNU tools, Emacs Plus and other macOS-only packages.     |
| `linux` | Always installed on Linux: Emacs.                                                                              |

```
./provision.sh [--remove-modules] [MODULE... | none]
```

- The selection is saved in `~/.config/dotfiles/brew-modules`, as a
  space-separated list that may be empty. Without arguments, `./provision.sh`
  uses the saved selection. Where none is saved, macOS installs every optional
  module and Linux installs `dev`.
- Module names on the command line replace the saved selection. `none` selects
  no optional modules.
- Naming fewer modules than are installed would uninstall their packages, so
  `provision.sh` stops and prints what `brew bundle cleanup` would uninstall.
  Pass `--remove-modules` to go ahead. That also uninstalls a dropped module's
  npm, cargo or go packages when no remaining module lists any of that type,
  which `brew bundle cleanup` leaves alone and its preview leaves out.
- A module added to `brew/` is not installed on a machine that has a saved
  selection until you name it once, for example
  `./provision.sh dev cloud newmodule`.
- To change what a module installs, edit `brew/<module>.Brewfile`, or run
  `brew bundle add --file=brew/<module>.Brewfile ...` (or `remove`).
- To check a machine against its modules, run
  `brew bundle check --verbose --no-upgrade` and `brew bundle cleanup` (without
  `--force`) in an interactive shell. Without `--no-upgrade`, the check also
  fails for any npm, cargo or go entry with a newer version, since provisioning
  holds each release back for three days. The cargo entries are found only where
  rustup's `bin` is on the `PATH`, which `.zshrc` arranges.
- Do not run `brew bundle dump`: it would replace the loader with a flat list.

Provisioning upgrades formulae through Bundle, which also manages services
declared with `restart_service: :changed` in a Brewfile. Cask upgrades run
separately and exclude Chrome. The macOS Brewfile installs
`shields/tap/mute-on-lock` with `restart_service: :changed` to start its login
service and restart it on upgrades. The dev Brewfile installs ghist and freshl
from the same tap as bottles, so Homebrew's `rust` formula is not installed. The
tap has bottles for Apple silicon on macOS 15 and later and for Linux on arm64
and x86_64; anywhere else, Homebrew builds them from source with its `rust`.

Provisioning removes the modules that no go command has used in 30 days from
Go's module cache, and go downloads one again when a build needs it.

With `dev`, provisioning also uninstalls each rustup toolchain pinned to a
version or a date, as a project's `rust-toolchain.toml` names one, that nothing
has run in 30 days, and clears bun's package cache. rustup installs a toolchain
again when a project's `rust-toolchain.toml` next calls for it.

## Persistent Linux box

A Linux machine that you reach over SSH gets the same shell, git, Emacs (in the
terminal) and agent setup as the Mac. It needs Debian 13 on x86_64 or arm64 and
a regular user with sudo; Homebrew refuses to run as root.

1. `sudo apt update && sudo apt install git tmux`
1. `git clone https://github.com/shields/dotfiles.git ~/src/github.com/shields/dotfiles`
1. `cd ~/src/github.com/shields/dotfiles`
1. Run `tmux`, then `./provision.sh [MODULE...]` inside it, so that a dropped
   connection does not stop a run that takes tens of minutes. The default is the
   `dev` module; see Brewfile modules above.
1. If sudo asks for a password, expect two prompts: one at the start, for the
   packages that `provision/linux-system.sh` installs from apt, and a second one
   near the end, for the libraries that Playwright's browser needs and for
   making zsh the login shell.

`provision.sh` makes Debian's `/usr/bin/zsh` the login shell, generates the
`en_US.UTF-8` locale and installs Homebrew in `/home/linuxbrew/.linuxbrew`.
Running it again is safe, and takes a few minutes.

Nothing secret is in the repository, so log in once on each machine:

- GitHub: `gh auth login`, or a fine-grained token that is limited to the
  repositories you need: `gh auth login --with-token`. git uses `gh` as its
  credential helper.
- Claude Code: `claude auth login`, or run `claude setup-token` and put the
  token in `~/.config/secrets/CLAUDE_CODE_OAUTH_TOKEN` (mode 0600). Interactive
  zsh shells on Linux export it from there.
- Codex: `codex login --device-auth`
- Cloudflare, for the agents (optional): an API token, and nothing else, in
  `~/.config/secrets/CLOUDFLARE_API_TOKEN` (mode 0600). `c`, `cg` and `cx` pass
  it to the agent as `CLOUDFLARE_API_TOKEN`, drop every other Cloudflare
  credential from its environment, and refuse to start when the file holds
  anything else. `.codex/README.md` says what the token should allow.
- Fireworks, for `cg` (optional): an API key in
  `~/.config/secrets/FIREWORKS_API_KEY` (mode 0600).
  [docs/claude-code.md](docs/claude-code.md) describes `cg`, which starts Claude
  Code on GLM-5.3.

Login shells set `LANG` to `en_US.UTF-8` when the SSH client did not send one,
but a non-interactive `ssh box command` runs without a `LANG` unless the client
sends it (`SendEnv LANG`). The system `ssh_config` of Debian and of macOS's own
`/usr/bin/ssh` does, but Homebrew's `ssh`, which `provision.sh` installs and
`.zshrc` puts first in `PATH` on a Mac, does not.

## Throwaway VMs

Throwaway VMs, on this Mac with Lima or in Cloudflare containers, where Claude
Code and Codex run with no sandbox and no permission prompts, are made by the
`cog` command from [shields/cog](https://github.com/shields/cog). A VM is a
clone of a base that `cog base` provisions from a dotfiles checkout.

`docs/dotfiles-contract.md` in that repository states what `cog` needs from
this one and which marker files this one reads. `tests/test_cog_contract.py`
checks this repository's side and holds the list of files that read the markers.

## More documentation

- [docs/ssh-keys.md](docs/ssh-keys.md): the RSA-4096 keys in the macOS Keychain
  and on a YubiKey, and how to set each up.
- [docs/terminal-look.md](docs/terminal-look.md): the font and colors that
  Ghostty, Herdr and iTerm2 share.
- [docs/whitespace-display.md](docs/whitespace-display.md): the markers that
  Emacs and Vim draw for soft wraps, tabs, trailing spaces and no-break spaces,
  and what the pager marks.
- [docs/claude-code.md](docs/claude-code.md): `cg`; `c` and `claude` through
  `cog`'s proxy on a Mac; and the status line in a pooled session.
- [docs/testing-on-linux.md](docs/testing-on-linux.md): `make test-linux`,
  which provisions a Debian 13 image in Docker and runs the tests in it.
- [docs/provisioning.md](docs/provisioning.md): how `provision.sh` installs the
  dotfiles and the command-line tools, for someone changing it.
