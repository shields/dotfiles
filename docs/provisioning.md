<!--
Copyright © 2026 Michael Shields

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

# Provisioning

How `provision.sh` and the scripts in `provision/` fit together. The README
describes using them; this file is for changing them.

## Order

`provision.sh` tells macOS and Debian Linux apart with `uname -s` and fails on
anything else. Once Homebrew is installed and updated it installs chezmoi,
which installs the files in `home/` before any package installer that reads them
runs: npm, for one, reads `~/.npmrc`. `make diff` and `make apply` use chezmoi
alone and so work independently of provisioning.

The macOS-only steps are functions in `provision/macos.sh`, which `provision.sh`
calls in the order a macOS run needs them. The apt packages and locale on Linux
are `provision/linux-system.sh`, run with sudo. On Linux the login shell becomes
Debian's zsh only after chezmoi has installed the zsh startup files.

## The two installers

Chezmoi installs `home/`. `provision.sh` installs the remaining dotfiles by
piping `git ls-files` through `tar` into `$HOME`: every git-tracked path
starting with `.` (such as `.claude/settings.json` and `.config/karabiner/`),
except these:

- `.github/`, which holds GitHub-specific repository configuration.
- Chezmoi's metadata and the paths it manages, so each path has one installer.
- `repo_only_paths`, the dotfiles that configure only this repository, such as
  `.ruff.toml`.

Untracked files are not copied. macOS also copies `Library/`, which holds the
settings that applications rewrite and that chezmoi would therefore report as
conflicts. Linux leaves out the files that only a Mac can use: `copy_paths` in
`provision.sh` lists them for the tar copy and `home/.chezmoiignore` for
chezmoi.

A home provisioned by an older version of the script may hold copies of
`repo_only_paths` or of `retired_paths`, the dotfiles it no longer installs.
Provisioning deletes such a copy only if its content was committed here at any
path, so that a file of the user's own stays, and then each directory that the
copy leaves empty. `retired_paths` must keep at least one entry.

Debian starts a new account with copies of `/etc/skel/.bashrc` and
`/etc/skel/.profile`, and in a Lima VM Lima's boot script appends a block from
`# Lima BEGIN` to `# Lima END` to those and to `.zshrc`, creating whichever is
missing. Before applying chezmoi, a Linux run removes each of the three that,
without those blocks, is empty or still identical to its skeleton; one with a
`# Lima BEGIN` that no `# Lima END` follows stays. Lima appends its block on
every boot to a file that lacks `# Lima BEGIN`, so the managed `.profile`,
`.bashrc` and `.zshrc` contain it in a comment.

## Packages

Homebrew packages are modules, `brew/*.Brewfile`; the root `Brewfile` loads
`base`, the OS module and the selected optional modules. `provision/modules.sh`
resolves and saves the selection in `~/.config/dotfiles/brew-modules`, and the
README describes the command line. Dropped modules' npm, cargo and go packages
are removed by `dropped_packages_remove`, before the new selection is saved, so
a failure leaves the same command to retry it. That is needed because
`brew bundle cleanup` skips an npm, cargo or go type that no selected module
lists.

`provision/cli-tools.sh` holds what `provision.sh` does for command-line tools
that Homebrew cannot. It waits three days after a release before installing an
npm, cargo or go package, where brew bundle waits one day for npm and not at all
for cargo or go. `cargo_install_global` runs before brew bundle, since building
a crate runs its build scripts; `npm_install_global` and `go_install_global` run
after it, since installing those runs no package code. Each picks the newest
version that is old enough. Go modules under `msrl.dev`, the repository owner's
own and mostly untagged, install at `@latest` without waiting; so do ghist and
freshl, which come from `shields/tap` as bottles. The header of `cli-tools.sh`
and the comments on each function give the details.

`completion_install` writes the zsh completion of cf into
`$ZSH_CACHE_DIR/completions`, which `.zshrc` puts on `fpath`.
`rustup_prune_toolchains` uninstalls pinned Rust toolchains that nothing has run
for a number of days.

## Testing

`tools/stage_tree.sh DEST` copies the working tree, tracked files and untracked
files that are not ignored, into a new git repository at `DEST` and fails if
gitleaks finds a secret there. `make test-linux` builds
`tools/linux-test.Dockerfile` from such a copy, which runs `./provision.sh` in a
Debian 13 image; `docs/testing-on-linux.md` describes it.
