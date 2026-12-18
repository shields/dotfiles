<!--
Copyright © 2025-2026 Michael Shields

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

# AGENTS.md

## Commands

- **Emacs Setup**: `emacs --batch --script home/dot_emacs.d/provision.el`
- **Linux tests**: `make test-linux` provisions a Debian 13 image in Docker and
  runs `make test lint` inside it, so it also covers uncommitted changes.
  `MODULES` selects Brewfile modules (`dev` by default, and `make test lint`
  needs its tools). The image also gets the cf that CI pins, and
  `DOTFILES_FAIL_ON_SKIP=1` makes a skipped test fail there too. The first run
  takes tens of minutes.
- **CI**: `.github/workflows/ci.yml` runs `make lint build test` on
  ubuntu-26.04 as the "Lint and test" check, after `make ci-tools`
  (`tools/install_ci_tools.sh`) installs the tools the tests need and
  `make setup` installs the locked dependencies. `DOTFILES_FAIL_ON_SKIP=1` makes
  any skipped pytest test fail the run, so a test that needs a new tool needs it
  added to the script, not a skip. Zsh tests have no skip mechanism; keep it
  that way. `tools/cf-version` pins cf; bump it by hand. `zizmor.yml` audits
  the workflows.
- **Formatting**: `make lint` runs `prettier --check .` and `make fmt` runs
  `prettier --write .`, so both cover every file type Prettier supports natively
  (not TOML, which needs a plugin) except what `.gitignore` and
  `.prettierignore` list. A Prettier bump that changes the output fails CI until
  `make fmt` is run.
- **Fonts**: `tools/create_nerd_commit_mono.sh` rebuilds the Nerd Font in
  `home/private_Library/private_Fonts/` from `commit-mono/` (checked by
  `make test`)
- **Benchmark**: `make bench` times `wt` with hyperfine in a throwaway repo;
  `zsh tools/bench_wt.zsh --rc` adds the interactive shell's chpwd hooks, and
  repeated `-s` compares implementations
- **Shell startup**: `make bench-startup` times a login shell to its first
  prompt and profiles where the time goes; `zsh tools/bench_startup.zsh`'s
  repeated `-s` compares `.zshrc` candidates before provisioning them, and
  `--ready` includes all deferred initialization

## Deployment

`provision.sh` runs on macOS and on Debian Linux, which it tells apart with
`uname -s`; any other OS is an error. Once Homebrew is installed and updated,
`provision.sh` installs chezmoi, which installs the files in `home/`, selected
by `.chezmoiroot`, before any package installer that reads them runs: npm, for
one, reads `~/.npmrc`. The README lists their source and destination paths.
`make diff` previews these files and `make apply` installs them independently
of provisioning. Both use this checkout explicitly. Existing conflicts fail,
including on first adoption; the README describes interactive resolution.
Debian starts a new account with copies of `/etc/skel/.bashrc` and
`/etc/skel/.profile`, and in a Lima VM Lima's boot script appends a block from
`# Lima BEGIN` to `# Lima END` to those and to `.zshrc`, creating whichever is
missing. On Linux `provision.sh` first removes each of the three that, without
those blocks, is empty or still identical to its skeleton; a file with a
`# Lima BEGIN` that no `# Lima END` follows stays. Lima appends the block on
every boot to a file that does not contain `# Lima BEGIN`, so the managed
`.profile`, `.bashrc` and `.zshrc` contain it in a comment.
Chezmoi reads uncommitted and untracked files in `home/`, so keep only deployable
configuration there, apart from files that `home/.chezmoiignore` names, such as
the Emacs `AGENTS.md`, `CLAUDE.md` and `provision.el` that belong beside the
configuration they describe and set up. Claude Code loads a nested
`AGENTS.md` only through a `CLAUDE.md` beside it that imports it with
`@AGENTS.md`. Test rendered output in temporary homes with chezmoi's
config, cache and persistent state isolated too (`tests/test_provision.py`).

It installs the remaining dotfiles by piping
`git ls-files` through `tar` into `$HOME`: every git-tracked path starting
with `.` (e.g. `.claude/settings.json`, `.config/karabiner/`), except
`.github/`, which holds GitHub-specific repository configuration. The copy
excludes chezmoi metadata and its managed paths, so each path has one
installer, and `repo_only_paths`, the dotfiles that configure only this
repository, such as `.ruff.toml`.
Provisioning deletes an installed copy of one of those, or of
`retired_paths`, the dotfiles it no longer installs, only if its content was
committed here at any path, and then each directory that the copy leaves empty.
When chezmoi stops managing a file, add its path in `$HOME` to `retired_paths`,
since chezmoi leaves the installed copy behind; a template's output is never a
committed blob, so its copy stays. `retired_paths` must keep at least one entry,
since bash 3.2 cannot expand an empty array under `set -u`. Untracked files
are not copied by tar. Files are copied, not symlinked, so this repo is the
source of truth; edits take effect after `make apply` for the chezmoi files or
`./provision.sh` for the rest.

- macOS also copies `Library/`, which holds the settings that applications
  rewrite and that chezmoi would therefore report as conflicts.
- Linux leaves out the files that only a Mac can use. For the tar copy the list
  is `copy_paths` in `provision.sh`, and for chezmoi it is
  `home/.chezmoiignore`. `tests/test_provision.py` checks both, so a new
  macOS-only file needs an entry there too.
- The macOS-only steps are functions in `provision/macos.sh`, which
  `provision.sh` calls in the order a macOS run needs them. Call them as plain
  statements: inside `fn &&`, `fn ||` or `if fn`, errexit is off. The apt
  packages and locale on Linux are `provision/linux-system.sh`, run with sudo.
  `provision.sh` makes Debian's zsh the login shell only after chezmoi has
  installed the zsh startup files, since a zsh login without them runs
  zsh-newuser-install, which can write a `~/.zshrc` that fails the apply.
- `provision.sh` and everything else that runs on macOS must work in bash 3.2:
  no `mapfile`, associative arrays or `${var,,}`, and no expansion of an empty
  array under `set -u`.
- Check whether a change is needed before invoking `sudo`. Provisioning steps
  that are already satisfied must not invoke `sudo`, including for temporary
  files, cleanup, or permissions that are already correct.

Most machines keep everything on one volume, but one Mac's `~/src` is a symlink
to `/Volumes/Data/src` on an external drive. Configuration must work in both
layouts; `.codex/README.md` describes how the uv cache and Codex worktrees
follow the checkouts there.

Homebrew packages are modules, `brew/*.Brewfile`. The `Brewfile` in the root is
a loader for `base`, `macos` or `linux`, and the selected optional modules.
`./provision.sh [--remove-modules] [MODULE... | none]` saves the selection in
`~/.config/dotfiles/brew-modules` (the logic is in `provision/modules.sh`) and
refuses to drop an installed module without `--remove-modules`. A new module is
installed only where it has been named once. Add packages with
`brew bundle add --file=brew/<module>.Brewfile`. Never run `brew bundle dump`:
it would overwrite the loader. The README describes the modules.

`provision/cli-tools.sh` holds what `provision.sh` does for command-line tools
that Homebrew cannot. brew bundle waits one day for a new npm release and not at
all for cargo or go, so provisioning waits three days. `cargo_install_global`
installs each Brewfile `cargo` entry before brew bundle runs, since building a
crate runs its build scripts. `npm_install_global` and `go_install_global`
reinstall each `npm` and `go` entry after it, since installing those runs no
package code. Each picks the newest version that is three days old: for npm, up
to the latest tag; for cargo, the newest stable release; for go, the version
`go install PKG@latest` would choose, aged by its commit time, which its
publisher sets (npm and crates.io stamp the time themselves). Go modules under
`msrl.dev`, which are this repository owner's own and mostly untagged, install
at `@latest` without waiting. As brew bundle
does, they leave alone a go binary built from a checkout and a crate installed
from a path, and replace a crate installed from git. ghist and freshl, also the
owner's own, come from `shields/tap`, whose bottles brew bundle installs without
that wait.
When `--remove-modules` drops a module, `dropped_packages_remove` runs before
the new selection is saved, so a failure leaves the same command to retry it.
`brew bundle cleanup` skips an npm, cargo or go type that no selected module
lists, so for each such type it calls `npm_remove_global`, `cargo_remove_global`
or `go_remove_global` on the dropped modules' packages.
`completion_install` writes the zsh completion of cf into
`$ZSH_CACHE_DIR/completions` (the directory `.zshrc` puts on `fpath`), so no
tool runs at shell startup to generate it. `rustup_prune_toolchains` uninstalls
the toolchains pinned to a version or a date whose `bin` files, except the
debugger wrappers, nothing has accessed in the given number of days.
Each returns nonzero on any failure; call them where `set -e` applies, not as
an `if` or `||` condition, so a failure stops provisioning.

`tools/stage_tree.sh DEST` copies the working tree (tracked files and untracked
files that are not ignored) into a new git repository at `DEST` and fails if
gitleaks finds a secret there. `make test-linux` builds
`tools/linux-test.Dockerfile` from such a copy, which runs `./provision.sh` in a
Debian 13 image.

Throwaway VMs belong to `cog`, in shields/cog; the README states the contract.

- `provision/claude-model-pricing.json` holds the `modelPricing` rates for the
  models `cg` uses, which Claude Code reads only from managed settings.
  `provision/linux-system.sh` installs it in
  `/etc/claude-code/managed-settings.d/` beside the `managed-settings.json` that
  `cog` writes, and `macos.sh`'s `macos_claude_model_pricing` in
  `/Library/Application Support/ClaudeCode/`. A model ID change in `cg` needs
  the same change there, without the `[1m]` suffix that Claude Code ignores when
  it matches prices; `tests/test_zsh_startup.py` checks that they agree.
- `provision/claude-throwaway-prompts.json` is a managed `PermissionRequest`
  hook that denies a Bash or Monitor prompt where `/etc/cog-throwaway` exists.
  `provision/linux-system.sh` installs it beside the pricing on every Linux
  machine, so the hook tests the marker each time it runs: `cog` writes the
  marker after provisioning. It must be a managed hook, since `cog`'s managed
  settings set `allowManagedHooksOnly`. As a reader of the throwaway marker it
  belongs to the contract below, and the README lists it.
- `cog` reads `./provision.sh`, `.claude/settings.json` (the `git push` deny
  rules, the `git_guard.py` hook and the status line) and
  `tools/configure_codex.py` from a checkout, and this repository reads the
  markers `/etc/cog-throwaway` and `/etc/cog-gateway`. Changing any of them
  changes the contract in the README, and `cog` needs the same change. `wt`
  reads the gateway marker from `DOTFILES_GITHUB_GATEWAY_MARKER` when it is
  set. `git_guard.py` takes that variable only to hide the marker, so nothing
  that sets the hook's environment can lift its push check; the tests point it
  at a missing file and test the hook's allow path in-process.
  `.zshrc`'s `_claude_start`, which `c` and `cg` share, tests the throwaway
  marker, which `DOTFILES_THROWAWAY_MARKER` can point elsewhere in a test, and
  must stay a builtin-only test.

Shared agent instructions live in `.agents/AGENTS.md`. The global
`~/.claude/CLAUDE.md` imports them with `@../.agents/AGENTS.md` and adds
Claude-specific instructions. Chezmoi installs both from the checkout through
templates in `home/`, and `home/dot_codex/AGENTS.md.tmpl` concatenates
`.agents/AGENTS.md` and `.codex/instructions.md` into the global
`~/.codex/AGENTS.md`, since Codex does not expand `@` imports. Edit those
source files to change Codex's instructions; the installed file is generated.
`.claude/CLAUDE.md` stays in the checkout because it is also this repository's
project instructions for Claude Code.

## Code Style

- **Shell Scripts**: set -euo pipefail, prefer absolute paths
  - In Zsh, never use lowercase `path` as a local or general-purpose variable:
    it is a special array tied to `PATH`, so shadowing it can break command
    lookup and `chpwd` hooks. Use a descriptive name such as `worktree_path`.
