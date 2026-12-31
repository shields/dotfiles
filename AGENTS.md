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
  that way. `tools/cf-version` pins cf; bump it by hand. The script pins chezmoi,
  and Renovate updates it. `zizmor.yml` audits the workflows.
- **Formatting**: `make lint` runs `bun fmt --check` and `make fmt` runs
  `bun fmt`, so both cover every file type Bun's formatter supports except what
  `.gitignore` and `.prettierignore` list, which includes TOML. A Bun bump that
  changes the output fails CI until `make fmt` is run.
- **Bun**: `package.json` pins Bun as the exact optional dependencies
  `@oven/bun-darwin-aarch64`, `@oven/bun-linux-aarch64` and
  `@oven/bun-linux-x64`, and `bun install` installs the one for the machine.
  The Makefile runs it as `$(BUN)` and puts it first on `PATH` for the scripts
  it runs, and a target that needs Bun depends on `bun-install`, a phony target
  that runs `bun install` on every make and changes nothing when the install is
  current. It first checks that `packageManager` equals this machine's pin and
  that the pin exists, and fails before installing anything otherwise. It runs
  `bun install` with a Bun from outside `node_modules` unless the installed
  build is current, so that the install never runs a build it replaces, and
  then checks the installed build's version, so that a download that failed is
  caught. A damaged build fails with a message to remove
  `node_modules/@oven/BUILD/package.json` and run make again, then
  `bun pm cache rm` if that fails. Nothing in `node_modules` is deleted. Never add the `bun` package: its binary comes from a postinstall
  script, which an ignore-scripts setting skips, and the stub it leaves in
  `node_modules/.bin` shadows Bun.
  `packageManager` in `package.json` equals the three packages' version and is
  what CI's `setup-bun` installs to run the first `bun install`. Renovate
  updates the three packages, `packageManager` and `@types/bun` together.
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

`provision.sh` runs on macOS and on Debian Linux and rejects any other OS. Read
`docs/provisioning.md` before changing provisioning: it explains the order of
the steps, the two installers and the release cooldown.

- Two installers share the dotfiles. Chezmoi installs `home/`, selected by
  `.chezmoiroot`; `provision.sh` copies the other tracked dotfiles with `tar`.
  Edits take effect after `make apply` for the first and `./provision.sh` for
  the second. Neither links an installed file to the checkout, so the checkout
  stays the source of truth.
- Chezmoi reads uncommitted and untracked files in `home/`, so keep only
  deployable configuration there, apart from files that `home/.chezmoiignore`
  names, such as the Emacs `AGENTS.md`, `CLAUDE.md` and `provision.el`. Claude
  Code loads a nested `AGENTS.md` only through a `CLAUDE.md` beside it that
  imports it with `@AGENTS.md`.
- Test rendered output in temporary homes with chezmoi's config, cache and
  persistent state isolated too (`tests/test_provision.py`).
- When chezmoi stops managing a file, add its path in `$HOME` to
  `retired_paths` in `provision.sh`, since chezmoi leaves the installed copy
  behind. A template's output is never a committed blob, so its copy stays.
- A new file that only a Mac can use needs an entry in `copy_paths` in
  `provision.sh` if `tar` copies it, and in `home/.chezmoiignore` if chezmoi
  installs it; `tests/test_provision.py` checks both.
- `provision/macos.sh` and `provision/cli-tools.sh` functions return nonzero on
  any failure. Call them as plain statements: inside `fn &&`, `fn ||` or
  `if fn`, errexit is off and a failure would not stop provisioning.
- `provision.sh` and everything else that runs on macOS must work in bash 3.2:
  no `mapfile`, associative arrays or `${var,,}`, and no expansion of an empty
  array under `set -u`.
- Check whether a change is needed before invoking `sudo`. Provisioning steps
  that are already satisfied must not invoke `sudo`, including for temporary
  files, cleanup, or permissions that are already correct.
- Configuration must work where one Mac's `~/src` is a symlink to
  `/Volumes/Data/src` on an external drive, as well as where everything is on
  one volume; `.codex/README.md` describes how the uv cache and Codex worktrees
  follow the checkouts there.
- Homebrew packages are modules, `brew/*.Brewfile`, and the root `Brewfile` is
  a loader. Never run `brew bundle dump`: it would overwrite the loader. Add
  packages with `brew bundle add --file=brew/<module>.Brewfile`.

Throwaway VMs belong to `cog`, in shields/cog; its `docs/dotfiles-contract.md`
states the contract between the two repositories. Comments beside the code say
where `cog` relies on a path, a word or a value here.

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
  belongs to the contract, and `READERS` in `tests/test_cog_contract.py` lists
  it.
- `cog` reads `./provision.sh`, `.claude/settings.json` (the `git push` deny
  rules, the `git_guard.py` hook and the status line) and
  `tools/configure_codex.py` from a checkout, and this repository reads the
  markers `/etc/cog-throwaway` and `/etc/cog-gateway`. Changing any of them
  changes the contract in cog's `docs/dotfiles-contract.md`, and `cog` needs the
  same change. Tests move the markers with environment variables: `wt` reads the
  gateway marker from `DOTFILES_GITHUB_GATEWAY_MARKER`, the status line from
  `DOTFILES_GATEWAY_MARKER`. `git_guard.py` takes the first only to hide the
  marker, so nothing that sets the hook's environment can lift its push check;
  the tests point it at a missing file and test the hook's allow path
  in-process. `.zshrc`'s `_claude_start`, which `c` and `cg` share, tests the
  throwaway marker, which `DOTFILES_THROWAWAY_MARKER` can point elsewhere in a
  test, and must stay a builtin-only test.

Shared agent instructions live in `.agents/AGENTS.md`. The global
`~/.claude/CLAUDE.md` imports them with `@../.agents/AGENTS.md` and adds
Claude-specific instructions. Chezmoi installs both from the checkout through
templates in `home/`, and `home/dot_codex/AGENTS.md.tmpl` concatenates
`.agents/AGENTS.md` and `.codex/instructions.md` into the global
`~/.codex/AGENTS.md`, since Codex does not expand `@` imports. Edit those
source files to change Codex's instructions; the installed file is generated.
`.claude/CLAUDE.md` stays in the checkout because it is also this repository's
project instructions for Claude Code.

## Documentation

The README is the entry point: how to provision a machine, preview and apply the
dotfiles, choose Brewfile modules and set up a Linux box, and it points to the
contract with `cog` in cog's `docs/dotfiles-contract.md`. Reference detail goes
in a file under `docs/`. The README's last section lists those files, so add a
new one to it.

## Code Style

- **Shell Scripts**: set -euo pipefail, prefer absolute paths
  - In Zsh, never use lowercase `path` as a local or general-purpose variable:
    it is a special array tied to `PATH`, so shadowing it can break command
    lookup and `chpwd` hooks. Use a descriptive name such as `worktree_path`.
