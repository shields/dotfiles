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

# Codex policy

Provisioning makes Codex's sandbox, rules and hook enforce this policy. Restart
Codex after provisioning or after rerunning `tools/configure_codex.py`.

## Starting Codex

Start Codex with `cx`, or `cxw` for `cx --worktree`; both are defined in
`.zshrc`. `cx` starts `codex` through `_agent_run`, as `c` and `cg` start Claude
Code, so the agent gets the Cloudflare API token described under
[The Cloudflare API token](#the-cloudflare-api-token) and no other Cloudflare
credential.

## What the policy blocks

Prefix rules in `home/dot_codex/rules/` forbid `git push`, `gh repo` commands
that change a repository, its autolinks or its deploy keys, `lefthook
uninstall`, and `git commit` with `--no-verify` or `-n` directly after `commit`.
`home/dot_codex/hooks/git_guard.py` supplements them for the cases that prefix
matching misses:

- It finds `git push` after global options (`-C`, `-c`, `--git-dir`,
  `--work-tree`), in command chains, in `sh`, `bash` and `zsh -c` scripts, and
  behind wrappers such as `env`, `nice`, `nohup`, `sudo`, `timeout` and `xargs`.
- It denies a commit with a bypass flag in any position, including the prefixes
  of `--no-verify` that Git accepts, and a commit with a Git configuration
  override other than `-c` with `user.name`, `user.email`, `commit.gpgsign` or
  `tag.gpgsign`. Any `alias.*` override is denied, since it can make another
  word run a commit. With those four settings the commit must be literal text,
  except that an option's value may be a double-quoted string that expands only
  `$name` or `${name}`; a command substitution or backticks, even inside double
  quotes, make a command unreadable and so denied.
- It denies a `gh api` request whose `-X` or `--method`, in any spelling, names
  anything but GET or HEAD. Without a method, `-f`, `-F` and `--input` make
  `gh api` send a POST, so they are denied too. `gh api graphql` is allowed when
  its `query` field is a literal, or a double-quoted string that starts with
  `query` or `{`, and it neither reads a file nor contains `mutation`.
- It denies the `cf` (or `cloudflare`) commands listed next.

### Cloudflare commands

The hook denies `cf` commands that change authentication (`login` and `logout`
anywhere in the command, and `auth create`, `delete`, `activate` and
`deactivate`), create, rotate or reveal credentials, change billing,
subscriptions, payments or monetization, and change registrar domains, account
or organization members, invitations, user groups, SSO, SCIM or OAuth clients.
Credentials are tokens, secrets, API keys, passkeys, IPsec pre-shared keys,
credentials and certificates: any command on a `token` resource is denied
because it returns the secret, as is `--secrets-file`, which uploads Worker
secrets with a deploy. A read verb such as `get` or `list` lets a command on a
credential, billing or membership resource through, unless a write verb comes
first. `cf docs`, `cf cli`, `cf schema` and `cf complete` are allowed, and so is
a bare `--help` or `-h`, when the hook can read the rest of the command. The hook
compares the executable name after Unicode case folding, as the Mac's file
system does, so `CF` counts as `cf`.

Deleting a resource of any other kind is allowed, since a Cloudflare permission
that edits a resource deletes it too, and an edit can destroy as much: a Worker
replaced, a DNS record pointed elsewhere, `cf kv keys put` over an existing key,
`cf d1 databases query` with `DROP TABLE`. What an agent may change, deletes
included, is up to its API token.

The hook denies when it cannot tell what a word means, so write commands in a
form it can read:

- A word that equals a denied word or ends in a credential noun (`app-token`,
  `api-keys`) is denied wherever it stands, even as an option's value, so
  `cf dns records list --name login` is denied. Write `--name=login`; an option
  written with `=` is not checked. A positional has no such form, so the user
  runs that command.
- A word that the shell settles later (an unquoted `$name`, a command
  substitution, a brace expansion, the `{}` of `xargs -I{}`) is denied. `"$name"`
  is accepted only as the value of `-z`, `--zone` or `--profile` or of an option
  written with `=`. Write `xargs -I %`, not `-I{}`.
- A `--help` that another spelling of the flag cancels (`--no-help`,
  `--help=false`, `-qh`) is not a help request, so the command is checked. Not
  even `--help=true` requests help.

`cf self-update` (also `cf update` and `cf self-upgrade`), `cf init`,
`cf deploy` and `cf dev` run package managers or project code, which the hook
does not check. Nor does it look through package runners such as
`npx cf@latest` or `pnpm dlx cf`, and neither agent has a rule against them.

## Limits of the guardrails

Prefix rules match literal argument prefixes, and the hook reads ordinary shell
invocations, command chains and `sh`, `bash` or `zsh -c` scripts. These checks
are guardrails that catch a risky command an agent writes directly. They are not
a boundary against arbitrary code and do not govern GitHub connector tools. They
do not see:

- aliases (`home/dot_gitconfig.tmpl` defines `c`, `ca` and `por`);
- dynamically constructed commands, such as an option supplied by an unquoted
  expansion or `$'...'` when the command names no method or field;
- Git configuration from `GIT_CONFIG_*` variables or `git config`;
- substitutions inside double quotes or backticks: `TOKEN="$(cf accounts tokens
create)"` passes, and no Claude Code deny rule backs the hook for `cf` as one
  does for `git` and `gh`;
- here-document bodies;
- commands run by another program: `xargs`, `find -exec`, `make`, `caffeinate`,
  `env -S`, `sudo -s`, a package runner (`npx`, `bunx`, `uvx`, `pnpm dlx`), or a
  script or interpreter that the agent writes.
  Unwrapping more launchers narrows this gap without closing it.

A limit that holds has to come from what the agent's credentials allow.

## The Cloudflare API token

`_agent_run` passes the agent the API token in
`~/.config/secrets/CLOUDFLARE_API_TOKEN` as `CLOUDFLARE_API_TOKEN` and drops
every other Cloudflare credential from its environment. cf and Wrangler use that
token ahead of any login, and work without reading or writing their own
directories; Wrangler reports that it cannot write its debug log there.

- Without the file, the agent's environment holds no Cloudflare credential,
  though cf also takes one from a `.env` file in its working directory.
- A file that holds anything but one token, or a symlink that points nowhere,
  stops the launch.
- Throwaway VMs get no token, since `cog` puts no real secret in a VM.

The sandboxes of Codex and Claude Code deny reads of the directories where cf,
Wrangler and cloudflared keep the user's own logins, and of `~/.config/secrets`
and `~/.config/lgtmcp` (`CREDENTIAL_DIRECTORIES` in `tools/configure_codex.py`).
`permissions.deny` in `.claude/settings.json` adds a `Read` rule for each, since
a sandbox `denyRead` entry does not stop Claude Code's Read tool. An agent
cannot act as the user with Cloudflare unless Claude Code runs a command outside
its sandbox: a failed command that it retries there, or `review-with`, which
`sandbox.excludedCommands` in `.claude/settings.json` names. A set
`XDG_CONFIG_HOME` moves cf's directory to `$XDG_CONFIG_HOME/cloudflare`, which
the denials cover only if it is `~/.config`.

What the token allows is what an agent can do with Cloudflare, however it runs
cf or Wrangler, and the agent can read the token itself. Create it in the
Cloudflare dashboard as an account-owned token, with an IP filter and an expiry.
Leave out the API token, billing, membership and registrar permissions.
Cloudflare's permissions do not separate deleting from editing, so grant Edit
only on what can be redeployed from source, such as Workers and Pages, and Read
or nothing on what holds data or live names: R2 buckets, KV namespaces, D1
databases, zones and DNS.

## What provisioning configures

`provision.sh` runs `tools/configure_codex.py`, which writes
`~/.codex/config.toml` through Codex's `config/batchWrite` and keeps other
settings:

- `approvals_reviewer = "auto_review"` and `features.worktrees = true`.
- A CLI status line with the model and reasoning effort, project, branch,
  permissions, approval mode, context usage, five-hour and weekly limits, and
  fast mode, without colors. This is provisioned on macOS and Linux, VM bases
  included.
- A `dev` permission profile extending `:workspace`, selected as the default. It
  grants writes to `~/.cache/uv` and `/Volumes/Data/uv-cache.noindex`, denies
  reads of the credential directories, and enables network access with the Codex
  network proxy disabled: commands reach the network directly while filesystem
  writes stay sandboxed, and domain rules are inactive. Other filesystem and
  network settings in the profile are preserved, and every run disables the
  proxy again.
- Trust for `~/src/github.com/shields/dotfiles`, unless the config already has
  an entry for that key. Codex matches a project key against a repository's
  root, so every other repository still gets its own trust prompt.
- On a machine marked by `/etc/cog-throwaway`, `:danger-full-access` as the
  default permissions instead of `dev`. `cog` runs the script again after
  installing that marker, so the user-level `dev` selection cannot override the
  throwaway defaults. After converting an existing machine to a throwaway
  environment, rerun the script and restart Codex.

### Hook installation and trust

Chezmoi installs `home/dot_codex/` into `~/.codex/`. Codex skips new or changed
hook definitions until they are trusted, so the script writes
`hooks.state.<key>.trusted_hash` for each hook in `~/.codex/hooks.json`, using
the hash Codex computed for the installed definition. `/hooks` then shows
`git_guard.py` as trusted after a restart, a change to its command is trusted
again on the next provisioning, and Lima clones and the Cloudflare image inherit
the trust. A hand edit to `~/.codex/hooks.json` shows up in `/hooks` as modified
until provisioning runs again or you review it there. The script fails, showing
any warnings Codex reports, if Codex lists no hook from that file or says that
the file does not load. It skips trust when `~/.codex/hooks.json` is absent or
`config.toml` sets `features.hooks = false`, which disables the hook; hooks are
otherwise enabled by default.

The hook command runs `git_guard.py` with the first executable `python3` that
reports Python 3.15 or newer in `/opt/homebrew/bin`, `/usr/local/bin` and
`/home/linuxbrew/.linuxbrew/bin`, in that order. It never searches `PATH`, so
neither a hijacked `PATH` nor an older Python in `~/.local/bin` can stand in for
it. When none qualifies, the command prints a recovery hint to stderr and exits
2, which Codex treats as a block with the hint as its reason: a missing or
incompatible interpreter stops Bash tool calls rather than silently turning the
check off. Only the lookup fails closed; Codex treats any other nonzero exit as
a non-blocking hook failure and runs the command anyway. Codex runs the command
with `$SHELL -lc` and Claude Code with `sh -c`, so keep it valid in both.

Claude Code runs the same hook: `.claude/settings.json` registers
`~/.codex/hooks/git_guard.py` as a `PreToolUse` hook for Bash and Monitor with
the same interpreter lookup, which also catches the spellings that its
string-matched deny rules miss, such as `/usr/bin/git push` and `env git push`.
Its registration sets `onFailure` to `block`, so a crash or a timeout stops the
command. The deny rules for `gh api` write methods and for
`git -c core.hooksPath` stay, because Claude Code's matcher also looks inside a
double-quoted `$(...)` and backticks, which the hook does not.

### Gateway guests

Where `/etc/cog-gateway` exists, the machine is a guest of `cog`'s GitHub
gateway, which decides which branches a push may update. The hook lets
`git push` through, chezmoi does not install `~/.codex/rules/no-push.rules`, and
provisioning removes an installed copy. A test can hide the marker from the hook
by setting `DOTFILES_GITHUB_GATEWAY_MARKER` to another path; no value lets a
push through where the marker is missing.

## Worktrees and the uv cache on an external drive

Where `~/src` is `/Volumes/Data/src` (an external drive), `.zshenv` and
`provision.sh` point `UV_CACHE_DIR` at `/Volumes/Data/uv-cache.noindex`, and
`tools/configure_codex.py` sets `desktop.git-worktree-root` to
`/Volumes/Data/codex-worktrees`, so that worktrees from `cxw` and the cache share
a volume and uv can link packages into venvs. Everywhere else, uv keeps
`~/.cache/uv`, Codex keeps its default worktree location, and the write grants
for the missing path, here and in `.claude/settings.json`, do nothing.

The script never removes the worktree setting, so while the drive is unmounted,
`cxw` fails with "cannot create worktree root" until the drive returns or you
delete `[desktop] git-worktree-root` from `~/.codex/config.toml`.

## Tests

`uv run pytest tests/test_codex_policy.py tests/test_agent_hooks.py` checks the
hook, the rules and how both agents launch the hook, and
`tests/test_configure_codex.py` checks `tools/configure_codex.py` against a stub
`codex` and, when installed, the real CLI. Tests that need the Codex CLI or cf
skip without them, none of the test commands is executed, and all configuration
files stay in temporary directories, never in `~/.codex`.

`tests/test_codex_policy.py` checks the cf word lists against every command in
the installed cf package, so a new cf release that adds an uncovered shape fails
that test. The test expects a verdict from each command's HTTP method and
category, but copies the money and member prefixes and the `auth` verbs from the
hook, so a resource missing from both passes. CI installs the version that
`tools/cf-version` pins; bump it by hand.

## References

[Codex permissions](https://learn.chatgpt.com/docs/permissions),
[Codex rules](https://learn.chatgpt.com/docs/agent-configuration/rules) and
[Codex hooks](https://learn.chatgpt.com/docs/hooks).
