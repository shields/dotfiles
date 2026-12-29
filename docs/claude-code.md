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

# Claude Code launchers and status line

`c` starts Claude Code, and `cg` starts it on another provider's model. Both
are functions in `home/dot_zshrc`. The gateway they mention is `cog`'s, in
[shields/cog](https://github.com/shields/cog), whose
`docs/claude-on-the-mac.md` and `docs/dotfiles-contract.md` describe its side.

## `cg`: GLM-5.3 through Fireworks

`cg` starts Claude Code like `c`, but on GLM-5.3 through Fireworks'
Anthropic-compatible API, and `cgw` is `cg --worktree`. It needs a Fireworks API
key in `~/.config/secrets/FIREWORKS_API_KEY` (mode 0600), which it passes only
to that `claude`, in place of the Claude login. Outside a throwaway VM the
sandbox hides the key from the commands that `claude` runs in it, but its hooks,
its MCP servers and a command that it runs outside the sandbox, such as
`review-with`, inherit it. In a VM made by `cog` the file holds a placeholder
that the gateway replaces, or is absent and `cg` fails.

Every model alias maps to `accounts/fireworks/models/glm-5p3`, and so does every
subagent, whatever model it names. The status line's cost is at Fireworks'
rates, because provisioning installs `provision/claude-model-pricing.json` as a
managed-settings drop-in, which takes `sudo` once on a Mac. On GLM, Claude
Code's WebSearch, image input and fast mode do not work.

## `c` and `claude` through `cog`'s proxy on a Mac

On a Mac, `cog proxy enable` makes `c`, and a `claude` command that an
interactive shell runs, reach Anthropic through the gateway with an account from
its pool, and `cog proxy disable` returns them to the Mac's own login. Neither
starts while the proxy is not listening. `command claude` starts Claude Code
without the proxy, as does a `claude` that a script, Claude Code's Bash tool or
another program such as `caffeinate` starts. The gateway serves only port 443: a
connection to another port fails, as does git over ssh from a sandboxed command.
A host named in `NO_PROXY` is connected to directly, on any port; `c` and
`claude` add `github.com`, and for another host you export `NO_PROXY` naming it
before you start either, which keeps it.

A program outside the sandbox inherits the proxy settings, including the proxy
URL's key. To call the API it must trust the gateway's CA (curl needs
`--cacert ~/.local/state/cog/ca.pem`) or read `NODE_EXTRA_CA_CERTS`, and a
`claude` it starts needs `CLAUDE_CODE_OAUTH_TOKEN=cog` or `HTTPS_PROXY` unset.
Claude Code treats that token as an inference-only login, so a session behind
the proxy has no Remote Control, Claude in Chrome, background sessions or
`/ultrareview`; `command claude` has them. cog's `docs/claude-on-the-mac.md`
lists the other limits.

## The status line in a pooled session

A session through the gateway's pool shows the pool's usage followed by any
account holds. Three accounts, one of them with no five-hour reading, can show:

    287% 2:30/4:12 142% ƒ204% ○37/●124/●166h

- `287% 2:30/4:12` is the percent left in the five-hour windows, summed over the
  accounts, with the time to each reset.
- `142%` is the weekly quota left across the pool and `ƒ204%` is Fable's.
- `○37/●124/●166h` lists the hours until each weekly reset, soonest first.
  `○` means the account has 0–2% of its weekly quota left. `●` means it has
  more than 2% left.
- A sum in bold means that, at the pool's rate of use, it runs out before any
  account resets that window.
- `??` in place of the sums means that no account has a reading of any window.
- `out 62h` means the gateway hit an account's limit and can try it again in
  62 hours. The line omits `out` when the hold ends exactly at that account's
  `○` reset and both times are confirmed. Holds under an hour still show
  minutes, as in `out 42m`.
- `401 9m` means the account's token was refused. Holds appear soonest first.
- `pool ??` means the gateway's answer was missing or malformed, and the
  session's own five-hour and week segments stay beside it, as they do with a
  gateway that predates the answer's current fields. `pool unusable` means the
  gateway has no usable pool.

`cg` sessions are not pooled and show the usual segments. The script's comments
give how each figure is summed.
