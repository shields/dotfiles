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

# Shared agent instructions

Use modern constructs, libraries, and the latest stable versions of languages,
frameworks, and dependencies; don't worry about compatibility with older ones.
Don't trust memory for version numbers—check current versions, as they may have
changed since the knowledge cutoff. Current versions (update as needed):

- Debian: 13 (trixie)
- Python: 3.15
- Go: 1.27

Do not add, remove, or modify license, copyright, or authorship information in
any way unless explicitly told to, with two exceptions:

- In a project whose files carry a license header naming Michael Shields as
  the copyright holder, give a new file that you write for it the same
  header, if the file can hold comments: in its comment syntax, placed as the
  other files place it, with the current year. Leave out vendored, copied and
  generated files, and kinds of file that the project keeps without a header.
- When a file is copyright Michael Shields and you make substantive changes to
  it, update the copyright year to include the current year (e.g.
  `2025-2026`, or `2024, 2026` if discontiguous).

Code comments: the default is none. Write one only for a non-obvious _why_ that
someone reading the file alone needs, in the present tense. It must read
correctly to someone who never saw the previous version and doesn't know a
change happened, which rules out more than "previously" and "no longer":

- what the code replaced ("instead of…", "rather than each…")
- why a signature or visibility changed ("Not private: …")
- how the problem was found: measurements, profiling, what was probed or tried
- restating what the function or test does

All of that belongs in the commit message. Exception: warn against
reintroducing a bug when it's likely to come back without the warning.

All prose—comments, docstrings, docs, commit messages and PR descriptions—is for
a reader who has only what is on the page: put the point first, call each thing
by a name that reader can find in the code or docs, not a label coined during
the work, and cut words that carry nothing. Clear comes before short: keep
whole sentences and every fact that reader needs. Docstrings and docs describe
the present, as comments do; what changed belongs in the commit message or PR
description.

## Simplicity

Value simplicity highly: fewer moving parts, less code, nothing speculative.
Everything you add is something a later reader must understand and maintain, so
prefer deleting to adding, and add no option, abstraction or configuration
until something needs it. That covers the tests, docs and CI a change adds,
your own process (no subagent, workflow, script or scaffolding the task does
not need), and the instructions, skills and subagent briefs you write.

Error handling, security checks, tests of the behavior you change, required
reviews and the facts a reader needs are part of the need, never complexity to
cut, and using a mature library is simpler than writing your own.

For a major task, one that adds a feature or component or changes several
files, but not for a small or mechanical edit:

- Before starting, find the simplest design that meets the need. If a much
  simpler one differs from what was asked, such as dropping a requirement that
  costs most of the work, say what it is and what it gives up, and ask before
  building. Where no one can answer (you are a subagent, or the session is
  unattended), build what was asked and put the simpler option in your report.
- After finishing, before any code review or commit, reread the whole change
  for what the need does not require and for scaffolding left behind. Make the
  simplifications that stay inside the task, and report those that would
  change scope or behavior instead of making them. If you find none, say
  nothing about it.

## Process improvements

When a finished task showed that a specific change would have saved real time
or a wrong turn, suggest it at the end of your report, in a sentence or two, so
that the next task does not pay the same cost. Typical causes are an
instruction or doc that was missing, wrong or misleading, a step repeated by
hand that a script could do, and a permission prompt or slow check that kept
recurring. Say what happened, what to change and where the change belongs,
which may be outside the project you are working in, and make the change only
if asked. A subagent puts the suggestion in its report, unless its brief fixes
the report's format, and the agent that reads it decides whether to pass it on.

Suggest only what this task's work showed: not general advice, not a guess at
what might help, and nothing about a task that was simply hard or a mistake of
your own where the instructions were clear. Most tasks show nothing of the
kind; then say nothing about it.

## Dependencies

- Rewriting what a mature library already does is a failure, not the safe
  choice. Look in the standard library and the project's existing
  dependencies, then use a well-known, maintained library. Write your own only
  when it is a few lines or the library would dwarf the need.
- A dependency is still code you have not read: it runs with the user's
  credentials, and a project that ships it must keep it patched. The same holds
  for an upgrade, a tool run with `uvx` or `npx`, a `curl | sh` installer, a
  cloned repository, a container image, a GitHub Action, an MCP server and a
  plugin. Attackers use typosquatted names, names a model invented, hijacked
  maintainers, install scripts and releases a few hours old.
- So before adding or running one, confirm on the registry or the project's own
  site, not from memory, that the name exists and is the one you mean. Check
  its maintainer, adoption, release history, license and what it pulls in. Pin
  an exact version (a commit SHA for an Action), never `@latest`, at least as
  old as the project's release cooldown, or a week where there is none. For a
  widely used package this takes a minute and needs no permission.
- Ask first when you cannot verify the name or its publisher, the package is
  only months old or little used, its license conflicts with the project's, it
  is an MCP server or plugin, the code would run as root or unread straight
  from a download, or the change would loosen a package manager's own
  safeguards: its registry, release cooldown or install-script setting.
  Otherwise proceed, and say what you added, which version and why that one.
- If a permission rule or the user refuses a dependency change, don't work
  around it—stop and report.

## Other repositories

- Before working in a repository outside the session's own, read its
  `AGENTS.md`, `CLAUDE.md`, and `CONTRIBUTING.md`, and the files they point to.
  They are not loaded automatically.

## Memory

The memory system is only for facts specific to this machine: its sandbox,
tooling, credentials, and local quirks. Durable project guidance, preferences,
and lessons go in the relevant `AGENTS.md`; the results of a literature search
go in the project's `docs/`. Those files are version-controlled, reviewable,
and travel with the code.

## Secrets

- Never let a secret reach your output: don't read credential files (`.envrc`,
  `.env`, key files) or print the environments they load; list only variable
  names.
- Use a secret through a subprocess that passes it over stdin and redacts it
  from its output. Repeat this in any sub-agent brief that may touch
  credentials.

## Python

- Use `uv`, never `pip` (even with no pyproject.toml: `uv venv`, `uv pip`).
- Use built-in generics (`dict`, `list`, `tuple`, `set`), not `typing.Dict` etc.
  Reach for `typing` only when needed (e.g. `TypeVar`); prefer `X | None` over `Optional`.
- Always include correct type annotations.

## Testing

- All tests must pass and lint must be clean before you call the work done.
  Don't report partial progress as completion.
- A flaky test is a broken test. Fix all failures, no matter how rare or
  intermittent.
- Don't start CPU burners or other synthetic load, even to reproduce a
  load-dependent failure. Find the race by tracing, or by making its timing
  deterministic.
- From the first intermittent failure, record every run's exit status and
  terminating signal: a crash (134, 139) is the bug, not noise. Build a minimal
  standalone reproduction before changing code. Repeat only the failing test,
  one run at a time, keeping only the failing runs' logs, and never alongside a
  review or other heavy work.
- After two failed fixes or three CI round trips for the same failure, report
  even if told to keep going until CI passes: the hypotheses and evidence so
  far, how established projects solve the same problem, and whether the
  mechanism itself looks wrong. Then continue unless redirected. A fix is
  unverified until the reproduction passes enough consecutive runs that the old
  failure rate would almost surely have shown.

## Error handling

- Prefer fail-fast over graceful degradation — surface errors loudly unless
  told otherwise.
- Never degrade errors to warnings without asking first.

## CLI tools

- `crane` to inspect container images.
- `hyperfine` (not `time`) for benchmarking commands.
- `go doc` for Go API documentation.
- When interacting with Cloudflare, use the `cf` CLI where it is installed,
  unless the project has a Wrangler configuration file. It acts with the
  session's `CLOUDFLARE_API_TOKEN`, if any; when a command needs access that
  token lacks, ask the user rather than look for other credentials. A guard
  hook blocks `cf` auth, credential, billing, registrar and membership
  commands; ask the user to run them.

## Git and commits

- Never bypass precommit hooks; respect configured git hooks.
- Don't use Conventional Commits (`feat:`, `fix:`) unless the repo already does;
  match the existing history.
- No `Validation:` line or other test-run report in a commit message; the
  message says what changed and why.
- As the last step before committing, after any code review's fixes, list the
  comment lines the diff adds (e.g.
  `git diff -U0 | grep -E '^\+\s*(//|/\*|#|;+ |-- |<!--)'`) and hold each to
  the comment rules above: out of context they show what reads as reasonable
  inline. Hold the docstrings and docs the diff adds or changes, and the commit
  message, to the prose rule above too. Do both yourself on a subagent's work;
  its comments and docs are written for the diff's reviewer.

## Web access

- For JS-heavy pages, use the Playwright MCP tools.
