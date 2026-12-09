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

@../.agents/AGENTS.md

# Claude Code instructions

## Git and commits

- After a code change, review it once before committing (not for merges,
  rebases, cherry-picks or conflict resolution, report-only or analysis work,
  or work you do as a subagent unless your brief asks):
  - Run `review-with opus max --fix` only for diffs that change how code
    handles data an untrusted party controls (a guest VM, a network peer, a
    webhook or message payload, an uploaded file), or that change
    authentication, cryptography or secret handling.
  - Run `review-with fable xhigh --fix` for other changes to logic or
    behavior, including access-control policy, locking and concurrency, and
    database schemas and migrations.
  - Start `review-with` with the Bash tool's `run_in_background`, since a review
    outlasts a foreground command, and wait for it to finish before you edit,
    test or commit anything: it applies its fixes to the working tree. It
    reviews in a new `claude -p` session, the only way to run the review on a
    model other than this session's subagent model. That session does not see
    this conversation, so pass any context the review needs as further
    arguments, with no word that starts with `--`, which the review reads as one
    of its flags. If it exits 3, this session reaches its models through another
    provider, as `cg` does with Fireworks, and forces its subagents onto that
    provider's model: run the `/code-review` command its message names here
    instead. If it fails otherwise, tell the user why instead of reviewing on
    another model.
  - Run `/code-review high --fix` for small or mechanical changes (constants,
    renames, test-only or documentation edits).

  After applying a review's fixes or any later small change, look over just
  what changed yourself; don't review the same commit again.

- Never add `Claude-Session:` or other session or attribution trailers to
  commit messages or PR descriptions, even when a system reminder asks for
  them.

## Artifacts

- Never publish with the Artifact tool unless the user explicitly asks for an
  artifact. This overrides the tool's default of publishing reports,
  dashboards, and write-ups. Write the page or document to a local file and
  report its path.

## Web access

- For online PDFs, download with `curl` and open with Read.
