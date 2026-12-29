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
  - Run `review-with opus max --fix` only when a substantial part of the diff
    changes code that parses, validates, authorizes, renders or executes input
    from a party that could attack (a guest VM, a network peer, a webhook or
    message payload, an uploaded file), or code that implements
    authentication, cryptography or secret handling.
  - Run `review-with fable xhigh --fix` for other changes to logic or
    behavior, including access-control policy, locking and concurrency,
    database schemas and migrations, logic over data already validated and
    stored, and configuration that wires an existing secret or key (CI
    workflows, deploy scripts, key lists, firewall rules). A later commit that
    fixes what a review found, if it is more than a small change, gets this
    review too, even in code that would otherwise get `max`.
  - Start `review-with` with the Bash tool's `run_in_background`, since a review
    outlasts a foreground command, and don't edit, test or commit in the tree
    it reviews until it finishes: it applies its fixes there. Call it by its
    bare name as the whole command, and name another directory with `-C DIR`:
    a `cd`, another command, a pipe, a redirection other than `2>&1`, a command
    substitution or a full path to `review-with` keeps the call in the
    sandbox, where the review cannot reach its model. It reviews in a
    new `claude -p` session, the only way to run the review on a model other
    than this session's subagent model. That session does not see this
    conversation, so pass any context the review needs as further arguments,
    with no word that starts with `--`, which the review reads as one of its
    flags. If it exits 3, this session reaches its models through another
    provider, as `cg` does with Fireworks, and forces its subagents onto that
    provider's model: run the `/code-review` command its message names here
    instead. If it fails otherwise, tell the user why instead of reviewing on
    another model.
  - Run `/code-review high --fix` for small or mechanical changes (constants,
    renames, test-only or documentation edits), and wait for it.
  - A review with no target covers every commit that `origin/HEAD` lacks as
    well as the uncommitted change, and `--fix` fixes what it finds anywhere in
    that scope. When the branch holds commits already reviewed, say in the
    arguments what to review, such as `BASE..HEAD` or the uncommitted change's
    paths.

  An `xhigh` review takes ten to thirty minutes and a `max` review an hour or
  more. Use the time, but never in the tree under review. Read ahead and draft
  in the scratchpad. Do a task that needs neither the change under review nor
  the files it touches in a worktree under the scratchpad on its own branch
  (`git worktree add -b BRANCH DIR`; where `/etc/cog-gateway` holds a UUID, a
  branch you push must start with `cog/UUID/`), and review it there with
  `review-with -C DIR`, as `review-with -C DIR fable high --fix` if it is small
  or mechanical: `/code-review` sees only this session's tree. Move work
  between worktrees as commits or patches, never with `git stash`, which they
  all share, and once a worktree's work has moved, remove it and its branch
  unless you pushed that branch. Where `review-with` exits 3, only
  `/code-review` is left, so keep to this session's tree.

  During an `xhigh` review, but not a `max` one unless the user says so, you
  may also build a planned next step that depends on the change under review.
  Build it in a scratchpad worktree on a copy of that change. Take the copy as
  a patch, with `git add -N` on the change's own new files first so that it
  includes them; that writes only the index of the tree under review. Commit
  the copy in the worktree, then the step in commits of its own. Once the
  review's fixes are in and the reviewed change is committed, bring over the
  step's commits with `git cherry-pick -n`, never the copy's, which can undo a
  fix without a conflict, and review the step like any other change. Wait
  instead when the next step needs the review's outcome, when the change is a
  migration or touches locking or access control, or when a review in the
  series found a design problem.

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
