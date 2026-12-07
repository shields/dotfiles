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

- After a code change, run `/code-review --fix` once before committing (not
  for merges, rebases, cherry-picks or conflict resolution, report-only or
  analysis work, or work you do as a subagent unless your brief asks): `max`
  only for diffs that change authentication/authorization, cryptography or
  secret handling, locking or other concurrency primitives, or database
  schemas/migrations (not code that merely reads or writes data); `xhigh` for
  other changes to logic or behavior; `high` for small or mechanical ones
  (constants, renames, test-only or documentation edits). After applying its
  fixes or any later small change, look over just what changed yourself; don't
  run `/code-review` again for the same commit, except as the experiment below
  requires.
- Until 2026-12-31, for a review-level experiment: when a diff qualifies for
  `max`, first run `/code-review xhigh` without `--fix` and leave its findings
  alone until the `max` review has finished, so that both review the same
  code; then run `/code-review max --fix` as usual, and afterwards fix the
  `xhigh` findings that `max` missed, as `--fix` would have. Run the pair once,
  on the final diff, not while the design is still changing.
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
