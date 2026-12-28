---
name: bughunt
description: Sweep a codebase for bugs with parallel agents and fix them — security first, then correctness, then stale docs, dead code and simplifications — landing each reviewed fix as its own commit on the current branch, and surfacing design or behavior changes to the user instead of applying them. Trigger when the user asks to hunt, sweep, or audit a codebase for bugs, or runs /bughunt.
---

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

# /bughunt — parallel bug hunt, fix, and integrate

Sweep the codebase (or the area named in `$ARGUMENTS`) for bugs, fix them in parallel
worktrees, review and commit each fix, then cherry-pick every fix back onto the original
branch and test the combined result. Runs autonomously end to end — **no approval gate once it starts** (it only needs a
clean working tree to begin; see Preconditions). The only things that pause for the user
mid-run are **design/behavior changes** and **anything genuinely unclear**; those land in
the final report, never applied silently.

`$ARGUMENTS` (optional) narrows or directs the hunt:

- paths/globs → restrict the sweep to them (`/bughunt src/api crypto/`)
- a theme → still sweep, but every agent emphasizes it (`/bughunt concurrency & error handling`)
- empty → sweep the entire repo

## Priorities — give these to every agent, in order

1. **Security** — injection, authz/authn, secret handling, unsafe deserialization, path traversal / SSRF, memory safety.
2. **Correctness** — logic errors, wrong edge cases, races, resource leaks, data loss, off-by-one, swallowed/mishandled errors.
3. **Everything else** — wrong or stale docs & comments, dead code, and **simplifications** (prefer the simpler equivalent; deleting code is a valid fix).

Fix clear bugs and safe simplifications **in place**. Do **not** make design, API, or
behavior changes, and do not touch anything ambiguous — **surface those instead**.

## Preconditions (check first)

- Record the starting branch: `git branch --show-current` (this is the **original branch** you cherry-pick back onto; the main working tree stays on it the whole time).
- Require a **clean working tree** to start. If `git status --porcelain` is non-empty, stop and tell the user to commit or stash first — this is a safety precondition (a dirty base would entangle their uncommitted work in the final cherry-picks and test), not an approval gate.
- Generate a **unique run prefix** so this run's branches can't collide with another run's: run `date +%Y%m%d-%H%M%S` and form the prefix `bughunt-<that-timestamp>` (e.g. `bughunt-20260530-153045`). Pass it into the workflow (Step 1) and reuse it for cleanup (Step 5).

## Step 1 — Fan out the hunt (Workflow tool)

Run the script below **inline** via the Workflow tool (`script: …`), passing
`args: { direction: <$ARGUMENTS, verbatim>, prefix: <the unique run prefix from Preconditions> }`.
It scouts the repo into disjoint slices and runs one worktree-isolated agent per slice:
find → fix → `/code-review <level> --fix` → `git commit`. It returns the per-slice branches (all
under your unique prefix) plus everything surfaced (cross-cutting bugs, design changes,
unclear items).

```js
export const meta = {
  name: "bughunt",
  description:
    "Partition a codebase and fan out worktree-isolated agents to find, fix, review, and commit bugs",
  phases: [
    { title: "Scout", detail: "partition the repo into disjoint slices" },
    {
      title: "Hunt",
      detail:
        "one worktree agent per slice: find -> fix -> /code-review <level> --fix -> git commit",
    },
  ],
};

const PLAN = {
  type: "object",
  required: ["slices"],
  properties: {
    slices: {
      type: "array",
      items: {
        type: "object",
        required: ["id", "paths", "focus"],
        properties: {
          id: { type: "string", description: "short unique kebab slug" },
          paths: {
            type: "array",
            items: { type: "string" },
            description: "disjoint file/dir globs this slice owns",
          },
          focus: {
            type: "string",
            description: "what to pay special attention to here",
          },
        },
      },
    },
  },
};

const SLICE = {
  type: "object",
  required: ["id", "fixes", "crossCutting", "designChanges", "unclear"],
  properties: {
    id: { type: "string" },
    branch: {
      type: "string",
      description: "branch the commits landed on, empty if no commit",
    },
    headSha: {
      type: "string",
      description: "HEAD after committing, empty if no commit",
    },
    fixes: {
      type: "array",
      items: {
        type: "object",
        required: ["severity", "file", "summary"],
        properties: {
          severity: {
            type: "string",
            enum: ["security", "correctness", "other"],
          },
          file: { type: "string" },
          summary: { type: "string" },
        },
      },
    },
    crossCutting: {
      type: "array",
      description:
        "bugs whose fix reaches outside this slice — described, not fixed",
      items: {
        type: "object",
        required: ["severity", "summary"],
        properties: {
          severity: {
            type: "string",
            enum: ["security", "correctness", "other"],
          },
          area: { type: "string", description: "files/modules it spans" },
          summary: { type: "string" },
          suggestedFix: { type: "string" },
        },
      },
    },
    designChanges: {
      type: "array",
      items: { type: "string" },
      description: "changes needing a human decision — described, not applied",
    },
    unclear: { type: "array", items: { type: "string" } },
  },
};

function huntPrompt(s, direction, prefix) {
  return [
    `You are hunting bugs in one slice of a codebase, working inside your own git worktree. Slice "${s.id}".`,
    `Owned paths: ${JSON.stringify(s.paths)}. Edit only files within them — other agents own the rest.`,
    `Every slice's commits are cherry-picked onto one branch afterwards, so an edit outside your paths would collide with theirs.`,
    `Focus: ${s.focus}.` + (direction ? ` User direction: ${direction}.` : ""),
    ``,
    `**Priorities, in order:** (1) security, (2) correctness, (3) everything else — including wrong/stale docs & comments, dead code, and simplifications. Prefer the simpler equivalent; deleting code is a valid fix.`,
    ``,
    `**Steps:**`,
    `1. Read your slice's files and find real bugs. Be skeptical: skip nitpicks and false positives, only fix what you can justify.`,
    `2. Create your branch: run "git switch -c ${prefix}/${s.id}"; if that name already exists (git exits 128), use a unique variant like "${prefix}/${s.id}-$RANDOM". Fix the clear bugs and safe simplifications in place, within your owned paths only.`,
    `3. Review your own diff before committing: invoke "/code-review <level> --fix" to apply its findings, with level "max" (run "review-with opus max --fix" as a background shell command in place of the skill, and wait for it to finish; if it exits 3, invoke the skill after all) only if a substantial part of the diff changes code that parses, validates, authorizes, renders or executes input from a party that could attack (a guest VM, a network peer, a webhook or message payload, an uploaded file), or code that implements authentication, cryptography or secret handling, "xhigh" for other changes to logic or behavior, including access-control policy, locking and concurrency, database schemas and migrations, logic over data already validated and stored, configuration that wires an existing secret or key (CI workflows, deploy scripts, key lists, firewall rules), and a later commit that fixes what /code-review found in an earlier one, even in code that would otherwise get "max" (run "review-with fable xhigh --fix" the same way), and "high" for small or mechanical ones. If you cannot invoke that skill from here, instead re-read your full diff critically for security, correctness, and over-complication, and fix what you find.`,
    `4. Stage the fix and commit with "git commit" from your worktree root (run "git rev-parse --show-toplevel"), with a clear commit message. Respect the repository's commit hooks. Several focused commits are fine.`,
    `5. After committing, set branch to the actual branch name you used and headSha to "git rev-parse HEAD".`,
    ``,
    `**Surface these instead of fixing them yourself:**`,
    `- A bug whose fix reaches outside your owned paths -> crossCutting (area + suggestedFix). The parent will coordinate it.`,
    `- Anything needing a design / API / behavior decision -> designChanges (described, not applied).`,
    `- Anything genuinely unclear -> unclear.`,
    ``,
    `If nothing is worth fixing, make no commit, leave branch empty, and return empty fixes. Return the structured SLICE output.`,
  ].join("\n");
}

const direction =
  typeof args === "string"
    ? args.trim()
    : args && typeof args.direction === "string"
      ? args.direction.trim()
      : "";
const rawPrefix =
  args && typeof args === "object" && typeof args.prefix === "string"
    ? args.prefix.trim()
    : "";
const prefix = /^[\w.\/-]+$/.test(rawPrefix)
  ? rawPrefix.replace(/\/+$/, "")
  : "bughunt";

phase("Scout");
const plan = await agent(
  `Inventory this git repo and partition it into disjoint slices for a parallel bug hunt.` +
    (direction
      ? ` Direction from the user: "${direction}". If it names paths/globs, restrict the sweep to them; if it names a theme, still cover the repo but record the theme in every slice's focus.`
      : ` Sweep the entire repo.`) +
    ` Group by coherent module/subsystem, balance slices by rough size, and keep the path sets disjoint at the file level so two worktree agents never edit the same file. Assign shared aggregator files that several areas might touch — package manifests (go.mod, package.json, pyproject.toml), lockfiles, barrel/index files, __init__.py, generated registries — to exactly one slice, or leave them out of every slice and note them for the parent. Aim for 3-10 slices (fewer for a small repo; scale up with budget). Skip vendored and generated files and anything in .gitignore. Return the plan.`,
  { label: "scout", phase: "Scout", schema: PLAN },
);

log(
  `Hunting ${plan.slices.length} slice(s)` +
    (direction ? ` — direction: ${direction}` : ""),
);

phase("Hunt");
const results = (
  await parallel(
    plan.slices.map(
      (s) => () =>
        agent(huntPrompt(s, direction, prefix), {
          label: `hunt:${s.id}`,
          phase: "Hunt",
          isolation: "worktree",
          schema: SLICE,
        }),
    ),
  )
).filter(Boolean);

return {
  direction,
  prefix,
  results,
  branches: results
    .filter((r) => r.branch)
    .map((r) => ({ id: r.id, branch: r.branch, headSha: r.headSha })),
  crossCutting: results.flatMap((r) => r.crossCutting || []),
  designChanges: results.flatMap((r) =>
    (r.designChanges || []).map((d) => ({ id: r.id, change: d })),
  ),
  unclear: results.flatMap((r) =>
    (r.unclear || []).map((u) => ({ id: r.id, item: u })),
  ),
};
```

## Step 2 — Cherry-pick the reviewed commits (no review needed)

Each run-prefixed (`<prefix>/*`) branch was already reviewed, so replaying its commits needs no
further review. Cherry-pick the commits from every `branches[].branch` onto the original branch in
a deliberate order — shared or foundational slices first, then dependents (otherwise smallest
first) — so each fix lands as its own **distinct commit** (no merge bubbles). Make sure you're on
the original branch first (`git switch <original-branch>`):

```sh
git cherry-pick -x <original-branch>..<branch>   # replays that slice's commits in order; -x records the source SHA. Repeat per branch.
```

Each slice branched from the same starting commit, so `<original-branch>..<branch>` always resolves
to exactly that slice's commits even as the original branch advances with earlier slices' picks.
`-x` appends a "(cherry picked from commit …)" line so provenance survives the new SHAs.

Skip slices that produced no branch (nothing was committed). Disjoint file ownership means
cherry-picks should usually apply cleanly; if one conflicts, resolve it minimally and `git
cherry-pick --continue`, or — if the resolution is non-obvious — `git cherry-pick --abort` and
surface it in the report instead of guessing.

## Step 3 — Coordinate cross-cutting bugs (parent)

On the integrated tree, work `crossCutting` (deduped, **security → correctness → other**). These
are the "larger bugs" the parent owns. For each that is a genuine **bug**, fix it (spawn a
focused Agent for big ones), then `/code-review <level> --fix` and `git commit` — this is new
code, so it does get reviewed. Anything that is really a **design/behavior change** or is
unclear goes to the surfaced list instead; do not apply it.

## Step 4 — Test the whole stack, fix-forward on failure

Run the project's full check once, over the integrated result. Detect the command from the
repo: CLAUDE.md "Commands" section first, then a `Makefile` (`make build && make lint && make
test`), then `package.json` scripts, then language defaults (`cargo test`, `go test ./...`,
`uv run pytest`, etc.).

If it **fails**, fix-forward: dispatch fixer Agent(s) to repair the breakage (they may edit
anywhere; each runs `/code-review <level> --fix` + `git commit`), then re-run the full check. Repeat up to
**3 rounds**. If it still fails, stop and report the failing output — do not keep grinding.

## Step 5 — Clean up and report

Once the cherry-picks and tests are done, clean up so reruns start fresh: remove the worktrees the
hunt created (`git worktree list` shows them checked out under your run prefix `<prefix>/*`;
`git worktree remove` each), then delete this run's branches. Cherry-pick gave the commits new
SHAs, so `git branch -d` won't recognize them as merged — before force-deleting, confirm each
branch's work actually landed with `git cherry <original-branch> <branch>`: every line prefixed `-`
means an equivalent commit is already on the original branch; a `+` line means one is missing, so
investigate that branch instead of deleting it. When it's clean, `git branch -D <branch>` for each
`branches[].branch` (they all share your `<prefix>/` namespace). Scoping cleanup to your run prefix
leaves other runs' branches untouched.

Then tell the user, concisely:

- **Fixes applied**, grouped by severity (security / correctness / other) and by slice.
- **Cross-cutting** fixes the parent made.
- **Design / behavior changes needing your decision** (from agents + coordination) — described, not applied.
- **Unclear** items.
- **Final test result** and how many fix-forward rounds were used.
- The commits now on the original branch.

## Gotchas (the non-obvious bits)

- **Worktree isolation is mandatory.** `isolation: 'worktree'` is what lets slices edit files in parallel without clobbering each other; disjoint slice paths are a second safety layer. Don't drop it.
- **Branches outlive worktrees.** Worktrees share one `.git`, so a run-prefixed (`<prefix>/*`) branch is visible to the main tree whether or not its worktree still exists — you can even cherry-pick from a branch that's still checked out in a worktree. Reference it by the branch name the agent returned (it disambiguates on collision); fall back to `headSha`.
- **Cherry-pick rewrites SHAs.** The commits that land on the original branch are new commits, not the slice branches' originals — so the recorded `headSha` is provenance only (that's why Step 2 uses `-x`), and Step 5 must clean up with `git branch -D`, not `-d` (the ancestor-based "is it merged?" check no longer recognizes them).
- **No per-slice full test — only the final stack test.** Slices may individually break the build; that is expected and is what Step 4's fix-forward catches.
- **Agents fix, they don't redesign.** Bugs + safe simplifications + doc fixes only. Design/behavior changes and unclear items are surfaced, never applied.
- **Only new code gets reviewed at the end.** The cherry-picks (Step 2) replay already-reviewed commits, so they need no review; the cross-cutting (Step 3) and fix-forward (Step 4) changes are new, so they go through `/code-review <level> --fix` + `git commit`.
- **Always pass the review level.** Choose it for every review by the rule in the hunt prompt's step 3; a bare `/code-review` reuses the last level typed. `max` starts many reviewer agents and costs far more than `xhigh`, so it is only for the sensitive change types that rule lists. At `max` and `xhigh` the command is `review-with`, as in that step.
