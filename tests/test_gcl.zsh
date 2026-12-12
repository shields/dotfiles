#!/bin/zsh
set -euo pipefail

# Copyright © 2026 Michael Shields
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

# Hermetic: git clone and gh are mocked so the suite never touches the network.

MOCKBIN="$(mktemp -d)"
REAL_GIT="$(command -v git)"
export REAL_GIT
export GCL_CLONE_ARGS="$MOCKBIN/clone-args"

# Mock git: intercept `clone` (succeed by making a real local repo, or fail for
# a *does-not-exist* URL), and pass every other subcommand through to real git
# so git-add-upstream's rev-parse/remote calls still work.
cat > "$MOCKBIN/git" <<'MOCK'
#!/bin/bash
if [[ "$1" == "clone" ]]; then
    printf '%s\0' "$@" > "$GCL_CLONE_ARGS"
    url="${@: -2:1}"
    target="${@: -1}"
    case "$url" in
        *does-not-exist*)
            echo "fatal: repository '$url' not found" >&2
            exit 128
            ;;
    esac
    mkdir -p "$target" || exit 1
    "$REAL_GIT" -C "$target" init -q
    "$REAL_GIT" -C "$target" remote add origin "$url"
    exit 0
fi
exec "$REAL_GIT" "$@"
MOCK
chmod +x "$MOCKBIN/git"

# Mock gh: git-add-upstream calls `gh repo view <nwo> --json parent --jq ...`.
# Emit nothing (no parent) so the clone is treated as a non-fork and no upstream
# is added — keeping the test off the network.
cat > "$MOCKBIN/gh" <<'MOCK'
#!/bin/bash
exit 0
MOCK
chmod +x "$MOCKBIN/gh"

# gcl runs git-add-upstream from PATH, under the name chezmoi installs it as.
ln -s "${0:A:h}/../home/bin/executable_git-add-upstream" "$MOCKBIN/git-add-upstream"

PATH="$MOCKBIN:$PATH"
source "${0:A:h}/../home/exact_dot_zsh.d/gcl.zsh"

GCL_ROOT="$(mktemp -d)"
export GCL_ROOT
trap 'rm -rf "$GCL_ROOT" "$MOCKBIN"' EXIT

pass=0
fail=0

assert_eq() {
    local desc="$1" expected="$2" actual="$3"
    if [[ "$expected" == "$actual" ]]; then
        echo "PASS: $desc"
        (( ++pass ))
    else
        echo "FAIL: $desc (expected=$expected actual=$actual)"
        (( ++fail ))
    fi
}

# --- no args ---
out="$(gcl 2>&1)" && rc=$? || rc=$?
assert_eq "no args returns 1" 1 "$rc"

out="$(gcl '' --depth 1 2>&1)" && rc=$? || rc=$?
assert_eq "empty url with options returns 1" 1 "$rc"

# --- bad format ---
out="$(gcl foo 2>&1)" && rc=$? || rc=$?
assert_eq "bad format returns 1" 1 "$rc"

# --- nonexistent repo ---
out="$(gcl github.com/shields/does-not-exist --depth 1 2>&1)" && rc=$? || rc=$?
assert_eq "nonexistent repo returns nonzero" 1 "$([[ $rc -ne 0 ]] && echo 1 || echo 0)"
assert_eq "nonexistent repo creates no dir" 0 "$(ls "$GCL_ROOT" 2>/dev/null | wc -l | tr -d ' ')"
assert_eq "failed clone leaves GCL_ROOT intact" 1 "$([[ -d $GCL_ROOT ]] && echo 1 || echo 0)"

# --- clone with 2-component url (host/repo) ---
out="$(gcl https://go.googlesource.com/net 2>&1)" && rc=$? || rc=$?
assert_eq "2-component url clones successfully" 0 "$rc"
assert_eq "2-component url creates .git dir" 1 "$([[ -d $GCL_ROOT/go.googlesource.com/net/.git ]] && echo 1 || echo 0)"

out="$(gcl go.googlesource.com/net)"
assert_eq "bare host/repo reuses the checkout" "gcl: already cloned at $GCL_ROOT/go.googlesource.com/net" "$out"

out="$(gcl https://forge/net >/dev/null && pwd)"
assert_eq "explicit URL accepts a single-label host" "$GCL_ROOT/forge/net" "$out"

# --- clone with bare host/owner/repo ---
out="$(gcl github.com/octocat/Hello-World 2>&1)" && rc=$? || rc=$?
assert_eq "bare url clones successfully" 0 "$rc"
assert_eq "bare url creates .git dir" 1 "$([[ -d $GCL_ROOT/github.com/octocat/Hello-World/.git ]] && echo 1 || echo 0)"

out="$(gcl octocat/options.git/ --depth 1 --single-branch --branch=feature/test --config 'remote.origin.fetch=+refs/heads/*:refs/remotes/origin/*' --config 'core.sshCommand=ssh -v' 2>&1)" && rc=$? || rc=$?
assert_eq "url with clone options clones successfully" 0 "$rc"
assert_eq "url with clone options creates .git dir" 1 "$([[ -d $GCL_ROOT/github.com/octocat/options/.git ]] && echo 1 || echo 0)"
cmp <(printf '%s\0' clone --depth 1 --single-branch --branch=feature/test --config 'remote.origin.fetch=+refs/heads/*:refs/remotes/origin/*' --config 'core.sshCommand=ssh -v' https://github.com/octocat/options.git "$GCL_ROOT/github.com/octocat/options") "$GCL_CLONE_ARGS" && rc=$? || rc=$?
assert_eq "clone options are forwarded unchanged" 0 "$rc"

out="$(gcl octocat/Hello-World >/dev/null && pwd)"
assert_eq "owner/repo enters the GitHub checkout" "$GCL_ROOT/github.com/octocat/Hello-World" "$out"

# --- already cloned (https:// url) ---
out="$(gcl https://github.com/octocat/Hello-World 2>&1)" && rc=$? || rc=$?
assert_eq "https url returns 0 (already cloned)" 0 "$rc"
assert_eq "https url prints already cloned" 1 "$([[ "$out" == *"already cloned"* ]] && echo 1 || echo 0)"

# --- already cloned (with .git suffix) ---
out="$(gcl https://github.com/octocat/Hello-World.git 2>&1)" && rc=$? || rc=$?
assert_eq "url with .git returns 0 (already cloned)" 0 "$rc"
assert_eq "url with .git prints already cloned" 1 "$([[ "$out" == *"already cloned"* ]] && echo 1 || echo 0)"

echo ""
echo "Results: $pass passed, $fail failed"
[[ $fail -eq 0 ]]
