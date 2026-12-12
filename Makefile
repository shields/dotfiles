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

.PHONY: setup ci-tools build diff apply test test-zsh test-python test-linux lint lint-ts lint-python lint-shell fmt fmt-check run bench bench-startup

PRETTIER_SOURCES = .

# Shell scripts to lint and format with shellcheck and shfmt. zsh files
# (home/dot_zshrc, home/dot_zshenv, home/dot_zprofile,
# home/exact_dot_zsh.d/*.zsh, tests/*.zsh) and vendored files
# (home/dot_iTerm2/*) are excluded because neither tool supports zsh.
SHELL_SOURCES = \
	home/dot_bashrc \
	home/dot_bash_profile \
	home/dot_profile \
	home/dot_claude/executable_statusline.sh \
	provision.sh \
	provision/cli-tools.sh \
	provision/linux-system.sh \
	provision/macos.sh \
	provision/modules.sh \
	tools/create_nerd_andale_mono.sh \
	tools/create_nerd_commit_mono.sh \
	tools/install_ci_tools.sh \
	tools/stage_tree.sh \
	home/bin/executable_$$ \
	home/bin/executable_docker-prune \
	home/bin/executable_ghfork \
	home/bin/executable_git-add-upstream \
	home/bin/executable_pager \
	home/bin/executable_review-with \
	home/bin/executable_ssh-keygen-keychain \
	home/bin/executable_zpl-print

build:
	bun run tsc --noEmit

# A CI runner has no ~/.npmrc, which is what sets ignore-scripts elsewhere.
setup:
	bun install --frozen-lockfile --ignore-scripts
	uv sync --locked

ci-tools:
	tools/install_ci_tools.sh

diff:
	chezmoi --source "$(CURDIR)" diff

apply:
	chezmoi --source "$(CURDIR)" --less-interactive --error-on-conflict apply

test: test-zsh test-python

test-zsh:
	zsh tests/test_gcl.zsh
	zsh tests/test_git_add_upstream.zsh
	zsh tests/test_ghfork.zsh
	zsh tests/test_wt.zsh

test-python:
	uv run pytest

MODULES ?= dev
LINUX_IMAGE ?= dotfiles-linux-test

# The Codex tests start Codex's bubblewrap sandbox. It needs these system calls,
# which Docker's default seccomp profile allows only with CAP_SYS_ADMIN, or for
# pivot_root not at all, and an unmasked /proc to mount its own.
test-linux:
	@set -eu; \
	stage=$$(mktemp -d "$${TMPDIR:-/tmp}/dotfiles-test-linux.XXXXXX"); \
	trap 'rm -rf "$$stage"' EXIT; \
	trap 'exit 1' HUP INT TERM; \
	tools/stage_tree.sh "$$stage/tree"; \
	jq '.syscalls += [{"names": ["clone", "mount", "pivot_root", "umount2", "unshare"], "action": "SCMP_ACT_ALLOW"}]' \
	    tools/moby-seccomp-default.json >"$$stage/seccomp.json"; \
	docker build --build-arg "MODULES=$(MODULES)" -t "$(LINUX_IMAGE)" -f tools/linux-test.Dockerfile "$$stage/tree"; \
	docker run --rm --security-opt "seccomp=$$stage/seccomp.json" --security-opt systempaths=unconfined \
	    --env DOTFILES_FAIL_ON_SKIP=1 "$(LINUX_IMAGE)" zsh -c 'bun install --frozen-lockfile && make actions-lock-install test lint'

lint: actions-lock-verify-local fmt-check lint-ts lint-python lint-shell

lint-ts:
	bun run eslint .

lint-python:
	uv run ruff check
	uv run ty check
	basedpyright

lint-shell:
	shellcheck --exclude=SC1091 $(SHELL_SOURCES)

fmt-check:
	bun run prettier --check $(PRETTIER_SOURCES)
	uv run ruff format --check
	shfmt -i 4 -d $(SHELL_SOURCES)

fmt:
	bun run prettier --write $(PRETTIER_SOURCES)
	uv run ruff format
	shfmt -i 4 -w $(SHELL_SOURCES)

run:
	bun run tools/color-palette.ts

bench:
	zsh tools/bench_wt.zsh

bench-startup:
	zsh tools/bench_startup.zsh -p

.PHONY: actions-lock-install actions-lock actions-lock-verify-local actions-lock-verify

actions-lock-install:
	gh extension install github/gh-actions-lock --pin v0.5.1 --force

actions-lock:
	gh actions-lock --no-interactive

actions-lock-verify-local:
	gh actions-lock --verify-local

actions-lock-verify:
	gh actions-lock --verify
