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

# provision.sh changes the machine it runs on, so it is never executed here.
# Its structure is checked from the text, and the copy step's `git ls-files`
# and `tar` run against the repository and a scratch repository: they only
# read. The ~/.claude.json update runs too, against a scratch home.

import json
import os
import plistlib
import re
import runpy
import shlex
import shutil
import stat
import subprocess
from dataclasses import dataclass
from pathlib import Path
from typing import TypedDict, cast

import pytest

REPO = Path(__file__).resolve().parents[1]
PROVISION = REPO / "provision.sh"
MACOS = REPO / "provision" / "macos.sh"
SCRIPTS = (
    PROVISION,
    MACOS,
    REPO / "provision" / "modules.sh",
    REPO / "provision" / "cli-tools.sh",
    REPO / "provision" / "linux-system.sh",
)
SCRIPT_IDS = [script.name for script in SCRIPTS]
TEXT = PROVISION.read_text()
LINES = TEXT.splitlines()

MACOS_GUARD = "if [[ $os == macos ]]; then"
LINUX_GUARD = "if [[ $os == linux ]]; then"
MACOS_FUNCTIONS = (
    "macos_emudhra_workaround",
    "macos_preflight",
    "macos_xcode",
    "macos_login_shell",
    "macos_claude_model_pricing",
    "macos_defaults",
    "macos_emacs_app",
    "macos_finish",
)
MACOS_ONLY_COMMANDS = (
    "softwareupdate",
    "arch",
    "defaults",
    "dscl",
    "osascript",
    "killall",
    "desktoppr",
    "xcrun",
    "xcodebuild",
    "xcode-select",
    "systemsetup",
    "launchctl",
    "cupertino",
    "profiles",
)

# Paths that are tracked or planned and must not reach a Linux home.
LINUX_EXCLUDES = (
    ".CFUserTextEncoding",
    ".iTerm2/com.googlecode.iterm2.plist",
    ".config/karabiner",
)
REPO_ONLY = (
    ".editorconfig",
    ".gitignore",
    ".prettierignore",
    ".ruff.toml",
    ".codex/README.md",
    ".codex/instructions.md",
    ".emacs.d/AGENTS.md",
    ".emacs.d/provision.el",
)
TY_LSP = (
    ".claude/skills/ty-lsp/.claude-plugin/plugin.json",
    ".claude/skills/ty-lsp/.lsp.json",
)
DEPENDENCY_GUARD = ".claude/hooks/dependency_guard.py"
RETIRED = (*TY_LSP, DEPENDENCY_GUARD)
MANAGED = {
    ".agents/AGENTS.md",
    ".agents/skills/bughunt/SKILL.md",
    ".agents/skills/deep-search/SKILL.md",
    ".agents/skills/deep-search/references/known-item.md",
    ".agents/skills/deep-search/references/lost-page.md",
    ".agents/skills/deep-search/references/provenance.md",
    ".agents/skills/deep-search/references/synthesis.md",
    ".agents/skills/transcribe/SKILL.md",
    ".bash_profile",
    ".bashrc",
    ".claude/CLAUDE.md",
    ".claude/statusline.sh",
    ".codex/AGENTS.md",
    ".codex/hooks.json",
    ".codex/hooks/git_guard.py",
    ".codex/rules/no-push.rules",
    ".codex/rules/protect-repositories.rules",
    ".config/alacritty/alacritty.toml",
    ".config/bat/config",
    ".config/emacs-plus/build.yml",
    ".config/ghostty/config",
    ".config/git/ignore",
    ".config/herdr-app/settings.json",
    ".config/herdr-app/themes/shields.json",
    ".config/repomix/repomix.config.json",
    ".config/starship.toml",
    ".config/yt-dlp/config",
    ".emacs.d/early-init.el",
    ".emacs.d/init.el",
    ".emacs.d/lisp/init-ai.el",
    ".emacs.d/lisp/init-calc.el",
    ".emacs.d/lisp/init-calendar.el",
    ".emacs.d/lisp/init-compile.el",
    ".emacs.d/lisp/init-completion.el",
    ".emacs.d/lisp/init-core.el",
    ".emacs.d/lisp/init-debug.el",
    ".emacs.d/lisp/init-dired.el",
    ".emacs.d/lisp/init-display.el",
    ".emacs.d/lisp/init-doc.el",
    ".emacs.d/lisp/init-editing.el",
    ".emacs.d/lisp/init-eglot.el",
    ".emacs.d/lisp/init-extras.el",
    ".emacs.d/lisp/init-files.el",
    ".emacs.d/lisp/init-keybindings.el",
    ".emacs.d/lisp/init-magit.el",
    ".emacs.d/lisp/init-modeline.el",
    ".emacs.d/lisp/init-prog-modes.el",
    ".emacs.d/lisp/init-search.el",
    ".emacs.d/lisp/init-spell.el",
    ".emacs.d/lisp/init-terminal.el",
    ".emacs.d/lisp/init-text-modes.el",
    ".emacs.d/shields-theme.el",
    ".gitconfig",
    ".gnupg/gpg-agent.conf",
    ".iTerm2/shell_integration.zsh",
    ".inputrc",
    ".mailrc",
    ".npmrc",
    ".profile",
    ".ripgreprc",
    ".ssh/config",
    ".tmux.conf",
    ".vimrc",
    ".wgetrc",
    ".zprofile",
    ".zsh.d/eff_short_wordlist_2_0.NOTICE",
    ".zsh.d/eff_short_wordlist_2_0.txt",
    ".zsh.d/gcl.zsh",
    ".zsh.d/wt.zsh",
    ".zshenv",
    ".zshrc",
    "Library/Application Support/desktoppr/navy_blue.png",
    "Library/Fonts/CommitMonoShieldsNerdFont-Bold.otf",
    "Library/Fonts/CommitMonoShieldsNerdFont-BoldItalic.otf",
    "Library/Fonts/CommitMonoShieldsNerdFont-Italic.otf",
    "Library/Fonts/CommitMonoShieldsNerdFont-Regular.otf",
    "Library/Keyboard Layouts/Shields.keylayout",
    "Library/LaunchAgents/com.msrl.dotfiles.clean-downloads.plist",
    "Library/LaunchAgents/com.msrl.dotfiles.docker-prune.plist",
    "Library/LaunchAgents/com.msrl.dotfiles.ssh-add.plist",
    "Library/LaunchAgents/com.msrl.emacs.plist",
    "bin/$",
    "bin/chrome-tabs-to-markdown",
    "bin/clean_downloads.py",
    "bin/docker-prune",
    "bin/ghfork",
    "bin/git-add-upstream",
    "bin/pager",
    "bin/review-with",
    "bin/ssh-keygen-keychain",
    "bin/zpl-print",
}
MANAGED_SYMLINKS = {
    f".claude/skills/{skill}": f"../../.agents/skills/{skill}"
    for skill in ("bughunt", "deep-search", "transcribe")
}
# Files that home/'s templates include from the rest of the checkout.
INCLUDED = (".agents/AGENTS.md", ".claude/CLAUDE.md", ".codex/instructions.md")
MACOS_ONLY_MANAGED = {
    ".agents/skills/transcribe/SKILL.md",
    ".config/alacritty/alacritty.toml",
    ".config/emacs-plus/build.yml",
    ".config/ghostty/config",
    ".config/herdr-app/settings.json",
    ".config/herdr-app/themes/shields.json",
    ".gnupg/gpg-agent.conf",
    "Library/Application Support/desktoppr/navy_blue.png",
    "Library/Fonts/CommitMonoShieldsNerdFont-Bold.otf",
    "Library/Fonts/CommitMonoShieldsNerdFont-BoldItalic.otf",
    "Library/Fonts/CommitMonoShieldsNerdFont-Italic.otf",
    "Library/Fonts/CommitMonoShieldsNerdFont-Regular.otf",
    "Library/Keyboard Layouts/Shields.keylayout",
    "Library/LaunchAgents/com.msrl.dotfiles.clean-downloads.plist",
    "Library/LaunchAgents/com.msrl.dotfiles.docker-prune.plist",
    "Library/LaunchAgents/com.msrl.dotfiles.ssh-add.plist",
    "Library/LaunchAgents/com.msrl.emacs.plist",
    "bin/chrome-tabs-to-markdown",
    "bin/clean_downloads.py",
    "bin/ssh-keygen-keychain",
}
BASE_COPY_PATHS = [
    ".*",
    ":(exclude).github",
    ":(exclude).chezmoi*",
    *(f":(exclude){p}" for p in sorted(MANAGED | MANAGED_SYMLINKS.keys())),
]
COPY_PATHS = [*BASE_COPY_PATHS, *(f":(exclude){p}" for p in REPO_ONLY)]

COPY_COMMAND = (
    'git ls-files -z -- "${copy_paths[@]}"'
    " | tar --null -cf - -T - | "
    '(cd "$HOME" && tar xvf -)'
)

# The oldest bash provision.sh must run under is macOS's 3.2.
BASH_4_FEATURES = {
    "mapfile": r"\bmapfile\b",
    "readarray": r"\breadarray\b",
    "associative arrays": r"\b(declare|local|typeset)\s+-[a-zA-Z]*A\b",
    "case modification": r"\$\{[^}]*(,,|\^\^)[^}]*\}",
    "[[ -v": r"\[\[\s+-v\b",
    "&>>": r"&>>",
    "|&": r"\|&",
    "case fallthrough": r";;&|;&",
    "coproc": r"\bcoproc\b",
    "shopt features": r"shopt\s+-s\s+(globstar|lastpipe|inherit_errexit)",
    "wait -n": r"\bwait\s+-n\b",
}


def strip_quotes(line: str) -> str:
    return re.sub(r"\"[^\"]*\"|'[^']*'", '""', line)


def code_lines() -> list[tuple[int, str]]:
    return [
        (i, line)
        for i, line in enumerate(LINES)
        if line.strip() and not line.strip().startswith("#")
    ]


def indent_of(line: str) -> int:
    return len(line) - len(line.lstrip(" "))


def openers(index: int) -> list[str]:
    """The block-opening lines that enclose LINES[index], innermost first."""
    indent = indent_of(LINES[index])
    found: list[str] = []
    for line in reversed(LINES[:index]):
        stripped = line.strip()
        if not stripped or stripped.startswith("#"):
            continue
        if indent_of(line) < indent:
            found.append(stripped)
            indent = indent_of(line)
            if indent == 0:
                break
    return found


def find(pattern: str, start: int = 0) -> int:
    for i in range(start, len(LINES)):
        if re.search(pattern, LINES[i]):
            return i
    msg = f"no line matches {pattern!r} from line {start + 1}"
    raise AssertionError(msg)


def block(header_index: int) -> list[str]:
    """The lines of the if-block whose `if` line is LINES[header_index]."""
    indent = indent_of(LINES[header_index])
    body: list[str] = []
    for line in LINES[header_index + 1 :]:
        if line.strip() == "fi" and indent_of(line) == indent:
            return body
        body.append(line.strip())
    msg = "unterminated block"
    raise AssertionError(msg)


def array_items(text: str, opener: str) -> list[str]:
    start = text.index(opener) + len(opener)
    in_quote = False
    for i in range(start, len(text)):
        if text[i] == "'":
            in_quote = not in_quote
        elif text[i] == ")" and not in_quote:
            return shlex.split(text[start:i])
    msg = f"unterminated array after {opener!r}"
    raise AssertionError(msg)


def copy_pathspecs(os_name: str) -> list[str]:
    base = array_items(TEXT, "copy_paths=(")
    repo_only = array_items(TEXT, "repo_only_paths=(")
    base += [f":(exclude){p}" for p in repo_only]
    branch_start = TEXT.index(f"\n{os_name})\n", TEXT.index("case $os in"))
    branch = TEXT[branch_start : TEXT.index("\n    ;;", branch_start)]
    return [*base, *array_items(branch, "copy_paths+=(")]


def git_ls_files(
    repo: Path, pathspecs: list[str], env: dict[str, str] | None = None
) -> list[str]:
    if env is None:
        # A git hook exports GIT_DIR and GIT_INDEX_FILE, which would make this
        # list the files of the commit that is being made, not those of repo.
        env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
    result = subprocess.run(
        ["git", "ls-files", "-z", "--", *pathspecs],
        cwd=repo,
        env=env,
        capture_output=True,
        timeout=30,
        check=True,
    )
    return [name for name in result.stdout.decode().split("\0") if name]


def selected(path: str, os_name: str) -> bool:
    """Which tracked paths each OS copies, written independently of the pathspecs."""
    if path == ".github" or path.startswith(".github/"):
        return False
    if path.startswith(".chezmoi") or path in MANAGED | MANAGED_SYMLINKS.keys():
        return False
    if path in REPO_ONLY:
        return False
    if os_name == "macos":
        return path.startswith((".", "Library/"))
    if not path.startswith("."):
        return False
    excluded = path in {
        ".CFUserTextEncoding",
        ".iTerm2/com.googlecode.iterm2.plist",
    } or path.startswith(".config/karabiner/")
    return not excluded


@pytest.mark.parametrize("script", SCRIPTS, ids=SCRIPT_IDS)
def test_scripts_parse_under_the_oldest_bash(script: Path) -> None:
    result = subprocess.run(
        ["/bin/bash", "-n", str(script)],
        capture_output=True,
        text=True,
        timeout=15,
        check=False,
    )
    assert result.returncode == 0, result.stderr


@pytest.mark.parametrize("script", SCRIPTS, ids=SCRIPT_IDS)
def test_scripts_avoid_bash_4_features(script: Path) -> None:
    text = "\n".join(
        line for line in script.read_text().splitlines() if not line.startswith("#")
    )
    found = [
        name for name, pattern in BASH_4_FEATURES.items() if re.search(pattern, text)
    ]
    assert found == []


@pytest.mark.parametrize("script", SCRIPTS, ids=SCRIPT_IDS)
def test_only_the_nonempty_copy_array_is_expanded_whole(script: Path) -> None:
    # bash 3.2 treats an empty array as unset under `set -u`.
    text = script.read_text()
    names = {match[1] for match in re.finditer(r"\$\{(\w+)\[@\]\}", text)}
    assert names <= {"copy_paths", "repo_only_paths", "retired_paths"}
    for name in names:
        assert array_items(text, f"{name}=("), name


def test_header_finds_the_checkout_and_the_user_once() -> None:
    header = [line for _, line in code_lines()][:6]
    assert header[:3] == [
        "set -euo pipefail",
        "unset CDPATH",
        'cd "$(dirname "$0")"',
    ]
    assert header[3] == "dotfiles_root=$PWD"
    assert header[4] == "user=$(id -un)"
    assert "$USER" not in TEXT
    assert "BASH_SOURCE" not in TEXT


def test_os_is_detected_once_and_others_are_refused() -> None:
    assert len(re.findall(r"\buname -s\b", TEXT)) == 1
    detect = find(r"^uname_s=\$\(uname -s\)")
    assert LINES[detect + 2 : detect + 4] == [
        "Darwin) os=macos ;;",
        "Linux) os=linux ;;",
    ]
    refusal = (
        '    echo "provision.sh: unsupported OS $uname_s; '
        'only macOS and Linux are supported" >&2'
    )
    assert LINES[detect + 4 : detect + 8] == ["*)", refusal, "    exit 1", "    ;;"]


def test_linux_refuses_to_run_as_root() -> None:
    guard = find(r"os == linux && \$\(id -u\) -eq 0")
    assert "exit 1" in block(guard)


def test_macos_functions_are_defined_in_macos_sh() -> None:
    lines = MACOS.read_text().splitlines()
    assert lines[0] == "# shellcheck shell=bash"
    defined = [line[:-4] for line in lines if line.endswith("() {")]
    assert defined == list(MACOS_FUNCTIONS)
    toplevel = [
        line
        for line in lines
        if line and not line.startswith(("#", " ", "}")) and not line.endswith("() {")
    ]
    assert toplevel == []


def test_macos_functions_are_called_as_plain_statements_in_the_guard() -> None:
    for name in MACOS_FUNCTIONS:
        uses = [i for i, line in enumerate(LINES) if re.search(rf"\b{name}\b", line)]
        assert len(uses) == (2 if name == "macos_emudhra_workaround" else 1), name
        for use in uses:
            assert LINES[use].strip() == name
            assert openers(use)[:1] == [MACOS_GUARD]


def test_macos_functions_are_called_in_the_original_order() -> None:
    calls = [find(rf"^\s+{name}$") for name in MACOS_FUNCTIONS]
    assert calls == sorted(calls)
    (
        emudhra,
        preflight,
        xcode,
        login_shell,
        model_pricing,
        defaults,
        emacs_app,
        finish,
    ) = calls
    analytics = find(r"^brew analytics off")
    oh_my_zsh = find(r"Oh My Zsh installation")
    assert emudhra < find(r"^# Install Homebrew") < analytics
    assert analytics < preflight < oh_my_zsh < xcode
    assert find(r'^\s+"\$HOME/bin/docker-prune"$') < xcode
    assert login_shell == xcode + 1
    assert find(r"^\s+macos_emudhra_workaround$", emudhra + 1) == login_shell + 1
    assert model_pricing == login_shell + 2
    assert find(r"gcloud --quiet components update") < defaults
    emacs = find(r"^emacs --batch --script home/dot_emacs\.d/provision\.el$")
    assert defaults < emacs < emacs_app
    assert emacs_app < find(r"Bootstrap TLS trust")
    assert find(r"configure_codex\.py") < finish
    assert [line.strip() for line in LINES[finish + 1 :] if line.strip()] == ["fi"]


def test_macos_sh_is_only_sourced_on_macos() -> None:
    sourced = find(r"^\s+source provision/macos\.sh$")
    assert openers(sourced)[:1] == [MACOS_GUARD]


def test_macos_only_commands_stay_inside_the_macos_guard() -> None:
    word = "|".join(re.escape(c) for c in MACOS_ONLY_COMMANDS)
    lead = r"(?:^|[;&|(!]|\bthen|\bdo|\bif|\belif|\bwhile|\buntil)"
    command = re.compile(rf"{lead}\s*(?:sudo\s+(?:-\S+\s+)*)?({word})(?![\w-])")
    bare: list[str] = []
    for index, line in code_lines():
        match = command.search(strip_quotes(line.strip()))
        if match and MACOS_GUARD not in openers(index):
            bare.append(line.strip())
    assert bare == []


def test_macos_sh_holds_the_macos_only_commands() -> None:
    text = MACOS.read_text()
    for command in set(MACOS_ONLY_COMMANDS) - {"profiles"}:
        assert re.search(rf"\b{command}\b", text), command


def test_chezmoi_applies_after_its_package_is_installed() -> None:
    apply = find(r'^if ! chezmoi --source "\$dotfiles_root"')
    assert LINES[apply].endswith(" --less-interactive --error-on-conflict apply; then")
    assert not openers(apply)
    assert find(r"^brew update$") < find(r"^brew install chezmoi$") == apply - 1
    # npm reads ignore-scripts from the ~/.npmrc that chezmoi installs.
    assert apply < find(r"^cargo_crates=")
    assert apply < find(r"^brew bundle --force ")
    assert "git config --global user.email" not in TEXT
    assert "git config --global github.user" not in TEXT


def test_copy_uses_git_ls_files_through_tar() -> None:
    assert COPY_COMMAND in TEXT
    assert find(r"^if ! chezmoi ") < find(r"^git ls-files -z ")
    assert array_items(TEXT, "copy_paths=(") == BASE_COPY_PATHS
    assert array_items(TEXT, "repo_only_paths=(") == list(REPO_ONLY)
    assert array_items(TEXT, "retired_paths=(") == list(RETIRED)
    assert "tar cf - -T - bin Library" not in TEXT


def test_macos_copy_adds_library() -> None:
    assert copy_pathspecs("macos") == [*COPY_PATHS, "Library"]


def test_linux_copy_leaves_out_exactly_the_macos_only_files() -> None:
    assert copy_pathspecs("linux") == [
        *COPY_PATHS,
        *(f":(exclude){p}" for p in LINUX_EXCLUDES),
    ]


@pytest.mark.parametrize("os_name", ["macos", "linux"])
def test_copy_selects_the_expected_tracked_files(os_name: str) -> None:
    tracked = git_ls_files(REPO, [])
    expected = {path for path in tracked if selected(path, os_name)}
    actual = set(git_ls_files(REPO, copy_pathspecs(os_name)))
    assert actual == expected
    assert ".claude/settings.json" in actual


def test_linux_copy_has_no_macos_files_and_macos_copy_has_library() -> None:
    linux = git_ls_files(REPO, copy_pathspecs("linux"))
    macos = git_ls_files(REPO, copy_pathspecs("macos"))
    assert not any(path.startswith("Library/") for path in linux)
    assert any(path.startswith("Library/Preferences/") for path in macos)
    assert set(linux) <= set(macos)


SCRATCH_FILES = {
    ".chezmoiroot": "home\n",
    **dict.fromkeys(MANAGED, ""),
    "home/dot_gitconfig.tmpl": "",
    "home/dot_config/bat/config": "",
    ".zshrc": "",
    ".ruff.toml": "",
    ".codex/README.md": "",
    ".CFUserTextEncoding": "",
    ".iTerm2/com.googlecode.iterm2.plist": "",
    ".iTerm2/shell_integration.zsh": "",
    ".config/repomix/repomix.config.json": "",
    ".config/karabiner/karabiner.json": "",
    ".config/alacritty/alacritty.toml": "",
    ".config/emacs-plus/build.yml": "",
    ".gnupg/gpg-agent.conf": "",
    ".github/renovate.json5": "",
    ".github/workflows/ci.yml": "",
    ".agents/skills/bughunt/SKILL.md": "",
    ".agents/skills/transcribe/SKILL.md": "",
    ".claude/settings.json": "",
    ".scratch/$": "",
    "Library/Preferences/p.plist": "",
    "Library/Application Support/with space.txt": "",
    "README.md": "",
    "tools/stage.sh": "",
}


@pytest.fixture
def scratch_repo(tmp_path: Path) -> tuple[Path, dict[str, str]]:
    repo = tmp_path / "repo"
    for name, content in SCRATCH_FILES.items():
        path = repo / name
        path.parent.mkdir(parents=True, exist_ok=True)
        _ = path.write_text(content)
    skills = repo / ".claude" / "skills"
    skills.mkdir(parents=True, exist_ok=True)
    (skills / "bughunt").symlink_to("../../.agents/skills/bughunt")
    (skills / "transcribe").symlink_to("../../.agents/skills/transcribe")
    # Untracked files must never be copied.
    _ = (repo / "Library" / "scratch-untracked").write_text("")
    env = {
        "PATH": os.environ["PATH"],
        "HOME": str(tmp_path),
        "GIT_CONFIG_GLOBAL": os.devnull,
        "GIT_CONFIG_NOSYSTEM": "1",
    }
    git = shutil.which("git")
    assert git
    _ = subprocess.run([git, "init", "-q"], cwd=repo, env=env, check=True)
    tracked = [
        *SCRATCH_FILES,
        ".claude/skills/bughunt",
        ".claude/skills/transcribe",
    ]
    _ = subprocess.run([git, "add", "--", *tracked], cwd=repo, env=env, check=True)
    return repo, env


def test_scratch_repo_macos_copy_matches_the_independent_selection(
    scratch_repo: tuple[Path, dict[str, str]],
) -> None:
    repo, env = scratch_repo
    tracked = git_ls_files(repo, [], env)
    actual = set(git_ls_files(repo, copy_pathspecs("macos"), env))
    assert actual == {path for path in tracked if selected(path, "macos")}
    assert "Library/scratch-untracked" not in actual
    assert ".github/renovate.json5" not in actual
    assert {".scratch/$", "Library/Application Support/with space.txt"} <= actual
    assert ".config/karabiner/karabiner.json" in actual
    # iTerm2 loads its settings from ~/.iTerm2 where that is its custom folder.
    assert ".iTerm2/com.googlecode.iterm2.plist" in actual


def test_scratch_repo_linux_copy_drops_every_excluded_path(
    scratch_repo: tuple[Path, dict[str, str]],
) -> None:
    repo, env = scratch_repo
    actual = set(git_ls_files(repo, copy_pathspecs("linux"), env))
    assert actual == {
        ".claude/settings.json",
        ".scratch/$",
    }


def test_scratch_repo_tar_pipeline_carries_unusual_names(
    scratch_repo: tuple[Path, dict[str, str]],
) -> None:
    repo, env = scratch_repo
    names = subprocess.run(
        ["git", "ls-files", "-z", "--", *copy_pathspecs("macos")],
        cwd=repo,
        env=env,
        capture_output=True,
        timeout=30,
        check=True,
    ).stdout
    archive = subprocess.run(
        ["tar", "--null", "-cf", "-", "-T", "-"],
        cwd=repo,
        input=names,
        capture_output=True,
        timeout=30,
        check=True,
    ).stdout
    listing = subprocess.run(
        ["tar", "-tf", "-"],
        input=archive,
        capture_output=True,
        timeout=30,
        check=True,
    ).stdout.decode()
    members = {line for line in listing.splitlines() if not line.endswith("/")}
    assert members == set(git_ls_files(repo, copy_pathspecs("macos"), env))


def repo_only_env(home: Path) -> dict[str, str]:
    return {
        "PATH": os.environ["PATH"],
        "HOME": str(home),
        "GIT_CONFIG_GLOBAL": os.devnull,
        "GIT_CONFIG_NOSYSTEM": "1",
        "GIT_AUTHOR_NAME": "t",
        "GIT_AUTHOR_EMAIL": "t@example.com",
        "GIT_COMMITTER_NAME": "t",
        "GIT_COMMITTER_EMAIL": "t@example.com",
    }


def remove_repo_only_copies(repo: Path, env: dict[str, str]) -> None:
    arrays = r'"\$\{repo_only_paths\[@\]\}" "\$\{retired_paths\[@\]\}"'
    start = find(rf"^for stale_path in {arrays}; do$", find(r"^git ls-files -z "))
    end = find(r"^done$", start)
    script = "\n".join(
        [
            "set -euo pipefail",
            f"repo_only_paths=({' '.join(REPO_ONLY)})",
            f"retired_paths=({' '.join(RETIRED)})",
            *LINES[start : end + 1],
        ]
    )
    result = subprocess.run(
        ["/bin/bash", "-c", script],
        cwd=repo,
        env=env,
        capture_output=True,
        text=True,
        timeout=30,
        check=False,
    )
    assert result.returncode == 0, result.stderr


def test_repo_only_copies_are_removed_only_where_committed(tmp_path: Path) -> None:
    repo = tmp_path / "repo"
    home = tmp_path / "home"
    for directory in (repo / ".codex", repo / ".emacs.d", home / ".codex"):
        directory.mkdir(parents=True)
    env = repo_only_env(home)

    def git(*args: str) -> None:
        _ = subprocess.run(["git", *args], cwd=repo, env=env, check=True)

    def commit(name: str, content: str) -> None:
        _ = (repo / name).write_text(content)
        git("add", "--", name)
        git("commit", "-q", "-m", name)

    git("init", "-q")
    commit(".ruff.toml", "old\n")
    commit(".ruff.toml", "new\n")
    commit(".codex/README.md", "readme\n")
    commit(".gitignore", "ours\n")
    commit(".editorconfig", "linked\n")
    commit(".emacs.d/provision.el", "provision\n")
    git("checkout", "-q", "-b", "side")
    commit(".prettierignore", "side\n")
    git("checkout", "-q", "-")
    _ = (home / ".ruff.toml").write_text("old\n")
    _ = (home / ".codex/README.md").write_text("readme\n")
    _ = (home / ".prettierignore").write_text("side\n")
    _ = (home / ".gitignore").write_text("theirs\n")
    linked = tmp_path / "linked"
    _ = linked.write_text("linked\n")
    (home / ".editorconfig").symlink_to(linked)
    (home / ".emacs.d").symlink_to(repo / ".emacs.d")
    remove_repo_only_copies(repo, env)
    assert not (home / ".ruff.toml").exists()
    assert not (home / ".codex/README.md").exists()
    assert not (home / ".prettierignore").exists()
    assert (home / ".gitignore").read_text() == "theirs\n"
    assert (home / ".editorconfig").is_symlink()
    assert (repo / ".emacs.d/provision.el").exists()


def test_retired_copies_and_the_directories_they_leave_empty_are_removed(
    tmp_path: Path,
) -> None:
    repo = tmp_path / "repo"
    home = tmp_path / "home"
    skill = Path(".claude/skills/ty-lsp")
    for directory in (repo / skill / ".claude-plugin", home / skill / ".claude-plugin"):
        directory.mkdir(parents=True)
    (home / ".claude/skills/kept").mkdir()
    env = repo_only_env(home)
    for name in TY_LSP:
        _ = (repo / name).write_text(f"{name}\n")
        _ = (home / name).write_text(f"{name}\n")
    for args in (["init", "-q"], ["add", "--", *TY_LSP], ["commit", "-q", "-m", "a"]):
        _ = subprocess.run(["git", *args], cwd=repo, env=env, check=True)
    remove_repo_only_copies(repo, env)
    assert not (home / skill).exists()
    assert (home / ".claude/skills/kept").is_dir()


def test_a_retired_copy_the_user_changed_stays_with_its_directory(
    tmp_path: Path,
) -> None:
    repo = tmp_path / "repo"
    home = tmp_path / "home"
    plugin, lsp = TY_LSP
    for directory in (repo / plugin, home / plugin):
        directory.parent.mkdir(parents=True)
    env = repo_only_env(home)
    for name in TY_LSP:
        _ = (repo / name).write_text("committed\n")
    _ = (home / plugin).write_text("committed\n")
    _ = (home / lsp).write_text("changed\n")
    for args in (["init", "-q"], ["add", "--", *TY_LSP], ["commit", "-q", "-m", "a"]):
        _ = subprocess.run(["git", *args], cwd=repo, env=env, check=True)
    remove_repo_only_copies(repo, env)
    assert not (home / plugin).parent.exists()
    assert (home / lsp).read_text() == "changed\n"


def test_a_retired_copy_committed_only_as_a_chezmoi_source_is_removed(
    tmp_path: Path,
) -> None:
    repo = tmp_path / "repo"
    home = tmp_path / "home"
    _, lsp = TY_LSP
    source = "home/dot_claude/skills/ty-lsp/dot_lsp.json"
    (repo / source).parent.mkdir(parents=True)
    (home / lsp).parent.mkdir(parents=True)
    env = repo_only_env(home)
    _ = (repo / source).write_text("committed\n")
    _ = (home / lsp).write_text("committed\n")
    for args in (["init", "-q"], ["add", "--", source], ["commit", "-q", "-m", "a"]):
        _ = subprocess.run(["git", *args], cwd=repo, env=env, check=True)
    remove_repo_only_copies(repo, env)
    assert not (home / lsp).exists()


def test_the_retired_dependency_guard_and_its_empty_directory_are_removed(
    tmp_path: Path,
) -> None:
    repo = tmp_path / "repo"
    home = tmp_path / "home"
    source = "home/dot_claude/hooks/executable_dependency_guard.py"
    (repo / source).parent.mkdir(parents=True)
    (home / DEPENDENCY_GUARD).parent.mkdir(parents=True)
    env = repo_only_env(home)
    _ = (repo / source).write_text("committed\n")
    _ = (home / DEPENDENCY_GUARD).write_text("committed\n")
    _ = (home / ".claude/settings.json").write_text("{}\n")
    for args in (["init", "-q"], ["add", "--", source], ["commit", "-q", "-m", "a"]):
        _ = subprocess.run(["git", *args], cwd=repo, env=env, check=True)
    remove_repo_only_copies(repo, env)
    assert not (home / ".claude/hooks").exists()
    assert (home / ".claude/settings.json").exists()


def test_retired_copies_leave_a_home_that_held_nothing_else(tmp_path: Path) -> None:
    repo = tmp_path / "repo"
    home = tmp_path / "home"
    plugin, _ = TY_LSP
    for directory in (repo / plugin, home / plugin):
        directory.parent.mkdir(parents=True)
    env = repo_only_env(home)
    for name in TY_LSP:
        _ = (repo / name).write_text("committed\n")
        _ = (home / name).write_text("committed\n")
    for args in (["init", "-q"], ["add", "--", *TY_LSP], ["commit", "-q", "-m", "a"]):
        _ = subprocess.run(["git", *args], cwd=repo, env=env, check=True)
    remove_repo_only_copies(repo, env)
    assert home.is_dir()
    assert not list(home.iterdir())


def test_a_symlinked_directory_that_retired_copies_leave_empty_stays(
    tmp_path: Path,
) -> None:
    repo = tmp_path / "repo"
    home = tmp_path / "home"
    linked = tmp_path / "linked"
    skill = Path(".claude/skills/ty-lsp")
    for directory in (repo / skill / ".claude-plugin", linked / ".claude-plugin"):
        directory.mkdir(parents=True)
    (home / skill).parent.mkdir(parents=True)
    (home / skill).symlink_to(linked)
    env = repo_only_env(home)
    for name in TY_LSP:
        _ = (repo / name).write_text("committed\n")
        _ = (home / name).write_text("committed\n")
    for args in (["init", "-q"], ["add", "--", *TY_LSP], ["commit", "-q", "-m", "a"]):
        _ = subprocess.run(["git", *args], cwd=repo, env=env, check=True)
    remove_repo_only_copies(repo, env)
    assert (home / skill).is_symlink()
    assert linked.is_dir()
    assert not list(linked.iterdir())


def test_repo_only_copies_stay_where_the_checkout_has_no_commits(
    tmp_path: Path,
) -> None:
    repo = tmp_path / "repo"
    home = tmp_path / "home"
    repo.mkdir()
    home.mkdir()
    env = repo_only_env(home)
    _ = (repo / ".gitignore").write_text("ours\n")
    for args in (["init", "-q"], ["add", "--", ".gitignore"]):
        _ = subprocess.run(["git", *args], cwd=repo, env=env, check=True)
    _ = (home / ".gitignore").write_text("ours\n")
    remove_repo_only_copies(repo, env)
    assert (home / ".gitignore").read_text() == "ours\n"


def test_selection_is_resolved_and_saved_before_anything_changes() -> None:
    resolve = find(r"^modules_resolve ")
    args = [
        '"$os"',
        '"$dotfiles_root/brew"',
        '"$selection_file"',
        '"$have_brew"',
        '"$@"',
    ]
    assert LINES[resolve] == f"modules_resolve {' '.join(args)} || modules_status=$?"
    refuse = find(r"^if \[\[ \$modules_status -ne 0 \]\]; then$")
    assert resolve < refuse < find(r"^modules_persist ")
    assert block(refuse) == ['exit "$modules_status"']
    persist = find(r'^modules_persist "\$selection_file" "\$modules_selection"')
    export = find(
        r"^export HOMEBREW_DOTFILES_BREW_MODULES=\$\{modules_selection:-none\}"
    )
    assert resolve < persist < export < find(r"^git ls-files")
    assert export < find(r"brew shellenv")
    assert "selection_file=$HOME/.config/dotfiles/brew-modules" in LINES
    assert ".config/dotfiles/brew-modules" in (REPO / "Brewfile").read_text()


def test_brew_detection_feeds_the_drop_guard_from_every_prefix() -> None:
    init = find(r"^have_brew=0$")
    loop = find(r"^for brew_candidate in ", init)
    header = LINES[loop].removeprefix("for brew_candidate in ").removesuffix("; do")
    assert set(shlex.split(header)) == {
        "/opt/homebrew/bin/brew",
        "/usr/local/bin/brew",
        "/home/linuxbrew/.linuxbrew/bin/brew",
    }
    found = find(r"^\s+if \[\[ -x \$brew_candidate \]\]; then$", loop)
    assert block(found) == ["have_brew=1", "brew_found=$brew_candidate", "break"]
    assert loop < find(r"^modules_resolve ")


def test_dropped_modules_preview_what_brew_would_uninstall() -> None:
    guard = find(r"modules_status -eq 3 && \$have_brew -eq 1")
    body = "\n".join(block(guard))
    assert (
        'HOMEBREW_DOTFILES_BREW_MODULES=${modules_selection:-none} "$brew_found"'
        in body
    )
    assert "bundle cleanup" in body
    assert "--force" not in body
    assert ">&2 </dev/null || true" in body


def test_homebrew_is_installed_per_os() -> None:
    linux = find(rf"^{re.escape(LINUX_GUARD)}", find(r"Install Homebrew \(which"))
    body, _, macos = "\n".join(block(linux)).partition("\nelse\n")
    body = body.splitlines()
    assert 'HOMEBREW_PREFIX="/home/linuxbrew/.linuxbrew"' in body
    assert "if [[ ! -x $HOMEBREW_PREFIX/bin/brew ]]; then" in body
    assert any(line.startswith("NONINTERACTIVE=1 /bin/bash -c") for line in body)
    assert not any("CI=1" in line for line in body)
    assert 'UNAME_MACHINE="$(/usr/bin/uname -m)"' in macos
    assert "CI=1 /bin/bash -c" in macos
    assert "NONINTERACTIVE" not in macos


def test_linux_system_script_runs_with_sudo_before_homebrew() -> None:
    call = find(r'^\s+sudo "\$dotfiles_root/provision/linux-system\.sh" "\$user"$')
    assert openers(call)[:1] == [LINUX_GUARD]
    assert call < find(r"Install Homebrew \(which")


def test_rustup_is_ready_before_bundle_on_dev_only() -> None:
    guard = find(r'^if modules_has "\$modules_selection" dev; then')
    body = block(guard)
    assert body == [
        "brew install --yes rustup node",
        "rustup_prefix=$(brew --prefix rustup)",
        'export PATH="$rustup_prefix/bin:$PATH"',
        "rustup update stable",
        "rustup default stable >/dev/null",
    ]
    assert guard < find(r"^brew bundle --force --no-upgrade")
    assert sum("rustup default stable" in line for line in LINES) == 1


def test_cargo_crates_are_installed_past_the_cooldown_before_bundle() -> None:
    guard = find(r'^if modules_has "\$modules_selection" dev; then')
    listing = find(r"^cargo_crates=\$\(brew bundle list --cargo\)$")
    assert LINES[listing + 1] == "for cargo_crate in $cargo_crates; do"
    assert LINES[listing + 2].strip() == 'cargo_install_global "$cargo_crate"'
    assert not openers(listing)
    assert guard < listing < find(r"^brew bundle --force --no-upgrade")


def test_bundle_steps_and_comment() -> None:
    assert "brew bundle dump" not in TEXT
    assert "Edit brew/*.Brewfile" in TEXT
    bundle = find(r"^brew bundle --force --no-upgrade --upgrade-formulae=")
    assert LINES[bundle + 1] == "brew bundle cleanup --force"
    assert "brew upgrade --formula" not in TEXT
    assert find(r"^uv cache prune") > bundle
    assert LINES[find(r"^go clean -modcache")] == "go clean -modcache"
    assert find(r'^\s+"\$HOME/bin/docker-prune"$') > find(r"^go clean -modcache")


def test_toolchains_and_the_bun_cache_are_pruned_on_dev_only() -> None:
    prune = find(r"^\s+rustup_prune_toolchains 30$")
    assert openers(prune)[:1] == ['if modules_has "$modules_selection" dev; then']
    assert LINES[prune + 1].strip() == "bun pm cache rm"
    assert (
        find(r'^\s+export PATH="\$rustup_prefix/bin:\$PATH"')
        < find(r"^go clean -modcache")
        < prune
    )
    assert sum("bun pm cache rm" in line for line in LINES) == 1


def provision_uv_cache(home: Path, environment: dict[str, str]) -> str:
    header = find(r"-ef /Volumes/Data/src")
    snippet = "\n".join([LINES[header], *block(header), "fi"])
    volume = shlex.quote(str(home / "Data"))
    result = subprocess.run(
        [
            "bash",
            "-c",
            "set -euo pipefail\n"
            + snippet.replace("/Volumes/Data", volume)
            + '\nprintf %s "${UV_CACHE_DIR-unset}"',
        ],
        env={"PATH": os.environ["PATH"], "HOME": str(home), **environment},
        capture_output=True,
        text=True,
        timeout=15,
        check=True,
    )
    assert result.stderr == ""
    return result.stdout


@pytest.mark.parametrize("linked", [True, False])
def test_provision_selects_the_uv_cache_that_zshenv_does(
    tmp_path: Path, *, linked: bool
) -> None:
    (tmp_path / "Data/src").mkdir(parents=True)
    if linked:
        (tmp_path / "src").symlink_to(tmp_path / "Data/src")
    expected = f"{tmp_path}/Data/uv-cache.noindex" if linked else "unset"
    assert provision_uv_cache(tmp_path, {}) == expected
    assert provision_uv_cache(tmp_path, {"UV_CACHE_DIR": "/x"}) == "/x"


def test_provision_selects_the_uv_cache_before_using_uv() -> None:
    header = find(r"-ef /Volumes/Data/src")
    assert header < find(r"^uv cache prune")
    assert not [line for line in LINES[:header] if re.match(r"\s*uv ", line)]


def test_homebrew_supports_selective_formula_upgrades() -> None:
    result = subprocess.run(
        [
            "brew",
            "bundle",
            "install",
            "--no-upgrade",
            "--upgrade-formulae=git",
            "--help",
        ],
        env=os.environ | {"HOMEBREW_NO_AUTO_UPDATE": "1"},
        capture_output=True,
        text=True,
        check=False,
        timeout=30,
    )
    assert result.returncode == 0, result.stderr
    assert "--upgrade-formulae" in result.stdout


@pytest.mark.parametrize(
    "scenario", ["success", "no_casks", "list_failure", "bundle_failure"]
)
def test_bundle_upgrades_formulae_and_preserves_cask_policy(
    tmp_path: Path, scenario: str
) -> None:
    stub = tmp_path / "brew"
    _ = stub.write_text(
        r"""#!/bin/bash
# Copyright © 2026 Michael Shields
# SPDX-License-Identifier: Apache-2.0
set -euo pipefail
printf '%s\n' "$*" >>"$LOG"
case "$*" in
    'bundle list --formula')
        [[ $SCENARIO != list_failure ]] || exit 7
        printf '%s\n' git shields/tap/mute-on-lock
        ;;
    'bundle --force --no-upgrade --upgrade-formulae='*)
        expected='git,shields/tap/mute-on-lock,mute-on-lock'
        [[ $4 == "--upgrade-formulae=$expected" ]] || exit 64
        [[ $SCENARIO != bundle_failure ]] || exit 8
        printf '%s\n' 'Using git' 'Upgrading mute-on-lock'
        ;;
    'bundle cleanup --force' | autoremove) ;;
    'outdated --greedy-auto-updates --cask --quiet')
        if [[ $SCENARIO != no_casks ]]; then
            printf '%s\n' google-chrome ghostty
        fi
        ;;
    'upgrade --cask --yes ghostty') ;;
    *) exit 64 ;;
esac
"""
    )
    stub.chmod(0o755)
    log = tmp_path / "calls"
    start = find(r"^brew_formulae=")
    stop = find(r"^brew autoremove$", start) + 1
    script = "set -euo pipefail\n" + "\n".join(LINES[start:stop]) + "\necho finished\n"
    result = subprocess.run(
        ["/bin/bash", "-c", script],
        env={
            "PATH": f"{tmp_path}:/usr/bin:/bin",
            "SCENARIO": scenario,
            "LOG": str(log),
        },
        capture_output=True,
        text=True,
        check=False,
        timeout=10,
    )
    calls = log.read_text().splitlines()
    if scenario == "list_failure":
        assert result.returncode == 7
        assert calls == ["bundle list --formula"]
    elif scenario == "bundle_failure":
        assert result.returncode == 8
        assert len(calls) == 2
        assert "finished" not in result.stdout
    else:
        assert result.returncode == 0, result.stderr
        assert "Upgrading mute-on-lock" in result.stdout
        assert "Using git" not in result.stdout
        assert calls[-1] == "autoremove"
        assert ("upgrade --cask --yes ghostty" in calls) == (scenario == "success")
        assert not any(
            call.startswith("upgrade") and "google-chrome" in call for call in calls
        )


def test_the_image_build_keeps_homebrew_downloads_and_other_runs_prune_them() -> None:
    cleanup = find(r"^\s+brew cleanup --prune=all$")
    otherwise = LINES[cleanup - 1]
    assert otherwise == "else"
    guard = find(r"^if \[\[ -n \$\{DOTFILES_KEEP_BREW_DOWNLOADS-\} \]\]; then$")
    assert guard < cleanup
    assert [line.strip() for line in LINES[guard + 1 : cleanup - 1]] == ["brew cleanup"]
    dockerfile = (REPO / "tools" / "linux-test.Dockerfile").read_text()
    assert "DOTFILES_KEEP_BREW_DOWNLOADS=1 ./provision.sh $MODULES" in dockerfile


def test_docker_prune_runs_only_on_macos() -> None:
    prune = find(r'^\s+"\$HOME/bin/docker-prune"$')
    assert openers(prune)[:1] == [MACOS_GUARD]
    assert sum('"$HOME/bin/docker-prune"' in line for _, line in code_lines()) == 1


def test_the_plugin_tools_come_from_the_modules_that_update_them() -> None:
    data = (REPO / "brew" / "data.Brewfile").read_text()
    assert 'brew "llm"' in data
    assert 'cask "gcloud-cli"' in (REPO / "brew" / "cloud.Brewfile").read_text()


def test_cf_and_its_completion_follow_the_cloud_module_after_the_bundle() -> None:
    guard = find(
        r'^if modules_has "\$modules_selection" cloud; then', find(r"^brew autoremove")
    )
    assert block(guard) == [
        "DO_NOT_TRACK=1 completion_install cf cf complete zsh",
        "else",
        "completion_remove cf",
    ]
    assert find(r"^brew autoremove") < guard < find(r"^uv cache prune$")
    assert 'npm "cf"' in (REPO / "brew" / "cloud.Brewfile").read_text()


def test_npm_packages_are_reinstalled_past_the_cooldown_after_bundle() -> None:
    listing = find(r"^npm_packages=\$\(brew bundle list --npm\)$")
    assert LINES[listing + 1] == "for npm_package in $npm_packages; do"
    assert LINES[listing + 2].strip() == 'npm_install_global "$npm_package"'
    assert not openers(listing)
    assert find(r"^brew autoremove") < listing < find(r"^uv cache prune$")
    cloud = find(r'^if modules_has "\$modules_selection" cloud; then', listing)
    assert listing < cloud


def test_go_packages_are_reinstalled_past_the_cooldown_after_bundle() -> None:
    listing = find(r"^go_packages=\$\(brew bundle list --go\)$")
    assert LINES[listing + 1] == "for go_package in $go_packages; do"
    assert LINES[listing + 2].strip() == 'go_install_global "$go_package"'
    assert not openers(listing)
    assert find(r"^brew autoremove") < listing < find(r"^uv cache prune$")


def test_the_ghist_completion_comes_from_homebrew_not_the_cache() -> None:
    removal = find(r"^completion_remove ghist$")
    assert not openers(removal)
    assert find(r"^brew autoremove") < removal < find(r"^uv cache prune$")
    assert "completion_install ghist" not in TEXT
    dev = (REPO / "brew" / "dev.Brewfile").read_text()
    assert 'brew "shields/tap/ghist", trusted: true' in dev


def test_ghist_and_freshl_come_from_the_tap_not_cargo() -> None:
    dev = (REPO / "brew" / "dev.Brewfile").read_text()
    for tool in ("freshl", "ghist"):
        assert f'brew "shields/tap/{tool}", trusted: true' in dev
        assert f'cargo "{tool}"' not in dev


def test_cargo_entries_name_only_a_crates_io_crate() -> None:
    for brewfile in sorted((REPO / "brew").glob("*.Brewfile")):
        for line in brewfile.read_text().splitlines():
            if line.startswith("cargo "):
                assert re.fullmatch(r'cargo "[^"]+"', line), (brewfile.name, line)


def test_cli_tool_functions_are_sourced_with_the_modules() -> None:
    modules = find(r"^source provision/modules\.sh$")
    assert LINES[modules + 1] == "source provision/cli-tools.sh"
    assert not openers(modules + 1)


def test_plugins_update_only_for_the_modules_that_install_them() -> None:
    data = find(r'^if modules_has "\$modules_selection" data; then')
    assert [line.split()[0] for line in block(data)] == ["llm"]
    cloud = find(r'^if modules_has "\$modules_selection" cloud; then', data)
    assert block(cloud) == ["gcloud --quiet components update"]
    assert data < cloud
    assert find(r"^export PIP_DISABLE_PIP_VERSION_CHECK=1") < data


def test_emacs_is_provisioned_on_both_systems() -> None:
    emacs = find(r"^emacs --batch --script home/dot_emacs\.d/provision\.el$")
    assert not openers(emacs)


ROOT_PATH = (
    "/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin:$HOMEBREW_PREFIX/bin"
)


def test_playwright_is_registered_per_os() -> None:
    macos = find(
        r"add_user_mcp_server playwright npx @playwright/mcp@latest --headless"
    )
    assert openers(macos)[:1] == [MACOS_GUARD]
    version = find(r"playwright_version=\$\(npm view @playwright/mcp version\)")
    otherwise = find(r"^else$", macos)
    assert otherwise < version
    steps = [line.strip() for line in LINES[version : find(r"^fi$", version)]]
    pinned = '"@playwright/mcp@$playwright_version"'
    root_npx = (
        f'sudo env DEBIAN_FRONTEND=noninteractive PATH="{ROOT_PATH}" npx -y -p {pinned}'
    )
    assert [s for s in steps if s and not s.startswith("#")] == [
        "playwright_version=$(npm view @playwright/mcp version)",
        f"add_user_mcp_server playwright npx {pinned} --headless --browser chromium",
        f"npx -y -p {pinned} playwright install chromium",
        "sudo -v",
        f"{root_npx} playwright install-deps chromium",
        'login_shell=$(getent passwd "$user" | cut -d: -f7)',
        LOGIN_SHELL_GUARD,
        'sudo chsh -s /usr/bin/zsh "$user"',
        "fi",
    ]


def test_configure_codex_runs_after_registration() -> None:
    command = (
        'uv run --project "$dotfiles_root" --no-dev python '
        '"$dotfiles_root/tools/configure_codex.py" "$HOME/.codex/config.toml"'
    )
    assert command in LINES
    assert find(r"add_user_mcp_server playwright") < find(r"configure_codex\.py")


def test_linux_gets_git_credential_helpers_and_claude_onboarding() -> None:
    credential = find(r"git config --file .*credential")
    guard = find(r"^if \[\[ \$os == linux \]\]; then", find(r"configure_codex\.py"))
    assert guard < credential
    body = "\n".join(block(guard))
    assert "https://github.com https://gist.github.com" in body
    assert "'!gh auth git-credential'" in body
    assert "$HOME/.config/git/config" in body
    gateway = re.escape("/etc/cog-gateway")
    skip = find(
        rf"if \[\[ \$credential_url == https://github\.com && -f {gateway} \]\]"
    )
    assert LINES[skip + 1].strip() == "continue"
    assert openers(skip)[0].startswith("for credential_url in ")
    assert skip < credential
    assert "hasCompletedOnboarding = true" in body
    assert ".projects[$root].hasTrustDialogAccepted = true" in body
    assert '--arg root "$dotfiles_root"' in body
    assert 'mv "$claude_json_new" "$claude_json"' in body


def run_claude_json_update(home: Path, root: Path) -> subprocess.CompletedProcess[str]:
    start = find(r"^\s+claude_json=\$HOME/\.claude\.json$")
    end = find(r'^\s+mv "\$claude_json_new" "\$claude_json"$', start)
    script = "set -euo pipefail\n" + "\n".join(LINES[start : end + 1])
    return subprocess.run(
        ["/bin/bash", "-c", script],
        env={
            "PATH": os.environ["PATH"],
            "HOME": str(home),
            "dotfiles_root": str(root),
        },
        stdin=subprocess.DEVNULL,
        capture_output=True,
        text=True,
        timeout=30,
        check=False,
    )


def test_claude_json_update_keeps_what_the_file_already_holds(tmp_path: Path) -> None:
    claude_json = tmp_path / ".claude.json"
    existing: dict[str, object] = {
        "theme": "dark",
        "projects": {"/other": {"allowedTools": []}},
    }
    _ = claude_json.write_text(json.dumps(existing))
    root = tmp_path / "dotfiles"
    result = run_claude_json_update(tmp_path, root)
    assert result.returncode == 0, result.stderr
    assert json.loads(claude_json.read_text()) == {
        "theme": "dark",
        "hasCompletedOnboarding": True,
        "projects": {
            "/other": {"allowedTools": []},
            str(root): {"hasTrustDialogAccepted": True},
        },
    }
    assert [entry.name for entry in tmp_path.iterdir()] == [".claude.json"]


def test_claude_json_update_creates_a_missing_file_for_its_owner_only(
    tmp_path: Path,
) -> None:
    root = tmp_path / "dotfiles"
    result = run_claude_json_update(tmp_path, root)
    assert result.returncode == 0, result.stderr
    claude_json = tmp_path / ".claude.json"
    assert json.loads(claude_json.read_text()) == {
        "hasCompletedOnboarding": True,
        "projects": {str(root): {"hasTrustDialogAccepted": True}},
    }
    assert stat.S_IMODE(claude_json.stat().st_mode) == 0o600


def test_claude_json_update_refuses_a_file_that_jq_prints_nothing_for(
    tmp_path: Path,
) -> None:
    claude_json = tmp_path / ".claude.json"
    _ = claude_json.write_text("\n")
    result = run_claude_json_update(tmp_path, tmp_path / "dotfiles")
    assert result.returncode == 1
    assert "cannot update" in result.stderr
    assert claude_json.read_text() == "\n"
    assert [entry.name for entry in tmp_path.iterdir()] == [".claude.json"]


def test_known_hosts_then_go_telemetry_then_mcp_registration() -> None:
    assert find(r"Bootstrap TLS trust") < find(r"^go telemetry on")
    assert find(r"^go telemetry on") < find(r"^add_user_mcp_server\(\)")


HOMEBREW_INSTALLER = (
    "curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh"
)
ZSH_DEFER = "$HOME/.local/share/zsh-defer"
BREW_OUTDATED = "brew outdated --greedy-auto-updates --cask --quiet"
KNOWN_HOSTS = '"$HOME/.ssh/known_hosts"'
QUIET_PIP = " | (grep -v '^Requirement already satisfied:' || true)"

# The macOS run's commands, in order. Lines may be added between them, but none
# may change, move or disappear.
MACOS_SPINE = (
    'UNAME_MACHINE="$(/usr/bin/uname -m)"',
    'if [[ ${UNAME_MACHINE} == "arm64" ]]; then',
    'HOMEBREW_PREFIX="/opt/homebrew"',
    'HOMEBREW_REPOSITORY="${HOMEBREW_PREFIX}"',
    'HOMEBREW_PREFIX="/usr/local"',
    'HOMEBREW_REPOSITORY="${HOMEBREW_PREFIX}/Homebrew"',
    "if [[ ! -d $HOMEBREW_REPOSITORY ]]; then",
    f'CI=1 /bin/bash -c "$({HOMEBREW_INSTALLER})"',
    'eval "$($HOMEBREW_PREFIX/bin/brew shellenv)"',
    "brew analytics off",
    "macos_preflight",
    'git clone --depth=1 https://github.com/ohmyzsh/ohmyzsh "$HOME/.oh-my-zsh"',
    '"$HOME/.oh-my-zsh/tools/upgrade.sh" -v minimal',
    f'git clone --depth=1 https://github.com/romkatv/zsh-defer "{ZSH_DEFER}"',
    f'git -C "{ZSH_DEFER}" pull --ff-only',
    '(cd "$HOME/.oh-my-zsh/custom/plugins/fzf-tab" && git pull)',
    '(cd "$HOME/.oh-my-zsh/custom/plugins/git-prompt-watcher" && git pull)',
    "brew update",
    "brew install chezmoi",
    (
        'if ! chezmoi --source "$dotfiles_root" '
        "--less-interactive --error-on-conflict apply; then"
    ),
    (
        'brew bundle --force --no-upgrade --upgrade-formulae="$brew_formulae" | '
        "(grep -v '^Using ' || true)"
    ),
    "brew bundle cleanup --force",
    f"{BREW_OUTDATED} | sed '/^google-chrome$/d' | xargs -r brew upgrade --cask --yes",
    "brew autoremove",
    "brew cleanup --prune=all",
    "uv cache prune",
    "go clean -modcache",
    "rustup_prune_toolchains 30",
    "bun pm cache rm",
    '"$HOME/bin/docker-prune"',
    "macos_xcode",
    "macos_login_shell",
    "export PIP_DISABLE_PIP_VERSION_CHECK=1",
    "llm install --upgrade llm-{gemini,anthropic,perplexity,cmd,openai-plugin}"
    + QUIET_PIP,
    "gcloud --quiet components update",
    "macos_defaults",
    "emacs --batch --script home/dot_emacs.d/provision.el",
    "macos_emacs_app",
    f"if [ ! -f {KNOWN_HOSTS} ] || ! grep -q '^github\\.com ' {KNOWN_HOSTS}; then",
    "https://api.github.com/meta |",
    "jq -r '.ssh_keys[]' |",
    f"sed -e 's/^/github.com /' >>{KNOWN_HOSTS}",
    "go telemetry on",
    "add_user_mcp_server playwright npx @playwright/mcp@latest --headless",
    (
        'uv run --project "$dotfiles_root" --no-dev python '
        '"$dotfiles_root/tools/configure_codex.py" "$HOME/.codex/config.toml"'
    ),
    "macos_finish",
)


def test_the_macos_sequence_keeps_its_shared_lines_in_order() -> None:
    stripped = [line.strip() for line in LINES]
    position = 0
    for expected in MACOS_SPINE:
        assert expected in stripped[position:], expected
        position = stripped.index(expected, position) + 1


DHCP_PLIST = (
    "/Library/Preferences/SystemConfiguration/com.apple.InternetSharing.default.plist"
)

# Any `||` or `&&` after these would switch errexit off for the command.
MACOS_SH_PLAIN_COMMANDS = (
    "softwareupdate --install --recommended",
    "softwareupdate --install-rosetta --agree-to-license",
    "sudo xcode-select --reset",
    "sudo xcodebuild -license accept",
    "sudo xcodebuild -runFirstLaunch",
    "xcodebuild -downloadPlatform iOS",
    'sudo dscl . change "$HOME" UserShell /bin/zsh "$HOMEBREW_PREFIX/bin/zsh"',
    "sudo defaults write com.apple.universalaccess mouseDriverCursorSize -float 1.5",
    "sudo defaults write com.apple.universalaccess reduceTransparency true",
    "sudo defaults write com.apple.universalaccess stickyKey false",
    "sudo defaults write com.apple.universalaccess stickyKeyBeepOnModifier false",
    "sudo defaults write com.apple.universalaccess stickyKeysLocation -int 1",
    "defaults import com.googlecode.iterm2 - <.iTerm2/com.googlecode.iterm2.plist",
    "sudo systemsetup -setnetworktimeserver time.google.com",
    "sudo defaults write " + DHCP_PLIST + " bootpd -dict DHCPLeaseTimeSecs -int 600",
    "killall ControlCenter Finder cfprefsd",
    'desktoppr "$HOME/Library/Application Support/desktoppr/navy_blue.png"',
    "rm -rf /Applications/Emacs.app",
    "cupertino setup --keep-existing",
    (
        'find "$HOME/.cupertino" -maxdepth 1 -type f '
        "-name '*.backup-*' -ctime +7 -delete"
    ),
    'launchctl bootstrap "gui/$UID" "$HOME/Library/LaunchAgents/$agent_label.plist"',
)


def test_macos_sh_commands_that_must_stop_the_run_are_plain() -> None:
    stripped = {line.strip() for line in MACOS.read_text().splitlines()}
    assert [c for c in MACOS_SH_PLAIN_COMMANDS if c not in stripped] == []


EMUDHRA_HARNESS = r"""
set -euo pipefail
sudo() {
    printf '%s\n' "$*" >>"$SUDO_LOG"
    if [[ $FAIL_COMMAND == sudo || $1 == "$FAIL_COMMAND" ]]; then
        return 7
    fi
    "$@"
}
awk() {
    if [[ $FAIL_COMMAND == awk ]]; then
        printf 'partial output\n'
        return 7
    fi
    command awk "$@"
}
python3() { printf '%s\n' "$STDLIB"; }
stat() {
    if [[ $(uname -s) == Darwin ]]; then
        command stat "$@"
    else
        command stat -c '%a' "$3"
    fi
}
source "$1"
macos_emudhra_workaround
echo finished
"""


def run_emudhra(
    tmp_path: Path, *, fail_command: str = ""
) -> subprocess.CompletedProcess[str]:
    script = tmp_path / "macos.sh"
    _ = script.write_text(
        MACOS.read_text()
        .replace(
            "bundle=/etc/ssl/cert.pem",
            f"bundle={shlex.quote(str(tmp_path / 'cert.pem'))}",
        )
        .replace("/usr/bin/python3", "python3")
    )
    stdlib = tmp_path / "stdlib"
    stdlib.mkdir(exist_ok=True)
    return subprocess.run(
        ["/bin/bash", "-c", EMUDHRA_HARNESS, "bash", str(script)],
        env={
            "PATH": "/usr/bin:/bin",
            "STDLIB": str(stdlib),
            "FAIL_COMMAND": fail_command,
            "SUDO_LOG": str(tmp_path / "sudo.log"),
        },
        capture_output=True,
        text=True,
        check=False,
        timeout=15,
    )


def certificate_section(common_name: str) -> str:
    return (
        f"=== /C=US/O=Example/CN={common_name}\n"
        "Certificate:\n"
        "-----BEGIN CERTIFICATE-----\n"
        f"{common_name}\n"
        "-----END CERTIFICATE-----\n\n"
    )


def emudhra_bundle() -> tuple[str, str]:
    prefix = "### First group\n\n" + certificate_section("Unrelated root")
    middle = certificate_section("AAA Certificate Services Extra")
    suffix = "### Last group\n\n" + certificate_section("emSign Root CA - G1")
    original = (
        prefix
        + certificate_section("AAA Certificate Services")
        + middle
        + certificate_section("emSign ECC Root CA - G3")
        + suffix
        + certificate_section("AAA Certificate Services")
    )
    return original, prefix + middle + suffix


def test_emudhra_removes_only_affected_roots_and_is_idempotent(tmp_path: Path) -> None:
    bundle = tmp_path / "cert.pem"
    original, expected = emudhra_bundle()
    _ = bundle.write_text(original)
    bundle.chmod(0o644)
    original_stat = bundle.stat()
    result = run_emudhra(tmp_path)
    assert result.returncode == 0, result.stderr
    assert result.stdout == "finished\n"
    assert bundle.read_text() == expected
    backup = tmp_path / "cert.pem.bak"
    assert backup.read_text() == original
    for cert_file in (bundle, backup):
        info = cert_file.stat()
        assert stat.S_IMODE(info.st_mode) == stat.S_IMODE(original_stat.st_mode)
        assert (info.st_uid, info.st_gid) == (
            original_stat.st_uid,
            original_stat.st_gid,
        )
    modified = bundle.stat().st_mtime_ns
    result = run_emudhra(tmp_path, fail_command="sudo")
    assert result.returncode == 0, result.stderr
    assert bundle.read_text() == expected
    assert bundle.stat().st_mtime_ns == modified
    assert backup.read_text() == original
    assert sorted(p.name for p in tmp_path.glob("cert.pem.*")) == ["cert.pem.bak"]


def test_emudhra_filters_updated_bundle_without_restoring_old_roots(
    tmp_path: Path,
) -> None:
    bundle = tmp_path / "cert.pem"
    original, expected = emudhra_bundle()
    _ = bundle.write_text(original)
    result = run_emudhra(tmp_path)
    assert result.returncode == 0, result.stderr
    added = certificate_section("New root")
    _ = bundle.write_text(
        expected + added + certificate_section("AAA Certificate Services")
    )
    result = run_emudhra(tmp_path)
    assert result.returncode == 0, result.stderr
    assert bundle.read_text() == expected + added
    assert (tmp_path / "cert.pem.bak").read_text() == original


@pytest.mark.parametrize("existing", [None, "existing_customization = True"])
def test_emudhra_configures_pip_once_preserving_python_customizations(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, existing: str | None
) -> None:
    _ = (tmp_path / "cert.pem").write_text(certificate_section("Unaffected root"))
    stdlib = tmp_path / "stdlib"
    stdlib.mkdir()
    sitecustomize = stdlib / "sitecustomize.py"
    if existing is not None:
        _ = sitecustomize.write_text(existing)
        sitecustomize.chmod(0o600)
    for fail_command in ("", "sudo"):
        result = run_emudhra(tmp_path, fail_command=fail_command)
        assert result.returncode == 0, result.stderr
    text = sitecustomize.read_text()
    assert text.startswith(existing or "")
    assert text.count('os.environ.setdefault("PIP_CERT", "/etc/ssl/cert.pem")') == 1
    assert stat.S_IMODE(sitecustomize.stat().st_mode) == 0o644
    assert not (tmp_path / "cert.pem.bak").exists()
    monkeypatch.setenv("PIP_CERT", "/custom/ca.pem")
    _ = runpy.run_path(str(sitecustomize))
    assert os.environ["PIP_CERT"] == "/custom/ca.pem"
    monkeypatch.delenv("PIP_CERT")
    _ = runpy.run_path(str(sitecustomize))
    assert os.environ["PIP_CERT"] == "/etc/ssl/cert.pem"


def test_emudhra_only_uses_sudo_for_permissions_when_contents_are_correct(
    tmp_path: Path,
) -> None:
    _ = (tmp_path / "cert.pem").write_text(certificate_section("Unaffected root"))
    result = run_emudhra(tmp_path)
    assert result.returncode == 0, result.stderr
    sitecustomize = tmp_path / "stdlib/sitecustomize.py"
    contents = sitecustomize.read_text()
    modified = sitecustomize.stat().st_mtime_ns
    sitecustomize.chmod(0o600)
    log = tmp_path / "sudo.log"
    _ = log.write_text("")
    result = run_emudhra(tmp_path)
    assert result.returncode == 0, result.stderr
    assert log.read_text().splitlines() == [f"chmod 644 {sitecustomize}"]
    assert sitecustomize.read_text() == contents
    assert sitecustomize.stat().st_mtime_ns == modified
    assert stat.S_IMODE(sitecustomize.stat().st_mode) == 0o644


@pytest.mark.parametrize("fail_command", ["awk", "cp", "tee", "mv"])
def test_emudhra_failure_preserves_bundle_and_stops_provisioning(
    tmp_path: Path, fail_command: str
) -> None:
    bundle = tmp_path / "cert.pem"
    original, _ = emudhra_bundle()
    _ = bundle.write_text(original)
    result = run_emudhra(tmp_path, fail_command=fail_command)
    assert result.returncode == 7, result.stderr
    assert "finished" not in result.stdout
    assert bundle.read_text() == original
    assert not (tmp_path / "stdlib/sitecustomize.py").exists()
    assert all(p.name == "cert.pem.bak" for p in tmp_path.glob("cert.pem.*"))


def test_emudhra_refuses_an_empty_filtered_bundle(tmp_path: Path) -> None:
    bundle = tmp_path / "cert.pem"
    original = certificate_section("AAA Certificate Services")
    _ = bundle.write_text(original)
    result = run_emudhra(tmp_path)
    assert result.returncode != 0
    assert "empty CA bundle" in result.stderr
    assert "finished" not in result.stdout
    assert bundle.read_text() == original
    assert not list(tmp_path.glob("cert.pem.*"))


@dataclass
class Chezmoi:
    root: Path
    home: Path
    source: Path
    env: dict[str, str]

    def run(
        self,
        *args: str,
        os_name: str = "linux",
        username: str = "shields",
        check: bool = True,
    ) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [
                "chezmoi",
                "--source",
                str(self.source),
                "--destination",
                str(self.home),
                "--config",
                str(self.root / "chezmoi.toml"),
                "--persistent-state",
                str(self.root / "state.boltdb"),
                "--cache",
                str(self.root / "cache"),
                "--override-data",
                json.dumps({"chezmoi": {"os": os_name, "username": username}}),
                "--no-tty",
                "--no-pager",
                "--use-builtin-diff",
                "--color=false",
                "--less-interactive",
                "--error-on-conflict",
                *args,
            ],
            env=self.env,
            stdin=subprocess.DEVNULL,
            capture_output=True,
            text=True,
            timeout=30,
            check=check,
        )

    def git_value(self, key: str) -> str:
        result = subprocess.run(
            ["git", "config", "--file", str(self.home / ".gitconfig"), "--get", key],
            env=self.env,
            capture_output=True,
            text=True,
            timeout=10,
            check=False,
        )
        assert result.returncode in {0, 1}, result.stderr
        return result.stdout.strip()


@pytest.fixture
def chezmoi(tmp_path: Path) -> Chezmoi:
    home = tmp_path / "home"
    home.mkdir()
    source = tmp_path / "source"
    _ = shutil.copytree(REPO / "home", source / "home")
    for name in (".chezmoiroot", *INCLUDED):
        (source / name).parent.mkdir(parents=True, exist_ok=True)
        _ = shutil.copyfile(REPO / name, source / name)
    _ = (tmp_path / "chezmoi.toml").write_text("")
    shims = tmp_path / "shims"
    shims.mkdir()
    profiles = shims / "profiles"
    _ = profiles.write_text(
        r"""#!/bin/bash
set -euo pipefail
printf '%s\n' "$*" > "$PROFILES_LOG"
printf '%s\n' "$PROFILES_STATUS"
exit "$PROFILES_EXIT"
"""
    )
    profiles.chmod(0o755)
    env = {
        "HOME": str(home),
        "PATH": f"{shims}{os.pathsep}{os.environ['PATH']}",
        "XDG_CONFIG_HOME": str(home / ".config"),
        "XDG_CACHE_HOME": str(tmp_path / "cache"),
        "XDG_DATA_HOME": str(tmp_path / "data"),
        "PROFILES_LOG": str(tmp_path / "profiles.log"),
        "PROFILES_STATUS": "Enrolled via DEP: No\nMDM enrollment: No",
        "PROFILES_EXIT": "0",
        "GIT_CONFIG_NOSYSTEM": "1",
    }
    return Chezmoi(tmp_path, home, source, env)


@pytest.mark.parametrize(
    ("os_name", "username", "enrollment", "personal"),
    [
        ("linux", "shields", "", True),
        ("linux", "agent", "", False),
        ("darwin", "shields", "Enrolled via DEP: No\nMDM enrollment: No", True),
        ("darwin", "shields", "Enrolled via DEP: No\nMDM enrollment: Yes", False),
        ("darwin", "shields", "Enrolled via DEP: Yes\nMDM enrollment: No", False),
        ("darwin", "other", "", False),
    ],
)
def test_git_identity(
    chezmoi: Chezmoi,
    os_name: str,
    username: str,
    enrollment: str,
    *,
    personal: bool,
) -> None:
    chezmoi.env["PROFILES_STATUS"] = enrollment
    _ = chezmoi.run("apply", os_name=os_name, username=username)
    assert chezmoi.git_value("user.name") == "Michael Shields"
    assert chezmoi.git_value("user.email") == ("shields@msrl.com" if personal else "")
    assert chezmoi.git_value("github.user") == ("shields" if personal else "")
    assert chezmoi.git_value("hook.gitleaks.event") == "pre-commit"
    log = chezmoi.root / "profiles.log"
    if os_name == "darwin" and username == "shields":
        assert log.read_text() == "status -type enrollment\n"
    else:
        assert not log.exists()


def test_enrollment_failure_does_not_install_a_personal_identity(
    chezmoi: Chezmoi,
) -> None:
    chezmoi.env["PROFILES_EXIT"] = "1"
    result = chezmoi.run("apply", os_name="darwin", check=False)
    assert result.returncode != 0
    assert "profiles" in result.stderr
    assert not (chezmoi.home / ".gitconfig").exists()


def managed_files(os_name: str) -> set[str]:
    expected = MANAGED if os_name == "darwin" else MANAGED - MACOS_ONLY_MANAGED
    # home/.chezmoiignore leaves this out where cog's gateway marker exists.
    if Path("/etc/cog-gateway").exists():
        return expected - {".codex/rules/no-push.rules"}
    return expected


def managed_symlinks(os_name: str) -> dict[str, str]:
    if os_name == "darwin":
        return MANAGED_SYMLINKS
    return {
        link: target
        for link, target in MANAGED_SYMLINKS.items()
        if link != ".claude/skills/transcribe"
    }


@pytest.mark.parametrize("os_name", ["linux", "darwin"])
def test_apply_owns_only_the_managed_files_and_is_idempotent(
    chezmoi: Chezmoi, os_name: str
) -> None:
    credentials = chezmoi.home / ".config/git/config"
    credentials.parent.mkdir(parents=True)
    _ = credentials.write_text('[credential "https://github.com"]\n\thelper = test\n')
    expected = managed_files(os_name)
    symlinks = managed_symlinks(os_name)
    managed = chezmoi.run("managed", "--include=files", os_name=os_name)
    assert set(managed.stdout.splitlines()) == expected
    managed = chezmoi.run("managed", "--include=symlinks", os_name=os_name)
    assert set(managed.stdout.splitlines()) == symlinks.keys()
    preview = chezmoi.run("diff", os_name=os_name)
    assert ".gitconfig" in preview.stdout
    assert not (chezmoi.home / ".gitconfig").exists()
    _ = chezmoi.run("apply", os_name=os_name)
    installed = expected | {".config/git/config"}
    entries = list(chezmoi.home.rglob("*"))
    assert {
        str(p.relative_to(chezmoi.home))
        for p in entries
        if p.is_file() and not p.is_symlink()
    } == installed
    assert {
        str(p.relative_to(chezmoi.home)): str(p.readlink())
        for p in entries
        if p.is_symlink()
    } == symlinks
    for link in symlinks:
        assert (chezmoi.home / link).is_dir()
    # An ignored file whose directory is not ignored leaves the directory behind.
    assert {
        str(p.relative_to(chezmoi.home))
        for p in entries
        if p.is_dir() and not p.is_symlink()
    } == {
        str(parent)
        for name in installed | symlinks.keys()
        for parent in Path(name).parents[:-1]
    }
    for name in expected:
        target = chezmoi.home / name
        source_path = chezmoi.run("source-path", str(target), os_name=os_name)
        source = Path(source_path.stdout.strip())
        if source.suffix != ".tmpl":
            assert target.read_bytes() == source.read_bytes()
        assert not target.is_symlink()
    for private in (
        ".ssh",
        ".gnupg",
        "Library",
        "Library/Application Support",
        "Library/Fonts",
        "Library/Keyboard Layouts",
    ):
        if (chezmoi.home / private).exists():
            assert (chezmoi.home / private).stat().st_mode & 0o777 == 0o700
    modified = {name: (chezmoi.home / name).stat().st_mtime_ns for name in expected}
    _ = chezmoi.run("apply", os_name=os_name)
    _ = chezmoi.run("verify", os_name=os_name)
    assert chezmoi.run("diff", os_name=os_name).stdout == ""
    assert modified == {
        name: (chezmoi.home / name).stat().st_mtime_ns for name in expected
    }
    assert (
        credentials.read_text()
        == '[credential "https://github.com"]\n\thelper = test\n'
    )


def test_agent_instructions_are_assembled_from_the_checkout(
    chezmoi: Chezmoi,
) -> None:
    _ = chezmoi.run("apply")
    shared = (REPO / ".agents/AGENTS.md").read_text()
    codex = (REPO / ".codex/instructions.md").read_text()
    assert (chezmoi.home / ".codex/AGENTS.md").read_text() == f"{shared}\n{codex}"
    assert (chezmoi.home / ".agents/AGENTS.md").read_text() == shared
    claude = (REPO / ".claude/CLAUDE.md").read_text()
    assert (chezmoi.home / ".claude/CLAUDE.md").read_text() == claude
    assert "@../.agents/AGENTS.md" in claude


def test_every_template_include_is_copied_into_the_test_source() -> None:
    includes = {
        str((REPO / "home" / match[1]).resolve().relative_to(REPO))
        for template in (REPO / "home").rglob("*.tmpl")
        for match in re.finditer(r'include "([^"]+)"', template.read_text())
    }
    assert includes == set(INCLUDED)


@pytest.mark.parametrize(
    "name",
    [
        ".claude/statusline.sh",
        *sorted(name for name in MANAGED if name.startswith("bin/")),
    ],
)
def test_scripts_are_executable(chezmoi: Chezmoi, name: str) -> None:
    _ = chezmoi.run("apply", os_name="darwin")
    assert (chezmoi.home / name).stat().st_mode & 0o777 == 0o755


class LaunchAgent(TypedDict):
    Label: str
    ProgramArguments: list[str]
    StandardOutPath: str
    StandardErrorPath: str


def test_launch_agents_run_what_chezmoi_installs(chezmoi: Chezmoi) -> None:
    _ = chezmoi.run("apply", os_name="darwin")
    agents = sorted((chezmoi.home / "Library/LaunchAgents").iterdir())
    assert [agent.name for agent in agents] == [
        "com.msrl.dotfiles.clean-downloads.plist",
        "com.msrl.dotfiles.docker-prune.plist",
        "com.msrl.dotfiles.ssh-add.plist",
        "com.msrl.emacs.plist",
    ]
    for agent in agents:
        definition = cast("LaunchAgent", plistlib.loads(agent.read_bytes()))
        assert definition["Label"] == agent.name.removesuffix(".plist")
        program = Path(definition["ProgramArguments"][0])
        if program.parent not in {Path("/usr/bin"), Path("/opt/homebrew/bin")}:
            assert program.parent == chezmoi.home / "bin"
            assert os.access(program, os.X_OK)
        for log in (definition["StandardOutPath"], definition["StandardErrorPath"]):
            assert Path(log).parent == chezmoi.home / "Library/Logs"


@pytest.mark.parametrize("gateway", [False, True])
def test_a_gateway_guest_gets_no_push_rule(chezmoi: Chezmoi, *, gateway: bool) -> None:
    marker = chezmoi.root / "cog-gateway"
    if gateway:
        _ = marker.write_text("cloudflare\n")
    ignore = chezmoi.source / "home/.chezmoiignore"
    text = ignore.read_text()
    assert text.count('"/etc/cog-gateway"') == 1
    _ = ignore.write_text(text.replace("/etc/cog-gateway", str(marker)))
    rule = chezmoi.home / ".codex/rules/no-push.rules"
    _ = chezmoi.run("apply")
    assert rule.exists() != gateway
    assert (chezmoi.home / ".codex/rules/protect-repositories.rules").exists()


def test_source_edits_apply_and_destination_edits_are_protected(
    chezmoi: Chezmoi,
) -> None:
    _ = chezmoi.run("apply")
    source = chezmoi.source / "home/dot_config/bat/config"
    updated = source.read_text().replace("--style=plain", "--style=numbers")
    _ = source.write_text(updated)
    assert "--style=numbers" in chezmoi.run("diff").stdout
    _ = chezmoi.run("apply")
    target = chezmoi.home / ".config/bat/config"
    assert target.read_text() == updated
    local = updated + "\n--paging=never\n"
    _ = target.write_text(local)
    assert "--paging=never" in chezmoi.run("diff").stdout
    assert chezmoi.run("apply", check=False).returncode != 0
    assert target.read_text() == local
    _ = chezmoi.run("re-add", str(target))
    assert source.read_text() == local
    _ = chezmoi.run("apply")
    _ = chezmoi.run("verify")


def test_first_apply_preserves_a_conflicting_existing_file(chezmoi: Chezmoi) -> None:
    target = chezmoi.home / ".gitconfig"
    local = "[user]\n\temail = work@example.com\n"
    _ = target.write_text(local)
    assert chezmoi.run("apply", check=False).returncode != 0
    assert target.read_text() == local


@pytest.mark.parametrize("applied_before", [False, True])
def test_apply_keeps_a_file_in_zsh_d_that_it_did_not_install(
    chezmoi: Chezmoi, *, applied_before: bool
) -> None:
    if applied_before:
        _ = chezmoi.run("apply")
    stray = chezmoi.home / ".zsh.d/stray.zsh"
    stray.parent.mkdir(exist_ok=True)
    _ = stray.write_text("print stray\n")
    assert chezmoi.run("apply", check=False).returncode != 0
    assert stray.read_text() == "print stray\n"
    stray.unlink()
    _ = chezmoi.run("apply")
    _ = chezmoi.run("verify")


def test_a_module_deleted_from_the_source_leaves_zsh_d(chezmoi: Chezmoi) -> None:
    _ = chezmoi.run("apply")
    (chezmoi.source / "home/exact_dot_zsh.d/gcl.zsh").unlink()
    _ = chezmoi.run("apply")
    assert not (chezmoi.home / ".zsh.d/gcl.zsh").exists()
    assert (chezmoi.home / ".zsh.d/wt.zsh").exists()


LOGIN_SHELL_GUARD = "if [[ $login_shell != /usr/bin/zsh ]]; then"


def test_debians_zsh_is_the_login_shell_once_chezmoi_has_applied() -> None:
    chsh = find(r'^\s+sudo chsh -s /usr/bin/zsh "\$user"$')
    playwright = find(r"^\s+add_user_mcp_server playwright npx @playwright/mcp@latest ")
    assert openers(playwright) == [MACOS_GUARD]
    linux = find(r"^else$", playwright)
    assert openers(chsh) == [LOGIN_SHELL_GUARD, "else"]
    assert linux < find(r"^\s+sudo -v$", linux) < chsh < find(r"^fi$", linux)
    assert find(r"^if ! chezmoi ") < chsh
    assert sum("chsh" in line for _, line in code_lines()) == 1


@pytest.mark.parametrize(
    ("current", "changed"), [("/bin/bash", True), ("/usr/bin/zsh", False)]
)
def test_login_shell_changes_with_sudo_only_when_needed(
    tmp_path: Path, current: str, *, changed: bool
) -> None:
    start = find(r"^\s+login_shell=\$\(getent ")
    end = find(r"^\s+fi$", start)
    log = tmp_path / "log"
    stubs = (
        'getent() { echo "$2:x:1000:1000::/home/$2:$LOGIN_SHELL"; }\n'
        'sudo() { printf \'%s\\n\' "$*" >>"$LOG"; }\n'
    )
    script = "\n".join(["set -euo pipefail", stubs, *LINES[start : end + 1]])
    result = subprocess.run(
        ["/bin/bash", "-c", script],
        env={
            "PATH": os.environ["PATH"],
            "user": "alice",
            "LOGIN_SHELL": current,
            "LOG": str(log),
        },
        stdin=subprocess.DEVNULL,
        capture_output=True,
        text=True,
        timeout=30,
        check=False,
    )
    assert result.returncode == 0, result.stderr
    calls = log.read_text().splitlines() if log.exists() else []
    assert calls == (["chsh -s /usr/bin/zsh alice"] if changed else [])


def remove_skeleton_copies(home: Path, skel: Path) -> None:
    guard = find(rf"^{re.escape(LINUX_GUARD)}$", find(r"^brew update$"))
    assert guard < find(r"^brew install chezmoi$")
    script = "\n".join(["set -euo pipefail", LINES[guard], *block(guard), "fi"])
    assert script.count("/etc/skel/") == 1
    result = subprocess.run(
        ["/bin/bash", "-c", script.replace("/etc/skel", str(skel))],
        env={"PATH": os.environ["PATH"], "HOME": str(home), "os": "linux"},
        stdin=subprocess.DEVNULL,
        capture_output=True,
        text=True,
        timeout=30,
        check=False,
    )
    assert result.returncode == 0, result.stderr


LIMA_BLOCK = (
    "# Lima BEGIN\n"
    "# Make sure iptables and mount.fuse3 are available\n"
    'PATH="$PATH:/usr/sbin:/sbin"\n'
    "export PATH\n"
    "# Lima END\n"
)


@pytest.mark.parametrize("machine", ["debian", "lima"])
def test_debian_skeleton_copies_give_way_to_the_managed_files(
    chezmoi: Chezmoi, machine: str
) -> None:
    skel = chezmoi.root / "skel"
    skel.mkdir()
    for name in (".bash_logout", ".bashrc", ".profile"):
        _ = (skel / name).write_text(f"# skeleton {name}\n")
        _ = shutil.copyfile(skel / name, chezmoi.home / name)
    started = [".bashrc", ".profile"]
    if machine == "lima":
        for name in (".bashrc", ".profile", ".zshrc"):
            with (chezmoi.home / name).open("a") as startup_file:
                _ = startup_file.write(LIMA_BLOCK)
        started.append(".zshrc")
    assert chezmoi.run("apply", check=False).returncode != 0
    remove_skeleton_copies(chezmoi.home, skel)
    assert (chezmoi.home / ".bash_logout").exists()
    _ = chezmoi.run("apply")
    for name in started:
        source = chezmoi.source / "home" / f"dot_{name.removeprefix('.')}"
        assert (chezmoi.home / name).read_bytes() == source.read_bytes()


@pytest.mark.parametrize(
    "kind",
    ["edited", "symlink", "no skeleton", "edited with Lima", "unterminated Lima"],
)
def test_a_file_that_is_not_the_skeleton_copy_stays(tmp_path: Path, kind: str) -> None:
    home = tmp_path / "home"
    skel = tmp_path / "skel"
    home.mkdir()
    skel.mkdir()
    target = home / ".profile"
    local = "# skeleton\nPATH=$HOME/bin:$PATH\n"
    if kind == "edited with Lima":
        local = local.replace("PATH=", LIMA_BLOCK + "PATH=")
    if kind == "unterminated Lima":
        local = local.replace("PATH=", "# Lima BEGIN\nPATH=")
    if kind != "no skeleton":
        _ = (skel / ".profile").write_text("# skeleton\n")
    if kind == "symlink":
        target.symlink_to(skel / ".profile")
    else:
        _ = target.write_text(local)
    remove_skeleton_copies(home, skel)
    assert target.is_symlink() == (kind == "symlink")
    assert target.read_text() == ("# skeleton\n" if kind == "symlink" else local)


@pytest.mark.parametrize("blocks", [0, 1, 2])
def test_a_file_of_only_lima_blocks_goes_where_a_skeleton_exists(
    tmp_path: Path, blocks: int
) -> None:
    home = tmp_path / "home"
    skel = tmp_path / "skel"
    home.mkdir()
    skel.mkdir()
    _ = (skel / ".profile").write_text("# skeleton\n")
    target = home / ".profile"
    _ = target.write_text(LIMA_BLOCK * blocks)
    remove_skeleton_copies(home, skel)
    assert not target.exists()


@pytest.mark.parametrize("name", ["dot_bashrc", "dot_profile", "dot_zshrc"])
def test_lima_leaves_the_managed_startup_files_alone(name: str) -> None:
    assert "# Lima BEGIN" in (REPO / "home" / name).read_text()


@pytest.mark.parametrize("failure", ["", "conflict", "template"])
def test_provision_chezmoi_apply_reports_failures(
    chezmoi: Chezmoi, failure: str
) -> None:
    target = chezmoi.home / ".gitconfig"
    local = "[user]\n\temail = work@example.com\n"
    if failure == "conflict":
        _ = target.write_text(local)
    elif failure == "template":
        template = chezmoi.source / "home/dot_gitconfig.tmpl"
        _ = template.write_text(template.read_text() + '{{ fail "template failure" }}')
    start = find(r"^if ! chezmoi ")
    snippet = "\n".join([LINES[start], *block(start), "fi"])
    result = subprocess.run(
        ["/bin/bash", "-c", f"set -euo pipefail\n{snippet}\necho finished"],
        env=chezmoi.env | {"dotfiles_root": str(chezmoi.source)},
        stdin=subprocess.DEVNULL,
        capture_output=True,
        text=True,
        timeout=30,
        check=False,
    )
    if failure:
        assert result.returncode == 1
        assert "chezmoi apply failed" in result.stderr
        assert "make diff" in result.stderr
        assert "README.md" in result.stderr
        assert "finished" not in result.stdout
        if failure == "conflict":
            assert target.read_text() == local
    else:
        assert result.returncode == 0, result.stderr
        assert "finished" in result.stdout
        assert target.exists()


MODEL_PRICING_HARNESS = r"""
set -euo pipefail
umask 077
source "$1"
sudo() {
    printf '%s\n' "$*" >>"$SUDO_LOG"
    "$@"
}
macos_claude_model_pricing
"""


def run_model_pricing(tmp_path: Path) -> tuple[Path, list[str]]:
    managed = tmp_path / "ClaudeCode" / "managed-settings.d"
    script = tmp_path / "macos.sh"
    _ = script.write_text(
        MACOS.read_text().replace(
            "/Library/Application Support/ClaudeCode/managed-settings.d",
            str(managed),
        )
    )
    log = tmp_path / "sudo.log"
    _ = subprocess.run(
        ["/bin/bash", "-c", MODEL_PRICING_HARNESS, "bash", str(script)],
        cwd=REPO,
        env={"PATH": "/usr/bin:/bin", "SUDO_LOG": str(log)},
        capture_output=True,
        text=True,
        check=True,
        timeout=15,
    )
    calls = log.read_text().splitlines() if log.exists() else []
    _ = log.unlink(missing_ok=True)
    return managed / "50-model-pricing.json", calls


def test_model_pricing_is_installed_once_with_sudo(tmp_path: Path) -> None:
    installed, calls = run_model_pricing(tmp_path)
    source = REPO / "provision" / "claude-model-pricing.json"
    assert installed.read_bytes() == source.read_bytes()
    assert installed.stat().st_mode & 0o777 == 0o644
    assert [call.split()[:2] for call in calls] == [
        ["install", "-d"],
        ["install", "-m"],
    ]
    assert calls[0] == f"install -d -m 755 {installed.parent.parent} {installed.parent}"
    assert installed.parent.stat().st_mode & 0o777 == 0o755
    assert installed.parent.parent.stat().st_mode & 0o777 == 0o755
    _, calls = run_model_pricing(tmp_path)
    assert calls == []
    _ = installed.write_text("{}\n")
    _, calls = run_model_pricing(tmp_path)
    assert len(calls) == 2
    assert installed.read_bytes() == source.read_bytes()


def test_ci_and_the_linux_test_image_install_the_one_pinned_cf() -> None:
    version = (REPO / "tools/cf-version").read_text()
    assert re.fullmatch(r"\d+\.\d+\.\d+(-[0-9A-Za-z.]+)?\n", version)
    dockerfile = (REPO / "tools/linux-test.Dockerfile").read_text()
    assert '"cf@$(cat tools/cf-version)"' in dockerfile
    ci_tools = (REPO / "tools/install_ci_tools.sh").read_text()
    assert re.findall(r"^cf_version=.*$", ci_tools, re.MULTILINE) == [
        'cf_version=$(<"$(dirname "${BASH_SOURCE[0]}")/cf-version")'
    ]


@pytest.mark.parametrize(
    ("dropped", "have_brew", "called"),
    [("dev", "1", True), ("", "1", False), ("dev", "0", False)],
)
def test_dropped_packages_are_removed_before_the_selection_is_saved(
    tmp_path: Path, dropped: str, have_brew: str, *, called: bool
) -> None:
    guard = find(r"^if \[\[ -n \$modules_dropped && \$have_brew -eq 1 \]\]; then$")
    body = block(guard)
    assert find(r"^if \[\[ \$modules_status -ne 0 \]\]; then$") < guard
    assert guard + len(body) + 2 == find(r"^modules_persist ")
    brew = tmp_path / "homebrew/bin/brew"
    brew.parent.mkdir(parents=True)
    _ = brew.write_text('#!/bin/sh\n[ "$*" = "--prefix rustup" ] && echo /rustup\n')
    brew.chmod(0o755)
    log = tmp_path / "log"
    lines = "\n".join(body)
    script = f"""set -euo pipefail
modules_dropped={dropped} have_brew={have_brew} brew_found={brew}
modules_selection= dotfiles_root=/repo
dropped_packages_remove() {{
    printf '%s %s %s\\n' "$HOMEBREW_DOTFILES_BREW_MODULES" "$PATH" "$*" >{log}
}}
{LINES[guard]}
{lines}
fi
"""
    result = subprocess.run(
        ["/bin/bash", "-c", script],
        env={"PATH": "/usr/bin:/bin"},
        capture_output=True,
        text=True,
        check=False,
        timeout=10,
    )
    assert result.returncode == 0, result.stderr
    if called:
        path = f"{brew.parent}:/rustup/bin:/usr/bin:/bin"
        assert log.read_text() == f"none {path} /repo/brew dev\n"
    else:
        assert not log.exists()
