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

import json
import os
import pty
import select
import shlex
import shutil
import signal
import subprocess
import sys
import time
from contextlib import suppress
from pathlib import Path
from typing import TYPE_CHECKING, cast, final

import pytest

if TYPE_CHECKING:
    from collections.abc import Iterator

REPO = Path(__file__).resolve().parents[1]
ZSH = shutil.which("zsh") or ""
DEFER = Path(
    os.environ.get("ZSH_DEFER_DIR", str(Path.home() / ".local/share/zsh-defer"))
)
HAS_DEFER = (DEFER / "zsh-defer.plugin.zsh").is_file()
# An upper bound on a hung shell, not a speed requirement: a loaded host runs
# these tests many times slower.
TIMEOUT = 60

pytestmark = pytest.mark.skipif(not ZSH, reason="zsh is required")
needs_defer = pytest.mark.skipif(
    not HAS_DEFER, reason="install zsh-defer or set ZSH_DEFER_DIR"
)

BASE_ZSH = """
setopt auto_cd auto_pushd share_history prompt_subst
bindkey -e
compdef _files 'command with spaces'
"""

PLUGINS = {
    "direnv": "export STARTUP_TEST_ENV=ready",
    "gcloud": "compdef _files cloud-test",
    "starship": "PROMPT='startup> '; RPROMPT='unused'",
    "aws": "compdef _files aws-test",
    # Inject a command between queued plugins, without depending on
    # wall-clock timing or the speed of the machine running the test.
    "colorize": """
if [[ -n ${zsh_defer_options+x} ]]; then
    {
        print colorize-waiting >> "$ZDOTDIR/events"
        while [[ ! -f "$ZDOTDIR/continue" ]]; do sleep 0.01; done
    } always {
        print colorize-unwound >> "$ZDOTDIR/events"
    }
fi
""",
    "docker": "compdef _files docker-test",
    "emacs": ":",
    "fzf": """
_test_fzf() { :; }
zle -N fzf-completion _test_fzf
bindkey '^I' fzf-completion
""",
    "fzf-tab": """
[[ $(bindkey '^I') == *' fzf-completion' ]] || print BAD-FZF-ORDER >> "$ZDOTDIR/events"
zle -A fzf-completion fzf-tab-complete
bindkey '^I' fzf-tab-complete
""",
    "git": "alias gc='git commit'; alias gcl='git clone'; compdef _files git-test",
    "git-auto-fetch": 'git-fetch-all() { print FETCH >> "$ZDOTDIR/events"; }',
    "git-prompt-watcher": """
_stop_git_watcher() { :; }
_check_git_repo_change() { :; }
_git_prompt_watcher_exit() { :; }
chpwd_functions+=(_check_git_repo_change)
zshexit_functions+=(_git_prompt_watcher_exit)
TRAPUSR1() { print SIGNAL >> "$ZDOTDIR/events"; }
""",
    "kubectl": "compdef _files kubectl-test",
    "zoxide": 'j() { builtin cd -- "$@"; }',
}

ZSHRC = f"""
source {shlex.quote(str(REPO / "home/dot_zshrc"))}
_test_snapshot() {{
    local -A snapshot_comps
    (( ${{+_comps}} )) && snapshot_comps=("${{(@kv)_comps}}")
    local -a state=(
        "$1" "pending=${{_startup_pending:-0}}" "env=${{STARTUP_TEST_ENV-}}"
        "gc=${{aliases[gc]-}}" "gcl_alias=${{+aliases[gcl]}}"
        "gcl=${{+functions[gcl]}}" "md_alias=${{+aliases[md]}}"
        "md=${{+functions[md]}}" "wt=${{snapshot_comps[wt]-}}"
        "space=${{snapshot_comps[command with spaces]-}}"
        "cloud=${{snapshot_comps[cloud-test]-}}"
        "tab=$(bindkey '^I')" "trap=${{+functions[TRAPUSR1]}}"
        "j=${{+functions[j]}}" "cwd=$PWD"
    )
    print -r -- "${{(j: :)state}}" >> "$ZDOTDIR/events"
}}
_test_done() {{ _test_snapshot done; }}
if (( ${{_startup_pending:-0}} )); then
    zsh-defer -a _test_done
else
    _test_done
fi
"""


@final
class Shell:
    """A home with a fake oh-my-zsh, and the interactive zsh started in it."""

    def __init__(self, home: Path) -> None:
        self.home = home
        self.events = home / "events"
        self.output = bytearray()
        self.pid = 0
        self.fd = -1
        # The stubs record these, so a failing assertion would print the
        # developer's own credentials.
        self.env = {
            name: value
            for name, value in os.environ.items()
            if name not in {*PROVIDER_NAMES, *CLOUDFLARE_NAMES, *PROXY_NAMES}
        }
        self.env.update(
            HOME=str(home),
            ZDOTDIR=str(home),
            XDG_CACHE_HOME=str(home / "cache"),
            ZSH_DEFER_DIR=str(DEFER),
            TERM="xterm-256color",
            TERM_PROGRAM="startup-test",
        )
        for name in (
            "FPATH",
            "ZSH_CUSTOM",
            "ZSH_CACHE_DIR",
            "ZSH_COMPDUMP",
            "STARSHIP_CONFIG",
            "__CF_USER_TEXT_ENCODING",
            "EDITOR",
            "GPG_TTY",
            "HOMEBREW_PREFIX",
            "TMUX",
            "VIRTUAL_ENV",
        ):
            _ = self.env.pop(name, None)
        # A git hook exports GIT_DIR and GIT_INDEX_FILE, which would aim this
        # fixture's git commands at the repository that the hook belongs to.
        for name in [name for name in self.env if name.startswith("GIT_")]:
            del self.env[name]
        for name in [name for name in self.env if name.startswith("ANTHROPIC_")]:
            del self.env[name]
        for name in [name for name in self.env if name.startswith("CLAUDE_CODE_USE_")]:
            del self.env[name]
        self.set_ostype(None)
        (home / ".zsh.d").symlink_to(
            REPO / "home/exact_dot_zsh.d", target_is_directory=True
        )
        self.write(".oh-my-zsh/lib/base.zsh", BASE_ZSH)
        for name, body in PLUGINS.items():
            self.write(
                f".oh-my-zsh/plugins/{name}/{name}.plugin.zsh",
                f'print load:{name} >> "$ZDOTDIR/events"\n{body}\n',
            )
        self.write(".zshrc", ZSHRC)

    def write(self, relative: str, content: str) -> None:
        target = self.home / relative
        target.parent.mkdir(parents=True, exist_ok=True)
        _ = target.write_text(content)

    def set_ostype(self, ostype: str | None) -> None:
        # zsh assigns OSTYPE before it reads any startup file, so only a
        # startup file can make it report another system.
        lines = ['HISTFILE="$ZDOTDIR/history"']
        if ostype:
            lines.append(f"OSTYPE={ostype}")
        self.write(".zshenv", "\n".join(lines) + "\n")

    def use_homebrew(self) -> Path:
        prefix = self.home / "brew"
        self.env["HOMEBREW_PREFIX"] = str(prefix)
        tomorrow = time.time() + 86400
        for name in ("brew-shellenv", "brew-shellenv-intel", "brew-shellenv-linux"):
            self.write(
                f"cache/zsh/{name}",
                f"export HOMEBREW_PREFIX={shlex.quote(str(prefix))}\n",
            )
            os.utime(self.home / "cache/zsh" / name, (tomorrow, tomorrow))
        return prefix

    def close(self) -> None:
        if self.pid:
            with suppress(ProcessLookupError):
                os.kill(self.pid, signal.SIGKILL)
        # Release the master before reaping: a killed shell can stay stuck
        # exiting for as long as the pty master is open, and so would waitpid.
        if self.fd >= 0:
            os.close(self.fd)
            self.fd = -1
        if self.pid:
            _ = os.waitpid(self.pid, 0)
            self.pid = 0

    def start(self, first_command: str = "_test_snapshot first\n") -> None:
        self.pid, self.fd = pty.fork()
        if self.pid == 0:
            os.chdir(self.home)
            os.execve(ZSH, [ZSH, "-i"], self.env)  # noqa: S606 -- test shell
        _ = os.write(self.fd, first_command.encode())

    def wait_for(self, prefix: str, count: int = 1) -> str:
        deadline = time.monotonic() + TIMEOUT
        while time.monotonic() < deadline:
            if select.select([self.fd], [], [], 0.02)[0]:
                try:
                    self.output.extend(os.read(self.fd, 65536))
                except OSError:
                    break
            records = self.events.read_text() if self.events.exists() else ""
            if sum(line.startswith(prefix) for line in records.splitlines()) >= count:
                return records
        output = self.output[:4000].decode(errors="replace")
        message = f"No {prefix!r} event; output: {output}"
        raise AssertionError(message)

    def run(self, command: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [ZSH, "-ic", command],
            env=self.env,
            cwd=self.home,
            capture_output=True,
            text=True,
            timeout=TIMEOUT,
            check=False,
        )

    def run_command(self, command: str) -> str:
        result = self.run(command)
        assert result.returncode == 0, result.stderr
        return result.stdout.strip()

    def git(self, *args: str) -> None:
        _ = subprocess.run(
            [
                "git",
                "-C",
                str(self.home / ".oh-my-zsh"),
                "-c",
                "user.name=Startup Test",
                "-c",
                "user.email=startup@example.invalid",
                "-c",
                "commit.gpgsign=false",
                "-c",
                "core.hooksPath=/dev/null",
                *args,
            ],
            env=self.env,
            capture_output=True,
            text=True,
            check=True,
        )


def assert_complete(record: str) -> None:
    for expected in (
        "pending=0",
        "env=ready",
        "gc=gcloud",
        "gcl_alias=0",
        "gcl=1",
        "md_alias=0",
        "md=1",
        "wt=_wt",
        "space=_files",
        "cloud=_files",
        'tab="^I" fzf-tab-complete',
        "trap=1",
        "j=1",
    ):
        assert expected in record


@pytest.fixture
def shell(tmp_path: Path) -> Iterator[Shell]:
    shell = Shell(tmp_path.resolve())
    yield shell
    shell.close()


@needs_defer
def test_commands_run_before_and_between_plugin_loads(shell: Shell) -> None:
    shell.start('j "$ZDOTDIR/.oh-my-zsh"; _test_snapshot first\n')
    _ = shell.wait_for("first ")
    _ = shell.wait_for("colorize-waiting")
    _ = os.write(shell.fd, b"_test_snapshot midway\n")
    (shell.home / "continue").touch()
    _ = shell.wait_for("done ")
    records = shell.wait_for("midway ").splitlines()
    first = next(line for line in records if line.startswith("first "))
    midway = next(line for line in records if line.startswith("midway "))
    assert "pending=1" in first
    assert "env=ready" in first
    assert "gc=gcloud" in first
    assert f"cwd={shell.home / '.oh-my-zsh'}" in first
    assert records.index(first) < records.index("load:aws")
    assert records.index(first) < records.index("load:gcloud")
    assert records.index("load:colorize") < records.index(midway)
    assert records.index(midway) < records.index("load:docker"), records
    assert "pending=1" in midway
    assert "BAD-FZF-ORDER" not in records
    assert records.count("FETCH") == 1
    assert records.count("load:zoxide") == 1
    assert_complete(next(line for line in records if line.startswith("done ")))
    # Check the trap after returning from the deferred loader's scope.
    _ = os.write(shell.fd, b"kill -USR1 $$; _test_snapshot after\n")
    later = shell.wait_for("after ")
    assert "SIGNAL\n" in later
    assert_complete(
        next(line for line in later.splitlines() if line.startswith("after "))
    )


@needs_defer
def test_resourcing_pending_and_completed_startup(shell: Shell) -> None:
    (shell.home / "continue").touch()
    shell.start('source "$ZDOTDIR/.zshrc"\n')
    records = shell.wait_for("done ", 2)
    assert records.splitlines().count("load:git") == 1
    _ = os.write(shell.fd, b'source "$ZDOTDIR/.zshrc"\n')
    records = shell.wait_for("done ", 3)
    assert records.splitlines().count("load:git") == 2
    assert_complete(
        [line for line in records.splitlines() if line.startswith("done ")][-1]
    )
    command = "print hooks:${(M)chpwd_functions:#_check_git_repo_change}"
    command += ' >> "$ZDOTDIR/events"\n'
    _ = os.write(shell.fd, command.encode())
    records = shell.wait_for("hooks:")
    assert "hooks:_check_git_repo_change\n" in records


@needs_defer
def test_resourcing_recovers_interrupted_startup(shell: Shell) -> None:
    shell.start()
    _ = shell.wait_for("colorize-waiting")
    # Interrupt a task after the scheduler has removed its fd handler.
    # Send SIGINT directly, independent of ZLE's terminal signal mode.
    os.kill(shell.pid, signal.SIGINT)
    _ = shell.wait_for("colorize-unwound")
    # Finish discarding the interrupted line before the next command.
    _ = os.write(shell.fd, b"\n_test_snapshot interrupted\n")
    records = shell.wait_for("interrupted ")
    interrupted = next(
        line for line in records.splitlines() if line.startswith("interrupted ")
    )
    assert "pending=1" in interrupted
    assert "load:docker\n" not in records
    (shell.home / "continue").touch()
    _ = os.write(shell.fd, b'source "$ZDOTDIR/.zshrc"\n')
    lines = shell.wait_for("done ", 2).splitlines()
    assert_complete(next(line for line in lines if line.startswith("done ")))
    # Retry the interrupted task without replaying completed plugins or
    # duplicating the remaining queue.
    assert lines.count("load:aws") == 1
    assert lines.count("load:colorize") == 2
    assert lines.count("load:docker") == 1
    assert lines.count("load:git") == 1


def test_omz_revision_invalidates_completion_registrations(shell: Shell) -> None:
    omz = shell.home / ".oh-my-zsh"
    shell.write(".oh-my-zsh/completions/_old_test", "#compdef update-test\n")
    shell.git("init", "-q")
    shell.git("add", ".")
    shell.git("commit", "-qm", "Initial completion")
    query = 'print -r -- "${_comps[update-test]-missing}"'
    assert shell.run_command(query) == "_old_test"
    dump = next(shell.home.glob(".zcompdump-*"))
    initial_mtime = dump.stat().st_mtime_ns
    assert shell.run_command(query) == "_old_test"
    assert dump.stat().st_mtime_ns == initial_mtime

    # Both the fpath and completion file count remain unchanged.
    _ = (omz / "completions/_old_test").rename(omz / "completions/_new_test")
    shell.git("add", "-A")
    shell.git("commit", "-qm", "Rename completion function")
    assert shell.run_command(query) == "_new_test"

    shell.write(".oh-my-zsh/completions/_new_test", "#compdef renamed-test\n")
    shell.git("add", "-A")
    shell.git("commit", "-qm", "Change completion registration")
    assert shell.run_command(query) == "missing"
    query = 'print -r -- "${_comps[renamed-test]-missing}"'
    assert shell.run_command(query) == "_new_test"


def test_completion_security_handler_follows_compinit_audit(shell: Shell) -> None:
    shell.write(
        ".oh-my-zsh/lib/compfix.zsh",
        'handle_completion_insecurities() { print compfix >> "$ZDOTDIR/events"; }',
    )
    shell.write(".oh-my-zsh/custom/functions/_audit_test", "#compdef audit-test\n")
    completion_dir = shell.home / ".oh-my-zsh/custom/functions"
    completion_dir.chmod(0o777)  # Intentionally insecure fixture.
    query = 'print -r -- "${_comps[audit-test]-missing}"'
    assert shell.run_command(query) == "missing"
    assert shell.events.read_text().splitlines().count("compfix") == 1

    # Fix permissions and re-source in the same shell, so the flag from
    # the first audit must be reset before running the second one.
    shell.events.unlink()
    command = f"chmod 755 {shlex.quote(str(completion_dir))}; "
    command += 'source "$ZDOTDIR/.zshrc"; ' + query
    assert shell.run_command(command) == "_audit_test"
    assert shell.events.read_text().splitlines().count("compfix") == 1


def test_command_string_initializes_synchronously(shell: Shell) -> None:
    _ = shell.run_command("_test_snapshot command")
    records = shell.events.read_text().splitlines()
    assert_complete(next(line for line in records if line.startswith("command ")))
    assert "BAD-FZF-ORDER" not in records


def test_missing_scheduler_falls_back_to_synchronous_startup(shell: Shell) -> None:
    shell.env["ZSH_DEFER_DIR"] = str(shell.home / "missing-defer")
    shell.start()
    records = shell.wait_for("first ").splitlines()
    assert_complete(next(line for line in records if line.startswith("first ")))


LINUX = "linux-gnu"
DARWIN = "darwin25.4.0"
# A variable that a child process cannot see is not exported, whatever the shell
# itself holds, so these tests read variables through a child process.
PRINTENV = "/usr/bin/printenv"

EMACS_ALIASES = """
alias emacs="plugin-launcher --no-wait"
alias e=emacs
alias te="plugin-launcher -nw"
"""

CACHE_SCENARIO = """
_t_watch="$ZDOTDIR/watch"
_t_cache="$XDG_CACHE_HOME/zsh/ctime-test"
_t_builds=0
_t_build() { (( ++_t_builds )); print built; }
_t_step() {
    _startup_cached ctime-test "$_t_watch" -- _t_build >/dev/null
    print -r -- "$1 builds=$_t_builds" >> "$ZDOTDIR/events"
}
: > "$_t_watch"
command touch -t 200001010000 "$_t_watch"
_t_step missing
command touch -t 209901010000 "$_t_cache"
_t_step newer
command touch -t 202001010000 "$_t_cache"
_t_step older
"""


AFTER_ZSHRC = """
print -r -- "status=$? helper=${+functions[_startup_source]}" >> "$ZDOTDIR/events"
"""

CLIPBOARD_STATE = 'print -rl -- "$aliases[e]" "$+functions[pc]" "$+aliases[pc]"'


def executable(path: Path, content: str) -> None:
    _ = path.write_text(content)
    path.chmod(0o755)


def test_missing_omz_libraries_end_startup_with_a_message(shell: Shell) -> None:
    (shell.home / ".oh-my-zsh/lib/base.zsh").unlink()
    zshrc = shlex.quote(str(REPO / "home/dot_zshrc"))
    shell.write(".zshrc", f"source {zshrc}\n{AFTER_ZSHRC}")
    result = shell.run("print -r -- shell-survived")
    assert result.returncode == 0, result.stderr
    assert result.stdout.strip() == "shell-survived"
    assert f"zshrc: no oh-my-zsh libraries in {shell.home}/.oh-my-zsh/lib" in (
        result.stderr
    )
    assert shell.events.read_text() == "status=1 helper=0\n"


def test_cached_output_is_rebuilt_when_a_watch_changes_status(shell: Shell) -> None:
    shell.write(".oh-my-zsh/plugins/emacs/emacs.plugin.zsh", CACHE_SCENARIO)
    _ = shell.run_command("true")
    records = shell.events.read_text().splitlines()
    steps = [line for line in records if " builds=" in line]
    # The watch's modification time predates every cache state; only its
    # status-change time, which is the moment of the touch, is recent.
    assert steps == ["missing builds=1", "newer builds=1", "older builds=2"]


def test_generated_completions_are_registered_without_running_their_tools(
    shell: Shell,
) -> None:
    completions = shell.home / "cache/oh-my-zsh/completions"
    completions.mkdir(parents=True)
    (shell.home / "bin").mkdir()
    for name in ("cf", "fakecli"):
        shell.write(
            f"cache/oh-my-zsh/completions/_{name}",
            f"#compdef {name}\n_{name}() {{ :; }}\n",
        )
        executable(
            shell.home / f"bin/{name}", f'#!/bin/sh\necho {name} >> "$ZDOTDIR/calls"\n'
        )
    result = shell.run('print -r -- "${_comps[cf]-missing} ${_comps[fakecli]-missing}"')
    assert result.returncode == 0, result.stderr
    assert result.stdout.strip() == "_cf _fakecli"
    assert not (shell.home / "calls").exists()


def test_swapping_generated_completions_updates_their_registrations(
    shell: Shell,
) -> None:
    completions = shell.home / "cache/oh-my-zsh/completions"
    shell.write("cache/oh-my-zsh/completions/_fakecli", "#compdef fakecli\n")
    query = 'print -r -- "${_comps[cf]-missing} ${_comps[fakecli]-missing}"'
    assert shell.run_command(query) == "missing _fakecli"

    # Provisioning that swaps one tool's completion for another's leaves the
    # number of completion files, which compinit compares, unchanged.
    (completions / "_fakecli").unlink()
    shell.write("cache/oh-my-zsh/completions/_cf", "#compdef cf\n")
    assert shell.run_command(query) == "_cf missing"


@pytest.mark.parametrize(
    ("ostype", "probed"),
    [(None, sys.platform == "linux"), (DARWIN, False), (LINUX, True)],
)
def test_linuxbrew_is_probed_only_on_linux(
    shell: Shell, ostype: str | None, *, probed: bool
) -> None:
    shell.set_ostype(ostype)
    # The trace prints PATH, which names Linuxbrew on a Linux host that has it.
    path = ":".join(
        entry
        for entry in shell.env["PATH"].split(":")
        if not entry.startswith("/home/linuxbrew")
    )
    result = subprocess.run(
        [ZSH, "-ixc", ":"],
        env={**shell.env, "PATH": path},
        cwd=shell.home,
        stdin=subprocess.DEVNULL,
        capture_output=True,
        text=True,
        timeout=TIMEOUT,
        check=False,
    )
    assert result.returncode == 0, result.stderr
    assert ("/home/linuxbrew" in result.stderr) is probed


def test_local_bin_is_on_path_only_on_linux(shell: Shell) -> None:
    home = str(shell.home)
    shell.set_ostype(LINUX)
    entries = shell.run_command("print -rl -- $path").splitlines()
    assert entries[:2] == [f"{home}/bin", f"{home}/.local/bin"]
    shell.set_ostype(DARWIN)
    entries = shell.run_command("print -rl -- $path").splitlines()
    assert entries[0] == f"{home}/bin"
    assert f"{home}/.local/bin" not in entries


@pytest.mark.parametrize(
    ("ostype", "editor", "encoding"),
    [
        (LINUX, "emacsclient --tty --alternate-editor=", "unset"),
        (
            DARWIN,
            "{home}/.oh-my-zsh/plugins/emacs/emacsclient.sh --create-frame",
            f"{os.getuid()}:134217984:134217984",
        ),
    ],
)
def test_editor_and_text_encoding_follow_the_system(
    shell: Shell, ostype: str, editor: str, encoding: str
) -> None:
    shell.set_ostype(ostype)
    values = shell.run_command(
        f"{PRINTENV} EDITOR; {PRINTENV} __CF_USER_TEXT_ENCODING || print unset"
    ).splitlines()
    assert values == [editor.format(home=shell.home), encoding]


def test_visual_follows_editor_on_linux(shell: Shell) -> None:
    shell.set_ostype(LINUX)
    shell.env["VISUAL"] = "vi"  # What .profile exports in every login shell.
    values = shell.run_command(f"{PRINTENV} EDITOR; {PRINTENV} VISUAL").splitlines()
    assert values == ["emacsclient --tty --alternate-editor="] * 2


@pytest.mark.parametrize(
    ("ostype", "token", "expected"),
    [
        (LINUX, "oauth-token-value", "oauth-token-value"),
        (LINUX, None, "unset"),
        (DARWIN, "oauth-token-value", "unset"),
    ],
)
def test_claude_token_is_exported_from_its_file_only_on_linux(
    shell: Shell, ostype: str, token: str | None, expected: str
) -> None:
    shell.set_ostype(ostype)
    if token is not None:
        shell.write(".config/secrets/CLAUDE_CODE_OAUTH_TOKEN", token + "\n")
    value = shell.run_command(f"{PRINTENV} CLAUDE_CODE_OAUTH_TOKEN || print unset")
    assert value == expected


def test_claude_token_stays_out_of_a_startup_trace(shell: Shell) -> None:
    shell.set_ostype(LINUX)
    shell.write(".config/secrets/CLAUDE_CODE_OAUTH_TOKEN", "oauth-token-value\n")
    result = subprocess.run(
        [ZSH, "-xic", f"{PRINTENV} CLAUDE_CODE_OAUTH_TOKEN"],
        env=shell.env,
        cwd=shell.home,
        capture_output=True,
        text=True,
        timeout=TIMEOUT,
        check=False,
    )
    assert result.returncode == 0, result.stderr
    assert result.stdout == "oauth-token-value\n"
    assert "oauth-token-value" not in result.stderr


def test_rustup_and_python_come_from_the_homebrew_prefix(shell: Shell) -> None:
    prefix = shell.use_homebrew()
    shell.env["PATH"] = "/usr/bin:/bin"
    (prefix / "opt/rustup/bin").mkdir(parents=True)
    (prefix / "opt/python/libexec/bin").mkdir(parents=True)
    executable(
        prefix / "opt/python/libexec/bin/python", '#!/bin/sh\necho "brew-python $*"\n'
    )
    entries = shell.run_command("print -rl -- $path").splitlines()
    assert f"{prefix}/opt/rustup/bin" in entries
    assert "/opt/homebrew/opt/rustup/bin" not in entries
    assert shell.run_command("p -V") == "brew-python -V"
    (shell.home / "venv/bin").mkdir(parents=True)
    executable(shell.home / "venv/bin/python", '#!/bin/sh\necho "venv-python $*"\n')
    shell.env["VIRTUAL_ENV"] = str(shell.home / "venv")
    assert shell.run_command("p -V") == "venv-python -V"


def test_rustup_is_skipped_without_a_homebrew_prefix(shell: Shell) -> None:
    prefix = shell.use_homebrew()
    shell.env["PATH"] = "/usr/bin:/bin"
    entries = shell.run_command("print -rl -- $path").splitlines()
    assert f"{prefix}/opt/rustup/bin" not in entries
    assert "/opt/homebrew/opt/rustup/bin" not in entries


@pytest.mark.parametrize(
    ("ostype", "plugin", "e", "emacs"),
    [
        (LINUX, EMACS_ALIASES, "te", "te"),
        (LINUX, ":", "", ""),
        (DARWIN, EMACS_ALIASES, "emacs", "plugin-launcher --no-wait"),
    ],
)
def test_emacs_aliases_open_terminal_frames_on_linux(
    shell: Shell, ostype: str, plugin: str, e: str, emacs: str
) -> None:
    shell.set_ostype(ostype)
    shell.write(".oh-my-zsh/plugins/emacs/emacs.plugin.zsh", plugin)
    values = shell.run_command('print -r -- "$aliases[e]|$aliases[emacs]"')
    assert values.split("|") == [e, emacs]


@pytest.mark.parametrize(
    ("rg", "less", "expected"), [(0, 0, 0), (1, 0, 1), (2, 0, 2), (0, 3, 3)]
)
def test_r_returns_the_search_status_through_the_pager(
    shell: Shell, rg: int, less: int, expected: int
) -> None:
    (shell.home / "bin").mkdir()
    executable(shell.home / "bin/rg", f"#!/bin/sh\necho match\nexit {rg}\n")
    executable(shell.home / "bin/less", f"#!/bin/sh\ncat\nexit {less}\n")
    result = shell.run_command('r x; print -r -- "status=$? $options[pipefail]"')
    assert result.splitlines() == ["match", f"status={expected} off"]


def test_pc_copies_through_tmux_or_osc52_on_linux(shell: Shell) -> None:
    shell.set_ostype(LINUX)
    (shell.home / "bin").mkdir()
    record_tmux = (
        '#!/bin/sh\nprintf "%s\\n" "$*" > "$HOME/tmux-args"\ncat > "$HOME/tmux-stdin"\n'
    )
    executable(shell.home / "bin/tmux", record_tmux)
    result = shell.run("printf hello | pc")
    assert result.returncode == 0, result.stderr
    assert "\x1b]52;c;aGVsbG8=\x07" in result.stdout
    assert not (shell.home / "tmux-args").exists()
    shell.env["TMUX"] = f"{shell.home}/tmux-socket,1,0"
    assert shell.run_command("printf hello | pc") == ""
    assert (shell.home / "tmux-args").read_text() == "load-buffer -w -\n"
    assert (shell.home / "tmux-stdin").read_text() == "hello"
    assert shell.run_command('print -r -- "$+aliases[pv]$+functions[pv]"') == "00"


def test_pc_and_pv_are_the_pasteboard_commands_on_the_mac(shell: Shell) -> None:
    shell.set_ostype(DARWIN)
    expected = (
        ("pbcopy", "pbpaste") if os.access("/usr/bin/pbcopy", os.X_OK) else ("", "")
    )
    values = shell.run_command('print -r -- "$aliases[pc]|$aliases[pv]"')
    assert tuple(values.split("|")) == expected


@pytest.mark.parametrize("ostype", [LINUX, DARWIN])
def test_sourcing_again_keeps_the_clipboard_commands(shell: Shell, ostype: str) -> None:
    shell.set_ostype(ostype)
    shell.write(".oh-my-zsh/plugins/emacs/emacs.plugin.zsh", EMACS_ALIASES)
    first = shell.run_command(CLIPBOARD_STATE)
    again = shell.run_command(f'source "$ZDOTDIR/.zshrc"; {CLIPBOARD_STATE}')
    assert again == first


def test_gpg_tty_is_the_terminal(shell: Shell) -> None:
    (shell.home / "continue").touch()
    shell.start()
    _ = shell.wait_for("done ")
    command = f'print -r -- "gpg=$({PRINTENV} GPG_TTY) tty=$TTY" >> "$ZDOTDIR/events"\n'
    _ = os.write(shell.fd, command.encode())
    records = shell.wait_for("gpg=")
    line = next(line for line in records.splitlines() if line.startswith("gpg="))
    gpg, tty = (field.partition("=")[2] for field in line.split(" "))
    assert tty.startswith("/dev/")
    assert gpg == tty


CREDENTIAL_NAMES = (
    "ANTHROPIC_AUTH_TOKEN",
    "ANTHROPIC_API_KEY",
    "ANTHROPIC_CUSTOM_HEADERS",
    "CLAUDE_CODE_OAUTH_TOKEN",
    "CLAUDE_CODE_USE_BEDROCK",
    "CLAUDE_CODE_USE_VERTEX",
    "CLAUDE_CODE_USE_FOUNDRY",
    "CLAUDE_CODE_USE_ANTHROPIC_AWS",
    "CLAUDE_CODE_USE_ANTHROPIC_GOOGLE_CLOUD",
    "CLAUDE_CODE_USE_MANTLE",
)
PROVIDER_NAMES = (*CREDENTIAL_NAMES, "ANTHROPIC_BASE_URL", "CLAUDE_CODE_USE_GATEWAY")
PROXY_NAMES = (
    "HTTPS_PROXY",
    "https_proxy",
    "NODE_EXTRA_CA_CERTS",
    "NO_PROXY",
    "no_proxy",
)
CLOUDFLARE_NAMES = (
    "CLOUDFLARE_API_TOKEN",
    "CLOUDFLARE_API_KEY",
    "CLOUDFLARE_EMAIL",
    "CF_API_TOKEN",
    "CF_API_KEY",
    "CF_EMAIL",
    "CLOUDFLARE_API_HEADERS",
    "CLOUDFLARE_ACCESS_CLIENT_ID",
    "CLOUDFLARE_ACCESS_CLIENT_SECRET",
    "WRANGLER_CF_AUTHORIZATION_TOKEN",
)
AGENT_STUB = """#!/bin/sh
printf '%s\\n' "$@" > "$HOME/{name}-args"
printf '%s' "$TMPDIR" > "$HOME/{name}-tmpdir"
for name in {names}; do
    eval "printf '%s=%s\\n' $name \\"\\${{$name-unset}}\\""
done > "$HOME/{name}-env"
for name in {proxy_names}; do
    eval "printf '%s=%s\\n' $name \\"\\${{$name-unset}}\\""
done > "$HOME/{name}-proxy-env"
[ -z "${{CLAUDE_STUB_WRITES-}}" ] || : > "$TMPDIR/written"
exit "${{CLAUDE_STUB_STATUS:-0}}"
"""
CLAUDE_STUB = AGENT_STUB.format(
    name="claude",
    names=" ".join(PROVIDER_NAMES + CLOUDFLARE_NAMES),
    proxy_names=" ".join(PROXY_NAMES),
)
SANDBOXED_CLAUDE = [
    "--model=opus",
    "--effort",
    "high",
    "--permission-mode=auto",
    "--settings",
]


def stub_claude(shell: Shell, ostype: str, *, marker: bool) -> None:
    shell.set_ostype(ostype)
    (shell.home / "bin").mkdir(exist_ok=True)
    (shell.home / "scratch").mkdir(exist_ok=True)
    shell.env["TMPDIR"] = str(shell.home / "scratch")
    executable(shell.home / "bin/claude", CLAUDE_STUB)
    shell.env["PATH"] = f"{shell.home}/bin:{shell.env['PATH']}"
    # The marker is the file whose existence a throwaway environment's
    # provisioning creates; pointing at a missing file keeps a developer's own
    # /etc/cog-throwaway out of the test.
    marker_file = shell.home / "marker"
    if marker:
        _ = marker_file.write_text("throwaway\n")
    shell.env["DOTFILES_THROWAWAY_MARKER"] = str(marker_file)


def sandbox_of(tmpdir: str) -> dict[str, object]:
    return {
        "filesystem": {"allowWrite": [tmpdir]},
        "credentials": {"envVars": [{"name": "ANTHROPIC_AUTH_TOKEN", "mode": "deny"}]},
    }


def sandbox_settings(tmpdir: str) -> str:
    return json.dumps(
        {"ultracode": True, "sandbox": sandbox_of(tmpdir)}, separators=(",", ":")
    )


def credentials_seen_by_claude(shell: Shell, agent: str = "claude") -> dict[str, str]:
    lines = (shell.home / f"{agent}-env").read_text().splitlines()
    return dict(line.split("=", 1) for line in lines)


@pytest.mark.parametrize(
    ("ostype", "marker"), [(LINUX, False), (DARWIN, False), (DARWIN, True)]
)
def test_c_starts_claude_in_auto_mode_in_its_sandbox_unless_throwaway(
    shell: Shell, ostype: str, *, marker: bool
) -> None:
    stub_claude(shell, ostype, marker=marker)
    _ = shell.run_command("c -p 'two words'")
    argv = (shell.home / "claude-args").read_text().splitlines()
    tmpdir = (shell.home / "claude-tmpdir").read_text()
    assert tmpdir.startswith(f"{shell.home}/scratch/claude.")
    assert argv == [*SANDBOXED_CLAUDE, sandbox_settings(tmpdir), "-p", "two words"]


def test_c_leaves_the_mode_and_the_sandbox_to_managed_settings_in_a_throwaway(
    shell: Shell,
) -> None:
    stub_claude(shell, LINUX, marker=True)
    _ = shell.run_command("c --worktree -p 'two words'")
    argv = (shell.home / "claude-args").read_text().splitlines()
    assert argv == [
        "--model=opus",
        "--effort",
        "high",
        "--settings",
        '{"ultracode":true}',
        "--worktree",
        "-p",
        "two words",
    ]
    assert (shell.home / "claude-tmpdir").read_text() != ""


PROXY_URL = f"http://cog:{'k' * 43}@[::1]:17443"
PROXY_FILE = ".config/secrets/cog/proxy-url"
COG_STUB = """#!/bin/sh
printf '%s\\n' "$@" > "$HOME/cog-args"
[ ! -e "$HOME/cog-says" ] || cat "$HOME/cog-says"
[ ! -e "$HOME/cog-fails" ] || { echo 'cog: made up' >&2; exit 1; }
"""
SHOW_PROXY_ENV = (
    'print -r -- "${HTTPS_PROXY-unset} ${NODE_EXTRA_CA_CERTS-unset}'
    ' ${NO_PROXY-unset} ${CLAUDE_CODE_OAUTH_TOKEN-unset}"'
)
UNUSABLE_PROXY_FILES = {
    "empty": "",
    "blank": "\n",
    "spaces": "  \n",
    "crlf": f"{PROXY_URL}\r\n",
    "trailing-space": f"{PROXY_URL} \n",
    "leading-space": f" {PROXY_URL}\n",
    "leading-newline": f"\n{PROXY_URL}\n",
    "two-lines": f"{PROXY_URL}\n{PROXY_URL}\n",
}


def stub_cog(
    shell: Shell, says: str | None = "listening on [::1]:17443 as an-id"
) -> None:
    (shell.home / "bin").mkdir(exist_ok=True)
    executable(shell.home / "bin/cog", COG_STUB)
    if says is None:
        shell.write("cog-fails", "")
    else:
        shell.write("cog-says", f"{says}\n")


def proxy_seen_by_claude(shell: Shell) -> dict[str, str]:
    lines = (shell.home / "claude-proxy-env").read_text().splitlines()
    return dict(line.split("=", 1) for line in lines)


PROXIED_LAUNCHERS = ["c", "claude"]


@pytest.mark.parametrize("launcher", PROXIED_LAUNCHERS)
def test_launcher_uses_cogs_proxy_on_a_mac_where_it_is_enabled(
    shell: Shell, launcher: str
) -> None:
    stub_claude(shell, DARWIN, marker=False)
    stub_cog(shell)
    shell.write(PROXY_FILE, f"{PROXY_URL}\n")
    _ = shell.run_command(f"{launcher} -p 'two words'")
    argv = (shell.home / "claude-args").read_text().splitlines()
    if launcher == "c":
        tmpdir = (shell.home / "claude-tmpdir").read_text()
        assert argv == [*SANDBOXED_CLAUDE, sandbox_settings(tmpdir), "-p", "two words"]
    else:
        assert argv == ["-p", "two words"]
    assert (shell.home / "cog-args").read_text().splitlines() == ["proxy", "status"]
    assert proxy_seen_by_claude(shell) == {
        "HTTPS_PROXY": PROXY_URL,
        "https_proxy": "unset",
        "NODE_EXTRA_CA_CERTS": f"{shell.home}/.local/state/cog/ca.pem",
        "NO_PROXY": "localhost,127.0.0.1,::1,[::1],github.com",
        "no_proxy": "unset",
    }
    seen = credentials_seen_by_claude(shell)
    assert seen.pop("CLAUDE_CODE_OAUTH_TOKEN") == "cog"
    assert set(seen.values()) == {"unset"}


def test_c_adds_to_an_inherited_no_proxy(shell: Shell) -> None:
    stub_claude(shell, DARWIN, marker=False)
    stub_cog(shell)
    shell.write(PROXY_FILE, f"{PROXY_URL}\n")
    shell.env["NO_PROXY"] = "internal.example"
    _ = shell.run_command("c -p hi")
    assert proxy_seen_by_claude(shell)["NO_PROXY"] == (
        "internal.example,localhost,127.0.0.1,::1,[::1],github.com"
    )


def test_c_replaces_the_inherited_settings_that_claude_code_reads_first(
    shell: Shell,
) -> None:
    stub_claude(shell, DARWIN, marker=False)
    stub_cog(shell)
    shell.write(PROXY_FILE, f"{PROXY_URL}\n")
    shell.env.update(
        HTTPS_PROXY="http://stale.example:1",
        https_proxy="http://corp.example:3128",
        NODE_EXTRA_CA_CERTS="/corp/ca.pem",
        NO_PROXY="b.example",
        no_proxy="a.example",
    )
    _ = shell.run_command("c -p hi")
    assert proxy_seen_by_claude(shell) == {
        "HTTPS_PROXY": PROXY_URL,
        "https_proxy": "unset",
        "NODE_EXTRA_CA_CERTS": f"{shell.home}/.local/state/cog/ca.pem",
        "NO_PROXY": "a.example,b.example,localhost,127.0.0.1,::1,[::1],github.com",
        "no_proxy": "unset",
    }


@pytest.mark.parametrize("launcher", PROXIED_LAUNCHERS)
def test_launcher_drops_every_other_credential_and_provider_switch_behind_the_proxy(
    shell: Shell, launcher: str
) -> None:
    stub_claude(shell, DARWIN, marker=False)
    stub_cog(shell)
    shell.write(PROXY_FILE, f"{PROXY_URL}\n")
    for name in PROVIDER_NAMES:
        shell.env[name] = f"inherited-{name}"
    _ = shell.run_command(f"{launcher} -p hi")
    seen = credentials_seen_by_claude(shell)
    assert seen.pop("CLAUDE_CODE_OAUTH_TOKEN") == "cog"
    assert set(seen.values()) == {"unset"}


@pytest.mark.parametrize("launcher", PROXIED_LAUNCHERS)
def test_launcher_keeps_the_proxy_out_of_the_interactive_shell(
    shell: Shell, launcher: str
) -> None:
    stub_claude(shell, DARWIN, marker=False)
    stub_cog(shell)
    shell.write(PROXY_FILE, f"{PROXY_URL}\n")
    assert (
        shell.run_command(f"{launcher} -p hi && {SHOW_PROXY_ENV}")
        == "unset unset unset unset"
    )


@pytest.mark.parametrize("launcher", PROXIED_LAUNCHERS)
def test_launcher_returns_the_status_of_claude_behind_the_proxy(
    shell: Shell, launcher: str
) -> None:
    stub_claude(shell, DARWIN, marker=False)
    stub_cog(shell)
    shell.write(PROXY_FILE, f"{PROXY_URL}\n")
    shell.env["CLAUDE_STUB_STATUS"] = "7"
    assert shell.run(f"{launcher} -p hi").returncode == 7


@pytest.mark.parametrize("launcher", PROXIED_LAUNCHERS)
def test_launcher_keeps_the_key_out_of_a_trace(shell: Shell, launcher: str) -> None:
    stub_claude(shell, DARWIN, marker=False)
    stub_cog(shell)
    shell.write(PROXY_FILE, f"{PROXY_URL}\n")
    result = shell.run(f"setopt xtrace; {launcher} -p hi")
    assert result.returncode == 0, result.stderr
    assert "k" * 43 not in result.stdout + result.stderr
    assert (shell.home / "claude-args").exists()


@pytest.mark.parametrize("launcher", PROXIED_LAUNCHERS)
@pytest.mark.parametrize(
    "says", [None, "off", "", "listening", "not listening on anything"]
)
def test_launcher_refuses_to_start_behind_a_proxy_that_is_not_listening(
    shell: Shell, launcher: str, says: str | None
) -> None:
    stub_claude(shell, DARWIN, marker=False)
    stub_cog(shell, says)
    shell.write(PROXY_FILE, f"{PROXY_URL}\n")
    result = shell.run(f"{launcher} -p hi")
    assert result.returncode == 1
    assert result.stderr.splitlines()[-1].startswith(f"{launcher}: ")
    assert ("made up" if says is None else "proxy-url") in result.stderr
    assert "cog proxy disable" in result.stderr
    assert PROXY_URL not in result.stdout + result.stderr
    assert not (shell.home / "claude-args").exists()


@pytest.mark.parametrize("launcher", PROXIED_LAUNCHERS)
@pytest.mark.parametrize(
    "content", UNUSABLE_PROXY_FILES.values(), ids=list(UNUSABLE_PROXY_FILES)
)
def test_launcher_refuses_a_proxy_file_that_does_not_hold_only_the_url(
    shell: Shell, launcher: str, content: str
) -> None:
    stub_claude(shell, DARWIN, marker=False)
    stub_cog(shell)
    shell.write(PROXY_FILE, content)
    result = shell.run(f"{launcher} -p hi")
    assert result.returncode == 1
    assert f"{launcher}: {shell.home}/{PROXY_FILE} must hold only the proxy URL" in (
        result.stderr
    )
    assert PROXY_URL not in result.stdout + result.stderr
    assert not (shell.home / "claude-args").exists()


@pytest.mark.parametrize("launcher", PROXIED_LAUNCHERS)
@pytest.mark.parametrize("kind", ["directory", "dangling-link"])
def test_launcher_refuses_a_proxy_path_that_cannot_be_read(
    shell: Shell, launcher: str, kind: str
) -> None:
    stub_claude(shell, DARWIN, marker=False)
    stub_cog(shell)
    path = shell.home / PROXY_FILE
    path.parent.mkdir(parents=True)
    if kind == "directory":
        path.mkdir()
    else:
        path.symlink_to(shell.home / "missing")
    result = shell.run(
        f'zshexit() {{ print -r -- $ZSH_SUBSHELL >> "$HOME/exits" }}; {launcher} -p hi'
    )
    assert result.returncode == 1
    assert f"{launcher}: cannot read {shell.home}/{PROXY_FILE}" in result.stderr
    assert not (shell.home / "claude-args").exists()
    # Only the main shell's exit runs the hook: one that ran in _cog_proxied's
    # subshell would stop the git prompt watcher of the interactive shell.
    assert (shell.home / "exits").read_text().split() == ["0"]


@pytest.mark.parametrize(("ostype", "enabled"), [(DARWIN, False), (LINUX, True)])
def test_c_leaves_cog_alone_without_its_proxy_file_and_off_the_mac(
    shell: Shell, ostype: str, *, enabled: bool
) -> None:
    stub_claude(shell, ostype, marker=False)
    stub_cog(shell)
    if enabled:
        shell.write(PROXY_FILE, f"{PROXY_URL}\n")
    _ = shell.run_command("c -p hi")
    assert not (shell.home / "cog-args").exists()
    assert set(proxy_seen_by_claude(shell).values()) == {"unset"}
    assert set(credentials_seen_by_claude(shell).values()) == {"unset"}


@pytest.mark.parametrize(("ostype", "enabled"), [(DARWIN, False), (LINUX, True)])
def test_claude_is_plain_claude_without_the_proxy_file_and_off_the_mac(
    shell: Shell, ostype: str, *, enabled: bool
) -> None:
    stub_claude(shell, ostype, marker=False)
    stub_cog(shell)
    if enabled:
        shell.write(PROXY_FILE, f"{PROXY_URL}\n")
    inherited = {
        name: f"inherited-{name}" for name in PROVIDER_NAMES + CLOUDFLARE_NAMES
    }
    shell.env.update(inherited)
    _ = shell.run_command("claude --resume 'an id'")
    assert (shell.home / "claude-args").read_text().splitlines() == [
        "--resume",
        "an id",
    ]
    assert not (shell.home / "cog-args").exists()
    assert set(proxy_seen_by_claude(shell).values()) == {"unset"}
    assert credentials_seen_by_claude(shell) == inherited


def test_command_claude_bypasses_the_proxy(shell: Shell) -> None:
    stub_claude(shell, DARWIN, marker=False)
    stub_cog(shell)
    shell.write(PROXY_FILE, f"{PROXY_URL}\n")
    _ = shell.run_command("command claude -p hi")
    assert not (shell.home / "cog-args").exists()
    assert set(proxy_seen_by_claude(shell).values()) == {"unset"}


def test_claude_stays_the_binary_in_a_shell_that_is_not_interactive(
    shell: Shell,
) -> None:
    # Claude Code's shell snapshot sources .zshrc in such a shell, and the
    # sandbox that runs agents' commands cannot read the proxy file.
    stub_claude(shell, DARWIN, marker=False)
    result = subprocess.run(
        [ZSH, "-c", 'source "$ZDOTDIR/.zshrc"; whence -w claude'],
        env=shell.env,
        cwd=shell.home,
        capture_output=True,
        text=True,
        timeout=TIMEOUT,
        check=False,
    )
    assert result.returncode == 0, result.stderr
    assert result.stdout.strip() == "claude: command"


def test_sourcing_zshrc_again_replaces_a_claude_alias_on_the_mac(
    shell: Shell,
) -> None:
    shell.set_ostype(DARWIN)
    zshrc = shlex.quote(str(REPO / "home/dot_zshrc"))
    result = shell.run_command(
        f"alias claude=claude-elsewhere; source {zshrc}; whence -w claude"
    )
    assert result == "claude: function"


@pytest.mark.parametrize("ostype", [LINUX, DARWIN])
def test_cx_is_plain_codex_in_a_throwaway_too(shell: Shell, ostype: str) -> None:
    stub_claude(shell, ostype, marker=True)
    stub_codex(shell)
    _ = shell.run_command("cxw -p 'two words'")
    argv = (shell.home / "codex-args").read_text().splitlines()
    assert argv == ["--worktree", "-p", "two words"]


def test_cx_completes_with_the_codex_completion(shell: Shell) -> None:
    query = 'print -r -- "${_comps[cx]-missing}"'
    assert shell.run_command(query) == "_codex"


# Like the completion file that limactl generates, this registers its function
# for limactl when zsh loads it.
LIMACTL_COMPLETION = """#compdef limactl
compdef _limactl limactl
_limactl() { compadd copy shell; }
_limactl
"""

# Until ZLE takes the terminal, the terminal driver consumes its own control
# characters, such as ^T on a Mac. ^G is not one of them.
COMPLETION_RECORDER = """
_test_complete() {
    zle complete-word
    print -r -- "completed=$BUFFER" >> "$ZDOTDIR/events"
    BUFFER=
}
zle -N _test_complete
bindkey '^G' _test_complete
"""


LIMACTL_RUNNING_FORMAT = '{{if eq .Status "Running"}}{{.Name}}{{end}}'

# limactl list prints an empty line for each instance that the format skips.
LIMACTL_STUB = f"""#!/bin/sh
[ "$*" = 'list --format {LIMACTL_RUNNING_FORMAT}' ] || exit 1
printf '\\ndev-vm\\n'
"""


def test_limactl_copy_completes_running_instance_names(shell: Shell) -> None:
    (shell.home / "bin").mkdir()
    executable(shell.home / "bin/limactl", LIMACTL_STUB)
    shell.write("cache/oh-my-zsh/completions/_limactl", LIMACTL_COMPLETION)
    shell.write(".zshrc", ZSHRC + COMPLETION_RECORDER)
    (shell.home / "continue").touch()
    shell.start()
    _ = shell.wait_for("done ")
    # The subcommand is limactl's to complete, which loads its completion file.
    lines = [b"limactl copy", b"lcp dev", b"limactl --debug cp dev"]
    _ = os.write(shell.fd, b"".join(line + b"\a" for line in lines))
    records = shell.wait_for("completed=", 3).splitlines()
    completed = [line for line in records if line.startswith("completed=")]
    assert completed == [
        "completed=limactl copy ",
        "completed=lcp dev-vm:",
        "completed=limactl --debug cp dev-vm:",
    ]


def stub_codex(shell: Shell) -> None:
    stub = AGENT_STUB.format(
        name="codex",
        names=" ".join(CLOUDFLARE_NAMES),
        proxy_names=" ".join(PROXY_NAMES),
    )
    executable(shell.home / "bin/codex", stub)


CLOUDFLARE_TOKEN = "cf_FAKEcloudflareToken0123"  # noqa: S105 -- a fake for the agents
CLOUDFLARE_LAUNCHERS = ["c", "cg", "cx"]
USERS_OWN_TOKEN = "cf_FAKEusersOwnToken0123"  # noqa: S105 -- a fake the agent must not get


def run_agent(shell: Shell, launcher: str, *, marker: bool = False) -> str:
    stub_claude(shell, LINUX, marker=marker)
    stub_codex(shell)
    shell.write(".config/secrets/FIREWORKS_API_KEY", f"{FIREWORKS_KEY}\n")
    _ = shell.run_command(f"{launcher} -p hi")
    return "codex" if launcher == "cx" else "claude"


def cloudflare_seen(shell: Shell, agent: str) -> dict[str, str]:
    seen = credentials_seen_by_claude(shell, agent)
    return {name: seen[name] for name in CLOUDFLARE_NAMES}


@pytest.mark.parametrize("launcher", CLOUDFLARE_LAUNCHERS)
@pytest.mark.parametrize("marker", [True, False])
def test_agents_get_only_the_cloudflare_token_file(
    shell: Shell, launcher: str, *, marker: bool
) -> None:
    shell.write(".config/secrets/CLOUDFLARE_API_TOKEN", f" {CLOUDFLARE_TOKEN}\r\n")
    for name in CLOUDFLARE_NAMES:
        shell.env[name] = f"inherited-{name}"
    agent = run_agent(shell, launcher, marker=marker)
    seen = cloudflare_seen(shell, agent)
    assert seen.pop("CLOUDFLARE_API_TOKEN") == CLOUDFLARE_TOKEN
    assert set(seen.values()) == {"unset"}


@pytest.mark.parametrize("launcher", CLOUDFLARE_LAUNCHERS)
def test_agents_start_without_cloudflare_credentials_when_there_is_no_token(
    shell: Shell, launcher: str
) -> None:
    for name in CLOUDFLARE_NAMES:
        shell.env[name] = f"inherited-{name}"
    agent = run_agent(shell, launcher)
    assert set(cloudflare_seen(shell, agent).values()) == {"unset"}


@pytest.mark.parametrize("launcher", ["c", "cg"])
@pytest.mark.parametrize("marker", [True, False])
def test_claude_sessions_leave_no_unused_tmpdir(
    shell: Shell, launcher: str, *, marker: bool
) -> None:
    stub_claude(shell, LINUX, marker=marker)
    shell.write(".config/secrets/FIREWORKS_API_KEY", f"{FIREWORKS_KEY}\n")
    shell.env["CLAUDE_STUB_STATUS"] = "7"
    assert shell.run(f"{launcher} -p hi").returncode == 7
    shell.write(".config/secrets/CLOUDFLARE_API_TOKEN", "cf_one cf_two\n")
    assert shell.run(f"{launcher} -p hi").returncode == 1
    assert list((shell.home / "scratch").iterdir()) == []


@pytest.mark.parametrize("tmpdir_setting", [None, ""])
def test_without_tmpdir_a_claude_session_uses_var_tmp(
    shell: Shell, tmpdir_setting: str | None
) -> None:
    stub_claude(shell, LINUX, marker=False)
    if tmpdir_setting is None:
        del shell.env["TMPDIR"]
    else:
        shell.env["TMPDIR"] = tmpdir_setting
    _ = shell.run_command("c -p hi")
    tmpdir = Path((shell.home / "claude-tmpdir").read_text())
    assert tmpdir.parent == Path("/var/tmp")  # noqa: S108 -- the place under test
    assert tmpdir.name.startswith("claude.")
    left_behind = tmpdir.exists()
    shutil.rmtree(tmpdir, ignore_errors=True)
    assert not left_behind


def test_a_claude_session_keeps_the_tmpdir_it_wrote_in(shell: Shell) -> None:
    stub_claude(shell, LINUX, marker=False)
    shell.env["CLAUDE_STUB_WRITES"] = "1"
    _ = shell.run_command("c -p hi")
    tmpdir = Path((shell.home / "claude-tmpdir").read_text())
    assert (tmpdir / "written").exists()


@pytest.mark.parametrize("launcher", CLOUDFLARE_LAUNCHERS)
@pytest.mark.parametrize("content", ["", "\n", "cf_one cf_two\n"])
def test_agents_refuse_a_malformed_cloudflare_token(
    shell: Shell, launcher: str, content: str
) -> None:
    stub_claude(shell, LINUX, marker=False)
    stub_codex(shell)
    shell.write(".config/secrets/FIREWORKS_API_KEY", f"{FIREWORKS_KEY}\n")
    shell.write(".config/secrets/CLOUDFLARE_API_TOKEN", content)
    result = shell.run(f"{launcher} -p hi")
    assert result.returncode == 1
    assert f"{launcher}: " in result.stderr
    assert "CLOUDFLARE_API_TOKEN must hold only the Cloudflare API token" in (
        result.stderr
    )
    assert not (shell.home / "claude-args").exists()
    assert not (shell.home / "codex-args").exists()


@pytest.mark.parametrize("launcher", CLOUDFLARE_LAUNCHERS)
def test_agents_refuse_a_dangling_cloudflare_token_symlink(
    shell: Shell, launcher: str
) -> None:
    stub_claude(shell, LINUX, marker=False)
    stub_codex(shell)
    shell.write(".config/secrets/FIREWORKS_API_KEY", f"{FIREWORKS_KEY}\n")
    (shell.home / ".config/secrets/CLOUDFLARE_API_TOKEN").symlink_to(
        shell.home / "missing"
    )
    result = shell.run(f"{launcher} -p hi")
    assert result.returncode == 1
    assert "CLOUDFLARE_API_TOKEN" in result.stderr
    assert not (shell.home / "claude-args").exists()
    assert not (shell.home / "codex-args").exists()


def test_sourcing_zshrc_again_replaces_a_leftover_cx_alias(shell: Shell) -> None:
    zshrc = shlex.quote(str(REPO / "home/dot_zshrc"))
    result = shell.run_command(f"alias cx=codex; source {zshrc}; whence -w cx")
    assert result == "cx: function"


@pytest.mark.parametrize("launcher", CLOUDFLARE_LAUNCHERS)
def test_agents_keep_the_cloudflare_token_out_of_the_interactive_shell(
    shell: Shell, launcher: str
) -> None:
    stub_claude(shell, LINUX, marker=False)
    stub_codex(shell)
    shell.write(".config/secrets/FIREWORKS_API_KEY", f"{FIREWORKS_KEY}\n")
    shell.write(".config/secrets/CLOUDFLARE_API_TOKEN", f"{CLOUDFLARE_TOKEN}\n")
    shell.env["CLOUDFLARE_API_TOKEN"] = USERS_OWN_TOKEN
    after = shell.run_command(
        f'{launcher} -p hi; print -r -- "$CLOUDFLARE_API_TOKEN ${{REPLY-unset}}"'
    )
    assert after == f"{USERS_OWN_TOKEN} unset"


@pytest.mark.parametrize("launcher", CLOUDFLARE_LAUNCHERS)
def test_agents_keep_their_keys_out_of_a_trace(shell: Shell, launcher: str) -> None:
    stub_claude(shell, LINUX, marker=False)
    stub_codex(shell)
    shell.write(".config/secrets/FIREWORKS_API_KEY", f"{FIREWORKS_KEY}\n")
    shell.write(".config/secrets/CLOUDFLARE_API_TOKEN", f"{CLOUDFLARE_TOKEN}\n")
    result = shell.run(f"setopt xtrace; {launcher} -p hi")
    assert result.returncode == 0, result.stderr
    assert "> _export_secret CLOUDFLARE_API_TOKEN REPLY" in result.stderr
    output = result.stdout + result.stderr
    assert CLOUDFLARE_TOKEN not in output
    assert FIREWORKS_KEY not in output
    agent = "codex" if launcher == "cx" else "claude"
    assert cloudflare_seen(shell, agent)["CLOUDFLARE_API_TOKEN"] == CLOUDFLARE_TOKEN
    if launcher == "cg":
        assert "> _export_secret ANTHROPIC_AUTH_TOKEN REPLY" in result.stderr
        seen = credentials_seen_by_claude(shell)
        assert seen["ANTHROPIC_AUTH_TOKEN"] == FIREWORKS_KEY


@pytest.mark.parametrize("launcher", ["c", "cg"])
@pytest.mark.parametrize("marker", [True, False])
def test_the_throwaway_check_forks_nothing(
    shell: Shell, launcher: str, *, marker: bool
) -> None:
    stub_claude(shell, LINUX, marker=marker)
    shell.write(".config/secrets/FIREWORKS_API_KEY", f"{FIREWORKS_KEY}\n")
    result = subprocess.run(
        [ZSH, "-ic", f"setopt xtrace; {launcher}; unsetopt xtrace"],
        env=shell.env,
        cwd=shell.home,
        capture_output=True,
        text=True,
        timeout=TIMEOUT,
        check=False,
    )
    assert result.returncode == 0, result.stderr
    trace = [
        line
        for line in result.stderr.splitlines()
        if line.startswith(("+_claude_start:", "+_cog_proxied:", f"+{launcher}:"))
    ]
    checks = [line for line in trace if "[[" in line and "-e" in line]
    assert len(checks) == 1, trace
    commands = {line.split("> ", 1)[1].split(" ", 1)[0] for line in trace}
    assert not commands & {"test", "[", "stat", "ls", "cat"}, trace


FIREWORKS_KEY = "fw_FAKEfireworksKey0123"
CLAUDE_TOKEN = "sk-ant-oat01-anthropic"  # noqa: S105 -- a fake that cg must drop
GLM = "accounts/fireworks/models/glm-5p3[1m]"
SHOW_AUTH_ENV = (
    'print -r -- "${ANTHROPIC_AUTH_TOKEN-unset} ${CLAUDE_CODE_OAUTH_TOKEN-unset}"'
)


def parse_settings(settings: str) -> dict[str, object]:
    return cast("dict[str, object]", json.loads(settings))


def cg_env(settings: str) -> dict[str, str]:
    return cast("dict[str, str]", parse_settings(settings)["env"])


def cg_settings_of_a_run(shell: Shell) -> str:
    stub_claude(shell, DARWIN, marker=False)
    shell.write(".config/secrets/FIREWORKS_API_KEY", f"{FIREWORKS_KEY}\n")
    _ = shell.run_command("cg")
    argv = (shell.home / "claude-args").read_text().splitlines()
    return argv[argv.index("--settings") + 1]


def test_cg_env_points_every_model_slot_at_glm_on_fireworks(shell: Shell) -> None:
    env = cg_env(cg_settings_of_a_run(shell))
    assert env.pop("ANTHROPIC_BASE_URL") == "https://api.fireworks.ai/inference"
    assert env.pop("CLAUDE_CODE_SUBAGENT_MODEL") == GLM
    assert env.pop("CLAUDE_CODE_SUBAGENT_MODEL_FORCE") == "1"
    for slot in ("OPUS", "SONNET", "HAIKU", "FABLE"):
        assert env.pop(f"ANTHROPIC_DEFAULT_{slot}_MODEL") == GLM
        assert env.pop(f"ANTHROPIC_DEFAULT_{slot}_MODEL_NAME") == "GLM-5.3"
    assert env == {}


def test_cg_models_have_managed_prices(shell: Shell) -> None:
    pricing = parse_settings((REPO / "provision/claude-model-pricing.json").read_text())
    model_pricing = cast(
        "dict[str, dict[str, dict[str, float]]]", pricing["modelPricing"]
    )
    overrides = model_pricing["overrides"]
    model = cg_env(cg_settings_of_a_run(shell))["ANTHROPIC_DEFAULT_OPUS_MODEL"]
    assert set(overrides) == {model.removesuffix("[1m]")}
    for rates in overrides.values():
        assert set(rates) == {"input", "output", "cacheRead", "cacheWrite"}


@pytest.mark.parametrize(
    ("ostype", "marker"), [(LINUX, False), (DARWIN, False), (DARWIN, True)]
)
def test_cg_starts_claude_like_c_with_the_key_in_its_environment(
    shell: Shell, ostype: str, *, marker: bool
) -> None:
    stub_claude(shell, ostype, marker=marker)
    shell.write(".config/secrets/FIREWORKS_API_KEY", f"{FIREWORKS_KEY}\n")
    shell.env["CLAUDE_CODE_OAUTH_TOKEN"] = CLAUDE_TOKEN
    _ = shell.run_command("cg -p 'two words'")
    argv = (shell.home / "claude-args").read_text().splitlines()
    tmpdir = (shell.home / "claude-tmpdir").read_text()
    settings = parse_settings(argv[5])
    assert argv[:5] == SANDBOXED_CLAUDE
    assert argv[6:] == ["-p", "two words"]
    assert settings["ultracode"] is True
    assert settings["sandbox"] == sandbox_of(tmpdir)
    assert cg_env(argv[5])["ANTHROPIC_DEFAULT_OPUS_MODEL"] == GLM
    assert FIREWORKS_KEY not in "".join(argv)
    seen = credentials_seen_by_claude(shell)
    assert seen.pop("ANTHROPIC_AUTH_TOKEN") == FIREWORKS_KEY
    assert set(seen.values()) == {"unset"}


def test_cg_keeps_the_key_out_of_the_interactive_shell(shell: Shell) -> None:
    stub_claude(shell, DARWIN, marker=False)
    shell.write(".config/secrets/FIREWORKS_API_KEY", f"{FIREWORKS_KEY}\n")
    shell.env["CLAUDE_CODE_OAUTH_TOKEN"] = CLAUDE_TOKEN
    after = shell.run_command(f"cg -p hi; {SHOW_AUTH_ENV}")
    assert after == f"unset {CLAUDE_TOKEN}"


def test_cg_drops_every_other_credential_and_provider_switch(shell: Shell) -> None:
    stub_claude(shell, DARWIN, marker=False)
    shell.write(".config/secrets/FIREWORKS_API_KEY", f"{FIREWORKS_KEY}\n")
    for name in CREDENTIAL_NAMES:
        shell.env[name] = f"inherited-{name}"
    _ = shell.run_command("cg -p hi")
    seen = credentials_seen_by_claude(shell)
    assert seen.pop("ANTHROPIC_AUTH_TOKEN") == FIREWORKS_KEY
    assert set(seen.values()) == {"unset"}


@pytest.mark.parametrize(
    "content",
    [f"  {FIREWORKS_KEY}  \n", f"{FIREWORKS_KEY}\r\n", f"\n\t{FIREWORKS_KEY}\t\n\n"],
    ids=["padded", "crlf", "blank-lines"],
)
def test_cg_trims_the_key_file_like_cog(shell: Shell, content: str) -> None:
    stub_claude(shell, DARWIN, marker=False)
    shell.write(".config/secrets/FIREWORKS_API_KEY", content)
    _ = shell.run_command("cg -p hi")
    assert credentials_seen_by_claude(shell)["ANTHROPIC_AUTH_TOKEN"] == FIREWORKS_KEY


def test_cg_leaves_the_mode_and_the_sandbox_to_managed_settings_in_a_throwaway(
    shell: Shell,
) -> None:
    stub_claude(shell, LINUX, marker=True)
    shell.write(".config/secrets/FIREWORKS_API_KEY", f"{FIREWORKS_KEY}\n")
    _ = shell.run_command("cgw -p 'two words'")
    argv = (shell.home / "claude-args").read_text().splitlines()
    assert argv[:4] == ["--model=opus", "--effort", "high", "--settings"]
    assert set(parse_settings(argv[4])) == {"ultracode", "env"}
    assert argv[5:] == ["--worktree", "-p", "two words"]


@pytest.mark.parametrize("content", [None, "", "\n", "fw_one fw_two\n"])
def test_cg_refuses_a_missing_or_malformed_key(
    shell: Shell, content: str | None
) -> None:
    stub_claude(shell, DARWIN, marker=False)
    if content is not None:
        shell.write(".config/secrets/FIREWORKS_API_KEY", content)
    result = shell.run("cg -p hi")
    assert result.returncode == 1
    assert "FIREWORKS_API_KEY" in result.stderr
    assert not (shell.home / "claude-args").exists()
