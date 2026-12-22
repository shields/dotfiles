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


import contextlib
import json
import os
import signal
import subprocess
import time
from dataclasses import dataclass
from pathlib import Path
from typing import TypedDict, cast

import pytest

REPO = Path(__file__).resolve().parents[1]
SCRIPT = REPO / "home/bin/executable_review-with"
TIMEOUT = 60

FAKE_CLAUDE = """#!/bin/sh
set -eu
stdin=$(cat)
jq -n --arg stdin "$stdin" --arg cwd "$(pwd -P)" '{
    argv: $ARGS.positional, stdin: $stdin, cwd: $cwd, env: {
    oauth: env.CLAUDE_CODE_OAUTH_TOKEN,
    ceiling: env.CLAUDE_CODE_PRINT_BG_WAIT_CEILING_MS}}' --args -- "$@" >"$CALL_LOG"
cat "$FAKE_OUTPUT"
exit "$FAKE_STATUS"
"""

HANGING_CLAUDE = """#!/bin/sh
sleep 60 &
sleeper=$!
trap ': >"$TERMINATED"; kill "$sleeper"; exit 0' TERM
: >"$STARTED"
wait "$sleeper"
"""

GATED_CLAUDE = """#!/bin/sh
: >"$STARTED"
while [ ! -e "$RELEASE" ]; do sleep 0.05; done
cat "$FAKE_OUTPUT"
"""

REVIEW = "m.py:3 — important — the loop skips xs[0]."
FABLE = "claude-fable-5-2"


class CallEnv(TypedDict):
    oauth: str | None
    ceiling: str | None


class CallLog(TypedDict):
    argv: list[str]
    stdin: str
    cwd: str
    env: CallEnv


@dataclass
class Call:
    argv: list[str]
    stdin: str
    cwd: str
    oauth: str | None
    ceiling: str | None

    @classmethod
    def load(cls, path: Path) -> Call:
        data = cast("CallLog", json.loads(path.read_text()))
        return cls(
            data["argv"],
            data["stdin"],
            data["cwd"],
            data["env"]["oauth"],
            data["env"]["ceiling"],
        )


def frame(
    *,
    is_error: bool = False,
    models: tuple[str, ...] = (FABLE,),
    text: str | None = REVIEW,
    denied: tuple[str, ...] = (),
) -> dict[str, object]:
    return {
        "type": "result",
        "is_error": is_error,
        "result": text,
        "modelUsage": {m: {} for m in models},
        "permission_denials": [{"tool_name": tool} for tool in denied],
    }


def install_claude(tmp_path: Path, script: str) -> Path:
    bin_dir = tmp_path / "bin"
    bin_dir.mkdir(exist_ok=True)
    claude = bin_dir / "claude"
    _ = claude.write_text(script)
    claude.chmod(0o755)
    return bin_dir


def environment(tmp_path: Path, bin_dir: Path) -> dict[str, str]:
    scratch = tmp_path / "tmp"
    scratch.mkdir(exist_ok=True)
    return {
        "HOME": str(tmp_path),
        "TMPDIR": str(scratch),
        "PATH": f"{bin_dir}{os.pathsep}{os.environ['PATH']}",
    }


def run(
    tmp_path: Path,
    *args: str,
    output: str | None = None,
    status: int = 0,
    stdin: str = "",
    extra_env: dict[str, str] | None = None,
    model: str | None = "fable",
    options: tuple[str, ...] = (),
    cwd: Path | None = None,
) -> tuple[subprocess.CompletedProcess[str], Call | None]:
    bin_dir = install_claude(tmp_path, FAKE_CLAUDE)
    fake_output = tmp_path / "output"
    _ = fake_output.write_text(json.dumps(frame()) if output is None else output)
    log = tmp_path / "call.json"
    env = {
        **environment(tmp_path, bin_dir),
        "CALL_LOG": str(log),
        "FAKE_OUTPUT": str(fake_output),
        "FAKE_STATUS": str(status),
        **(extra_env or {}),
    }
    proc = subprocess.run(
        [str(SCRIPT), *options, *([model] if model else []), *args],
        env=env,
        cwd=cwd or tmp_path,
        input=stdin,
        capture_output=True,
        text=True,
        timeout=TIMEOUT,
        check=False,
    )
    call = Call.load(log) if log.exists() else None
    return proc, call


def wait_for(path: Path) -> None:
    deadline = time.monotonic() + TIMEOUT
    while not path.exists():
        assert time.monotonic() < deadline, f"{path.name} never appeared"
        time.sleep(0.05)


def test_runs_code_review_on_fable_and_prints_the_review(tmp_path: Path) -> None:
    proc, call = run(tmp_path, "xhigh", "--fix", "check the retry path")
    assert proc.returncode == 0, proc.stderr
    assert proc.stdout == REVIEW + "\n"
    assert proc.stderr == ""
    assert call is not None
    argv = call.argv
    assert argv[-1] == "/code-review xhigh --fix check the retry path"
    settings = cast("object", json.loads(argv[argv.index("--settings") + 1]))
    assert settings == {"env": {"CLAUDE_CODE_SUBAGENT_MODEL": "fable"}}
    assert "-p" in argv
    assert argv[argv.index("--model") + 1] == "opus"
    assert argv[argv.index("--output-format") + 1] == "json"
    assert argv[argv.index("--permission-prompts") + 1] == "none"
    assert (call.oauth, call.ceiling) == (None, "0")
    assert list((tmp_path / "tmp").iterdir()) == []


def test_runs_in_the_current_directory(tmp_path: Path) -> None:
    here = tmp_path / "here"
    here.mkdir()
    _, call = run(tmp_path, "xhigh", cwd=here)
    assert call is not None
    assert call.cwd == str(here.resolve())


@pytest.mark.parametrize("absolute", ["absolute", "relative"])
def test_dash_c_runs_the_review_in_that_directory(
    tmp_path: Path, absolute: str
) -> None:
    tree = tmp_path / "tree"
    tree.mkdir()
    elsewhere = tmp_path / "elsewhere"
    (elsewhere / "tree").mkdir(parents=True)
    target = str(tree) if absolute == "absolute" else "tree"
    proc, call = run(
        tmp_path,
        "xhigh",
        "--fix",
        options=("-C", target),
        extra_env={"CDPATH": str(elsewhere)},
    )
    assert proc.returncode == 0, proc.stderr
    assert proc.stdout == REVIEW + "\n"
    assert call is not None
    assert call.cwd == str(tree.resolve())
    assert call.argv[-1] == "/code-review xhigh --fix"


def test_dash_c_to_a_directory_named_dash_is_not_the_previous_directory(
    tmp_path: Path,
) -> None:
    dash = tmp_path / "-"
    dash.mkdir()
    previous = tmp_path / "previous"
    previous.mkdir()
    proc, call = run(
        tmp_path, "xhigh", options=("-C", "-"), extra_env={"OLDPWD": str(previous)}
    )
    assert proc.returncode == 0, proc.stderr
    assert proc.stdout == REVIEW + "\n"
    assert call is not None
    assert call.cwd == str(dash.resolve())


@pytest.mark.parametrize("name", ["missing", "a-file"])
def test_dash_c_to_a_missing_directory_is_a_usage_error(
    tmp_path: Path, name: str
) -> None:
    _ = (tmp_path / "a-file").write_text("")
    proc, call = run(tmp_path, "xhigh", options=("-C", str(tmp_path / name)))
    assert proc.returncode == 2
    assert call is None
    assert f"cannot change to {tmp_path / name}" in proc.stderr


@pytest.mark.parametrize(
    "args",
    [("-C",), ("-C", ""), ("-C", "."), ("-C", ".", "fable"), ("fable", "-C", ".")],
)
def test_dash_c_without_its_directory_or_model_is_a_usage_error(
    tmp_path: Path, args: tuple[str, ...]
) -> None:
    proc, call = run(tmp_path, *args, model=None)
    assert proc.returncode == 2
    assert call is None
    assert "review-with" in proc.stderr


@pytest.mark.parametrize("level", ["low", "medium", "high", "xhigh", "max"])
def test_every_level_is_passed_on_first(tmp_path: Path, level: str) -> None:
    proc, call = run(tmp_path, level)
    assert proc.returncode == 0, proc.stderr
    assert call is not None
    assert call.argv[-1] == f"/code-review {level}"


def test_cog_gateway_session_gets_the_placeholder_token(tmp_path: Path) -> None:
    ca = str(tmp_path / ".local/state/cog/ca.pem")
    _, call = run(tmp_path, "xhigh", extra_env={"NODE_EXTRA_CA_CERTS": ca})
    assert call is not None
    assert (call.oauth, call.ceiling) == ("cog", "0")


@pytest.mark.parametrize(
    ("contents", "expected"),
    [("cog\n", "cog"), ("cog", "cog"), ("not-the-placeholder\n", None), ("", None)],
)
def test_guest_token_file_decides_the_placeholder_token(
    tmp_path: Path, contents: str, expected: str | None
) -> None:
    secrets = tmp_path / ".config/secrets"
    secrets.mkdir(parents=True)
    _ = (secrets / "CLAUDE_CODE_OAUTH_TOKEN").write_text(contents)
    proc, call = run(tmp_path, "xhigh")
    assert call is not None
    assert call.oauth == expected
    assert "not-the-placeholder" not in proc.stdout + proc.stderr


def test_a_trace_does_not_show_the_token_file(tmp_path: Path) -> None:
    secrets = tmp_path / ".config/secrets"
    secrets.mkdir(parents=True)
    _ = (secrets / "CLAUDE_CODE_OAUTH_TOKEN").write_text("not-the-placeholder\n")
    proc, call = run(tmp_path, "xhigh", extra_env={"SHELLOPTS": "xtrace"})
    assert call is not None
    assert "mktemp" in proc.stderr
    assert "not-the-placeholder" not in proc.stderr


def test_other_ca_leaves_the_token_alone(tmp_path: Path) -> None:
    _, call = run(
        tmp_path, "xhigh", extra_env={"NODE_EXTRA_CA_CERTS": "/etc/other.pem"}
    )
    assert call is not None
    assert (call.oauth, call.ceiling) == (None, "0")


def test_stdin_is_not_passed_to_the_session(tmp_path: Path) -> None:
    proc, call = run(tmp_path, "xhigh", stdin="text that is not the prompt")
    assert proc.returncode == 0, proc.stderr
    assert call is not None
    assert call.stdin == ""


def test_stream_of_messages_uses_the_result_message(tmp_path: Path) -> None:
    output = json.dumps([{"type": "system"}, frame()])
    proc, _ = run(tmp_path, "high", output=output)
    assert proc.returncode == 0, proc.stderr
    assert proc.stdout == REVIEW + "\n"


@pytest.mark.parametrize(
    ("texts", "printed"),
    [
        (["launched", REVIEW, ""], f"launched\n\n{REVIEW}\n"),
        (["launched", REVIEW, "Done."], f"launched\n\n{REVIEW}\n\nDone.\n"),
        ([REVIEW, " \n"], f"{REVIEW}\n"),
    ],
)
def test_several_result_messages_print_all_their_text(
    tmp_path: Path, texts: list[str], printed: str
) -> None:
    messages: list[dict[str, object]] = [{"type": "system"}]
    for text in texts:
        messages.append(frame(text=text))
        messages.append({"type": "assistant"})
    proc, _ = run(tmp_path, "xhigh", output=json.dumps(messages))
    assert proc.returncode == 0, proc.stderr
    assert proc.stdout == printed


def test_haiku_beside_the_review_model_is_allowed(tmp_path: Path) -> None:
    output = json.dumps(frame(models=("claude-haiku-5-5", FABLE)))
    proc, _ = run(tmp_path, "xhigh", output=output)
    assert proc.returncode == 0, proc.stderr


@pytest.mark.parametrize(
    ("model", "models"),
    [
        ("fable", (FABLE, "claude-sonnet-5-5")),
        ("opus", ("claude-opus-5-5", "claude-sonnet-5-5")),
        ("opus", ("claude-opus-5-5", FABLE)),
    ],
)
def test_review_that_also_used_another_model_fails(
    tmp_path: Path, model: str, models: tuple[str, ...]
) -> None:
    output = json.dumps(frame(models=models))
    proc, _ = run(tmp_path, "max", output=output, model=model)
    assert proc.returncode == 1
    assert proc.stdout == ""
    assert f"did not run on {model}" in proc.stderr


def test_review_on_another_model_fails(tmp_path: Path) -> None:
    proc, _ = run(
        tmp_path,
        "xhigh",
        output=json.dumps(frame(models=("claude-opus-5-5", "claude-sonnet-5-5"))),
    )
    assert proc.returncode == 1
    assert proc.stdout == ""
    assert "did not run on fable" in proc.stderr
    assert "claude-sonnet-5-5" in proc.stderr


def test_session_that_cannot_sign_in_shows_why(tmp_path: Path) -> None:
    message = "Failed to authenticate. API Error: 403 forbidden"
    output = json.dumps(frame(models=(), text=message))
    proc, _ = run(tmp_path, "xhigh", output=output)
    assert proc.returncode == 1
    assert proc.stdout == ""
    assert "did not run on fable; models used: none" in proc.stderr
    assert message in proc.stderr


@pytest.mark.parametrize(
    ("output", "status"),
    [
        (json.dumps(frame(is_error=True, text="API Error: 403")), 1),
        (json.dumps(frame(is_error=True, text="API Error: 403")), 0),
        (json.dumps(frame()), 1),
        (json.dumps([frame(), frame(is_error=True, text="API Error: 403")]), 0),
    ],
)
def test_failed_review_fails(tmp_path: Path, output: str, status: int) -> None:
    proc, _ = run(tmp_path, "xhigh", output=output, status=status)
    assert proc.returncode == 1
    assert proc.stdout == ""
    assert f"the review failed (claude exited {status})" in proc.stderr


def test_failed_review_shows_its_message(tmp_path: Path) -> None:
    output = json.dumps(frame(is_error=True, text="API Error: 403"))
    proc, _ = run(tmp_path, "xhigh", output=output)
    assert "API Error: 403" in proc.stderr


def test_failed_review_without_text_shows_its_subtype(tmp_path: Path) -> None:
    output = json.dumps(
        {"type": "result", "subtype": "error_max_turns", "is_error": True}
    )
    proc, _ = run(tmp_path, "xhigh", output=output)
    assert proc.returncode == 1
    assert "error_max_turns" in proc.stderr


@pytest.mark.parametrize("text", [None, "", " \n\t"])
def test_review_without_text_fails(tmp_path: Path, text: str | None) -> None:
    proc, _ = run(tmp_path, "xhigh", output=json.dumps(frame(text=text)))
    assert proc.returncode == 1
    assert proc.stdout == ""
    assert "the review has no text" in proc.stderr


def test_denied_tool_calls_are_listed_with_the_review(tmp_path: Path) -> None:
    output = json.dumps([frame(text="launched"), frame(denied=("Write", "Bash"))])
    proc, _ = run(tmp_path, "xhigh", output=output)
    assert proc.returncode == 0, proc.stderr
    assert proc.stdout == f"launched\n\n{REVIEW}\n"
    assert "denied these tool calls: Bash, Write" in proc.stderr


def test_a_denial_without_a_tool_name_is_listed(tmp_path: Path) -> None:
    messages = frame()
    messages["permission_denials"] = [{}]
    proc, _ = run(tmp_path, "xhigh", output=json.dumps(messages))
    assert proc.returncode == 0, proc.stderr
    assert proc.stdout == f"{REVIEW}\n"
    assert "denied these tool calls: unnamed" in proc.stderr


@pytest.mark.parametrize(
    "output",
    ["Error: not logged in", "", json.dumps([{"type": "system"}]), "[1, null]"],
)
def test_output_without_a_result_fails(tmp_path: Path, output: str) -> None:
    proc, _ = run(tmp_path, "xhigh", output=output, status=1)
    assert proc.returncode == 1
    assert proc.stdout == ""
    assert "claude exited 1 without a result message" in proc.stderr
    assert output in proc.stderr


def test_a_signal_ends_the_review_session(tmp_path: Path) -> None:
    bin_dir = install_claude(tmp_path, HANGING_CLAUDE)
    started = tmp_path / "started"
    terminated = tmp_path / "terminated"
    process = subprocess.Popen(
        [str(SCRIPT), "fable", "high"],
        env={
            **environment(tmp_path, bin_dir),
            "STARTED": str(started),
            "TERMINATED": str(terminated),
        },
        stdin=subprocess.DEVNULL,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        start_new_session=True,
    )
    try:
        wait_for(started)
        assert len(list((tmp_path / "tmp").iterdir())) == 1
        os.kill(process.pid, signal.SIGTERM)
        stdout, _ = process.communicate(timeout=TIMEOUT)
        wait_for(terminated)
    finally:
        with contextlib.suppress(ProcessLookupError, PermissionError):
            os.killpg(process.pid, signal.SIGKILL)
        _ = process.wait()
    assert process.returncode == 128 + signal.SIGTERM
    assert stdout == ""
    assert list((tmp_path / "tmp").iterdir()) == []


def test_an_edit_to_the_script_during_a_review_does_not_change_it(
    tmp_path: Path,
) -> None:
    script = tmp_path / "review-with"
    _ = script.write_text(SCRIPT.read_text())
    script.chmod(0o755)
    bin_dir = install_claude(tmp_path, GATED_CLAUDE)
    started = tmp_path / "started"
    release = tmp_path / "release"
    fake_output = tmp_path / "output"
    _ = fake_output.write_text(json.dumps(frame()))
    process = subprocess.Popen(
        [str(script), "fable", "high"],
        env={
            **environment(tmp_path, bin_dir),
            "STARTED": str(started),
            "RELEASE": str(release),
            "FAKE_OUTPUT": str(fake_output),
        },
        stdin=subprocess.DEVNULL,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
    )
    try:
        wait_for(started)
        with script.open("w") as rewritten:
            _ = rewritten.write("echo edited; exit 9\n" * 1000)
        release.touch()
        stdout, stderr = process.communicate(timeout=TIMEOUT)
    finally:
        with contextlib.suppress(ProcessLookupError):
            process.kill()
        _ = process.wait()
    assert (process.returncode, stdout, stderr) == (0, REVIEW + "\n", "")


@pytest.mark.parametrize(
    "args",
    [
        (),
        ("fable",),
        ("xhigh",),
        ("fable", "--fix"),
        ("fable", "ultra"),
        ("xhigh", "fable"),
        ("haiku", "xhigh"),
        ("claude-fable-5-2", "xhigh"),
    ],
)
def test_missing_or_unknown_model_or_level_is_a_usage_error(
    tmp_path: Path, args: tuple[str, ...]
) -> None:
    proc, call = run(tmp_path, *args, model=None)
    assert proc.returncode == 2
    assert call is None
    assert "review-with" in proc.stderr


@pytest.mark.parametrize(
    ("model", "models"),
    [
        ("opus", ("claude-opus-5-5",)),
        ("sonnet", ("claude-sonnet-5-5",)),
    ],
)
def test_runs_code_review_on_another_model(
    tmp_path: Path, model: str, models: tuple[str, ...]
) -> None:
    output = json.dumps(frame(models=models))
    proc, call = run(tmp_path, "max", "--fix", output=output, model=model)
    assert proc.returncode == 0, proc.stderr
    assert proc.stdout == REVIEW + "\n"
    assert call is not None
    assert call.argv[-1] == "/code-review max --fix"
    settings = cast("object", json.loads(call.argv[call.argv.index("--settings") + 1]))
    assert settings == {"env": {"CLAUDE_CODE_SUBAGENT_MODEL": model}}


def test_review_on_opus_that_ran_on_fable_fails(tmp_path: Path) -> None:
    proc, _ = run(tmp_path, "max", output=json.dumps(frame()), model="opus")
    assert proc.returncode == 1
    assert proc.stdout == ""
    assert "did not run on opus; models used: claude-fable-5-2" in proc.stderr


def test_missing_jq_is_a_usage_error(tmp_path: Path) -> None:
    proc, call = run(tmp_path, "xhigh", extra_env={"PATH": str(tmp_path / "bin")})
    assert proc.returncode == 2
    assert call is None
    assert "jq is not installed" in proc.stderr


def test_unset_home_is_a_usage_error(tmp_path: Path) -> None:
    bin_dir = install_claude(tmp_path, FAKE_CLAUDE)
    proc = subprocess.run(
        [str(SCRIPT), "fable", "xhigh"],
        env={"PATH": f"{bin_dir}{os.pathsep}{os.environ['PATH']}"},
        stdin=subprocess.DEVNULL,
        capture_output=True,
        text=True,
        timeout=TIMEOUT,
        check=False,
    )
    assert proc.returncode == 2
    assert "HOME is not set" in proc.stderr


@pytest.mark.parametrize(
    "host",
    [
        "https://api.fireworks.ai/inference",
        "https://api.anthropic.com.example.invalid",
        "http://api.anthropic.com",
    ],
)
def test_another_provider_sends_the_review_back_to_the_session(
    tmp_path: Path, host: str
) -> None:
    proc, call = run(
        tmp_path,
        "xhigh",
        "--fix",
        extra_env={"ANTHROPIC_BASE_URL": host, "CLAUDE_CODE_SUBAGENT_MODEL_FORCE": "1"},
    )
    assert proc.returncode == 3
    assert call is None
    assert "run /code-review xhigh --fix in this session instead" in proc.stderr
    assert host not in proc.stderr
    assert "bring the change here" not in proc.stderr


def test_another_provider_cannot_review_the_dash_c_directory(tmp_path: Path) -> None:
    tree = tmp_path / "tree"
    tree.mkdir()
    proc, call = run(
        tmp_path,
        "xhigh",
        "--fix",
        options=("-C", str(tree)),
        extra_env={
            "ANTHROPIC_BASE_URL": "https://api.fireworks.ai/inference",
            "CLAUDE_CODE_SUBAGENT_MODEL_FORCE": "1",
        },
    )
    assert proc.returncode == 3
    assert call is None
    assert f"not {tree}: bring the change here" in proc.stderr
    assert "run /code-review xhigh --fix in this session instead" in proc.stderr


@pytest.mark.parametrize("force", ["", "0", "true"])
def test_another_host_without_forced_subagents_is_refused(
    tmp_path: Path, force: str
) -> None:
    host = "http://localhost:4000"
    proc, call = run(
        tmp_path,
        "xhigh",
        extra_env={
            "ANTHROPIC_BASE_URL": host,
            "CLAUDE_CODE_SUBAGENT_MODEL_FORCE": force,
        },
    )
    assert proc.returncode == 2
    assert call is None
    assert "would send its credentials there" in proc.stderr
    assert host not in proc.stderr


def test_another_provider_needs_no_jq(tmp_path: Path) -> None:
    proc, call = run(
        tmp_path,
        "xhigh",
        extra_env={
            "ANTHROPIC_BASE_URL": "https://api.fireworks.ai/inference",
            "CLAUDE_CODE_SUBAGENT_MODEL_FORCE": "1",
            "PATH": str(tmp_path / "bin"),
        },
    )
    assert proc.returncode == 3
    assert call is None


@pytest.mark.parametrize(
    "host", ["", "https://api.anthropic.com", "https://api.anthropic.com/v1"]
)
def test_the_anthropic_api_host_is_allowed(tmp_path: Path, host: str) -> None:
    proc, call = run(tmp_path, "xhigh", extra_env={"ANTHROPIC_BASE_URL": host})
    assert proc.returncode == 0, proc.stderr
    assert call is not None
