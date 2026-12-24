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

# Exercises the status line script end to end: each case feeds it the JSON
# Claude Code sends and checks the rendered line. The script runs the way
# Claude Code runs it — by path, under its own #!/bin/bash — with starship
# and the clock shimmed so the left segment and every countdown are exact,
# and curl and the keychain shimmed so the usage and pool fetches can be driven
# through their success and failure paths without reaching the network.

import json
import os
import shutil
import subprocess
import time
from decimal import ROUND_HALF_UP, Decimal
from pathlib import Path
from typing import final

import pytest

REPO = Path(__file__).resolve().parents[1]
SCRIPT = REPO / "home/dot_claude/executable_statusline.sh"
BOLD = "\x1b[1m"
NOBOLD = "\x1b[22m"
HOUR = 3600
FIVE_HOURS = 5 * HOUR
WEEK = 7 * 24 * HOUR
# The script refetches usage once its cache is this old.
CACHE_TTL = 600
# The clock the script sees. It must stay close to real time so a cache
# written moments ago counts as fresh.
NOW = int(time.time())
# What the starship shim's colored, padded output must be reduced to.
LEFT = "main (abc1234) [!]"
FABLE_USAGE = {
    "limits": [{"scope": {"model": {"display_name": "Fable"}}, "percent": 45.7}]
}
TOKEN = "test-oauth-token"  # noqa: S105 -- a fake, checked only for placement
CREDENTIALS = {"claudeAiOauth": {"accessToken": TOKEN}}

STARSHIP_SHIM = r"""
[[ -n "${STATUSLINE_TEST_STARSHIP_FAIL:-}" ]] && exit 1
case "$2" in
    git_branch) printf ' \033[1;35m main\033[0m ' ;;
    git_commit) printf '\033[32m(abc1234)\033[0m ' ;;
    git_status) printf '\033[31m[!]\033[0m ' ;;
    *) exit 1 ;;
esac
"""

# Records the call, the URL, the argv, the proxy variable and the headers
# (including any read from an @file, as curl would), then answers as
# STATUSLINE_TEST_CURL directs, or STATUSLINE_TEST_POOL_CURL for the pool path:
# a body written to the -o file, or one of curl's failure exit codes.
CURL_SHIM = r"""
log="$STATUSLINE_TEST_LOG"
printf '%s\n' curl >> "$log/calls"
for url; do :; done
printf '%s\n' "$url" >> "$log/urls"
mode="${STATUSLINE_TEST_CURL:-}"
response="${STATUSLINE_TEST_RESPONSE:-}"
if [[ "$url" == */__cog__/pool ]]; then
    mode="${STATUSLINE_TEST_POOL_CURL:-}"
    response="${STATUSLINE_TEST_POOL_RESPONSE:-}"
fi
printf '%s\n' "$*" > "$log/curl.argv"
printf '%s' "${HTTPS_PROXY-unset}" > "$log/curl.proxy"
: > "$log/curl.headers"
out=''
while (($#)); do
    case "$1" in
        -H)
            shift
            if [[ "$1" == @* ]]; then
                cat "${1#@}" >> "$log/curl.headers"
            else
                printf '%s\n' "$1" >> "$log/curl.headers"
            fi
            ;;
        -o)
            shift
            out="$1"
            ;;
    esac
    shift
done
case "$mode" in
    ok) printf '%s' "$response" > "$out" ;;
    garbage) printf 'not json' > "$out" ;;
    http-error) exit 22 ;;
    noisy-http-error) echo 'curl: (22) error: 503' >&2; exit 22 ;;
    timeout) exit 28 ;;
    *) exit 1 ;;
esac
"""

# Prints the keychain item when the test provides one; otherwise fails the
# way `security` does when the item is missing.
SECURITY_SHIM = r"""
printf '%s\n' security >> "$STATUSLINE_TEST_LOG/calls"
[[ -n "${STATUSLINE_TEST_KEYCHAIN:-}" ]] || exit 44
printf '%s\n' "$STATUSLINE_TEST_KEYCHAIN"
"""


def window(used: object, left: float) -> dict[str, object]:
    """A rate-limit window `used` percent spent, resetting `left` seconds from now."""
    return {"used_percentage": used, "resets_at": NOW + left}


# A subscriber session 100 hours before the weekly reset, so 40% of the week
# has elapsed. The Fable segment only appears in such a session.
SUBSCRIBER = {"rate_limits": {"seven_day": window(40, 100 * HOUR)}}
# FABLE_USAGE's 45.7%, floored, is ahead of that pace.
FABLE_SEGMENT = f"Fable {BOLD}55%{NOBOLD}"


# A made-up proxy URL, whose key must appear nowhere.
PROXY_KEY = "k" * 43
PROXY = f"http://cog:{PROXY_KEY}@[::1]:17443"
POOL_URL = "https://api.anthropic.com/__cog__/pool"
USAGE_URL = "https://api.anthropic.com/api/oauth/usage"
# The gateway's clock, years from the one the script sees, so any duration
# taken from the local clock is visibly wrong.
POOL_NOW = 1_000_000_000_000


def bucket(
    name: str, used: float, left: float, *, estimated: bool = False
) -> dict[str, object]:
    return {
        "bucket": name,
        "utilization": used,
        "expires": POOL_NOW + round(left * 1000),
        "estimated": estimated,
    }


def account(
    name: str,
    *buckets: dict[str, object],
    held: float | None = None,
    hold: str = "limit",
    hold_estimated: bool | None = None,
) -> dict[str, object]:
    return {
        "name": name,
        "held": held is not None,
        "heldUntil": None if held is None else POOL_NOW + round(held * 1000),
        "hold": None if held is None else hold,
        "holdEstimated": (None if held is None else bool(hold_estimated)),
        "buckets": list(buckets),
    }


def pool_answer(
    *accounts: dict[str, object], current: str | None = None, now: float = POOL_NOW
) -> dict[str, object]:
    return {
        "state": "usable",
        "now": now,
        "current": current,
        "accounts": list(accounts),
    }


def shim(target: Path, body: str) -> None:
    _ = target.write_text(f"#!/bin/bash\n{body}")
    target.chmod(0o755)


@final
class Statusline:
    def __init__(self, home: Path) -> None:
        self.home = home
        self.usage = home / "cache" / "claude-code-statusline" / "usage.json"
        self.usage.parent.mkdir(parents=True)
        self.pool = self.usage.parent / "pool.json"
        self.log = home / "log"
        self.log.mkdir()
        shims = home / "shims"
        shims.mkdir()
        self.env = dict(os.environ)
        for name in ("CLAUDE_CODE_OAUTH_TOKEN", "HTTPS_PROXY", "https_proxy"):
            _ = self.env.pop(name, None)
        self.env.update(
            PATH=f"{shims}:{os.environ['PATH']}",
            HOME=str(home),
            XDG_CACHE_HOME=str(home / "cache"),
            STATUSLINE_TEST_LOG=str(self.log),
        )
        shim(shims / "starship", STARSHIP_SHIM)
        shim(shims / "curl", CURL_SHIM)
        shim(shims / "security", SECURITY_SHIM)
        # A file that the script writes is stamped by the real clock, which is
        # never earlier than the frozen one; cap it so that it reads as fresh.
        shim(
            shims / "date",
            rf"""
if [[ $# -eq 1 && "$1" == "+%s" ]]; then
    printf '%s\n' {NOW}
elif [[ $# -eq 3 && "$1" == "-r" && "$3" == "+%s" ]] &&
    [[ -z "${{STATUSLINE_TEST_REAL_MTIME:-}}" ]]; then
    mtime=$(/bin/date "$@") || exit
    printf '%s\n' $((mtime > {NOW} ? {NOW} : mtime))
else
    exec /bin/date "$@"
fi
""",
        )

    def cache(self, usage: object, *, age: float = 0) -> None:
        """Seed the usage cache, `age` seconds old by the script's clock."""
        _ = self.usage.write_text(json.dumps(usage))
        os.utime(self.usage, (NOW - age, NOW - age))

    def seed_pool(self, answer: object, *, age: float = 0) -> None:
        _ = self.pool.write_text(json.dumps(answer))
        os.utime(self.pool, (NOW - age, NOW - age))

    def pool_curl(
        self, mode: str, response: object = None, *, raw: str | None = None
    ) -> None:
        self.env["STATUSLINE_TEST_POOL_CURL"] = mode
        self.env["STATUSLINE_TEST_POOL_RESPONSE"] = (
            json.dumps(response) if raw is None else raw
        )

    def mac_pooled(self, proxy: str = PROXY) -> None:
        self.env["OSTYPE"] = "darwin25.0"
        self.env["HTTPS_PROXY"] = proxy

    def linux_pooled(self, token: str = "cog\n") -> None:  # noqa: S107 -- placeholder
        marker = self.home / "cog-gateway"
        _ = marker.write_text("cloudflare\n")
        secret = self.home / ".config" / "secrets" / "CLAUDE_CODE_OAUTH_TOKEN"
        secret.parent.mkdir(parents=True)
        _ = secret.write_text(token)
        self.env["OSTYPE"] = "linux-gnu"
        self.env["DOTFILES_GATEWAY_MARKER"] = str(marker)

    def urls(self) -> list[str]:
        log = self.log / "urls"
        return log.read_text().split() if log.exists() else []

    def credentials(self, content: object) -> None:
        path = self.home / ".claude" / ".credentials.json"
        path.parent.mkdir()
        _ = path.write_text(json.dumps(content))

    def curl(self, mode: str, response: object = None) -> None:
        """Have the curl shim answer with `response`, or fail as `mode` says."""
        self.env["STATUSLINE_TEST_CURL"] = mode
        self.env["STATUSLINE_TEST_RESPONSE"] = json.dumps(response)

    def calls(self) -> list[str]:
        """The fetch commands the script ran, in order."""
        log = self.log / "calls"
        return log.read_text().split() if log.exists() else []

    def headers(self) -> list[str]:
        return (self.log / "curl.headers").read_text().splitlines()

    def run(self, payload: object = None) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [str(SCRIPT)],
            input="" if payload is None else json.dumps(payload),
            capture_output=True,
            text=True,
            env=self.env,
            cwd=self.home,
            check=False,
        )

    def line(self, payload: object = None) -> str:
        result = self.run(payload)
        assert result.returncode == 0, result.stderr
        assert result.stderr == ""
        return result.stdout

    def render(self, payload: object = None, *, usage: object = None) -> str:
        """Render against a fresh cache holding `usage`, so nothing is fetched."""
        self.cache({} if usage is None else usage)
        line = self.line(payload)
        assert self.calls() == [], "the script tried to fetch usage"
        return line


@pytest.fixture
def statusline(tmp_path: Path) -> Statusline:
    return Statusline(tmp_path)


def test_subscription_session(statusline: Statusline) -> None:
    line = statusline.render(
        {
            "model": {"display_name": "Fable 5.1"},
            "effort": {"level": "high"},
            "cost": {"total_cost_usd": 1.234},
            "rate_limits": {
                "five_hour": window(13, 4 * HOUR + 32 * 60 + 30),
                "seven_day": window(38, 42 * HOUR + 30 * 60),
            },
        },
        usage=FABLE_USAGE,
    )
    # 13% used 27 minutes into the five-hour window is ahead of pace, so
    # bold; 38% used 125 hours into the week is not. The cost stays hidden
    # until the week is used up.
    right = f"4:32 {BOLD}87%{NOBOLD} · 42h 62% · Fable 55%"
    assert line == f" {LEFT} · Fable 5.1 high · {right}"


@pytest.mark.parametrize(
    ("left", "label"),
    [
        (WEEK + HOUR, "168h"),  # clock skew past the reset is clamped
        (WEEK, "168h"),
        (WEEK - 1, "167h"),
        (42 * HOUR, "42h"),
        (42 * HOUR - 1, "41h"),
        (HOUR, "1h"),
        (HOUR - 1, "0h"),
        (0, "0h"),
        (-HOUR, "0h"),  # a reset that has already passed
    ],
)
def test_week_label_counts_down_whole_hours(
    statusline: Statusline, left: int, label: str
) -> None:
    line = statusline.render({"rate_limits": {"seven_day": window(0, left)}})
    assert line == f" {LEFT} · {label} 100% · Fable ??"


@pytest.mark.parametrize(
    "limit",
    [{"used_percentage": 38}, {"used_percentage": 38, "resets_at": "soon"}],
)
def test_week_label_falls_back_without_reset_time(
    statusline: Statusline, limit: dict[str, object]
) -> None:
    line = statusline.render({"rate_limits": {"seven_day": limit}})
    assert line == f" {LEFT} · week 62%"


@pytest.mark.parametrize(
    ("left", "clock"),
    [
        (FIVE_HOURS + 5, "5:00"),
        (FIVE_HOURS, "5:00"),
        (FIVE_HOURS - 1, "4:59"),
        (61, "0:01"),
        (59, "0:00"),
        (0, "0:00"),
        (-5, "0:00"),
    ],
)
def test_five_hour_clock_counts_down(
    statusline: Statusline, left: int, clock: str
) -> None:
    line = statusline.render({"rate_limits": {"five_hour": window(0, left)}})
    assert line == f" {LEFT} · {clock} 100% · Fable ??"


@pytest.mark.parametrize(("used", "segment"), [(60, f"{BOLD}40%{NOBOLD}"), (40, "60%")])
def test_bold_marks_usage_ahead_of_pace(
    statusline: Statusline, used: int, segment: str
) -> None:
    # 100 hours left means 68 hours elapsed, 40% of the week.
    line = statusline.render({"rate_limits": {"seven_day": window(used, 100 * HOUR)}})
    assert line == f" {LEFT} · 100h {segment} · Fable ??"


def test_fable_shares_the_weekly_pace(statusline: Statusline) -> None:
    line = statusline.render(SUBSCRIBER, usage=FABLE_USAGE)
    assert line == f" {LEFT} · 100h 60% · {FABLE_SEGMENT}"


@pytest.mark.parametrize(
    "usage",
    [
        {"limits": [{"scope": {"model": {"display_name": "Opus"}}, "percent": 10}]},
        {},  # a cached fetch failure
        {"limits": "unexpected"},
    ],
)
def test_fable_shows_unknown_without_a_cached_figure(
    statusline: Statusline, usage: object
) -> None:
    assert (
        statusline.render(SUBSCRIBER, usage=usage) == f" {LEFT} · 100h 60% · Fable ??"
    )


def test_fable_needs_a_subscriber_session(statusline: Statusline) -> None:
    payload = {"model": {"display_name": "Fable 5.1"}}
    assert statusline.render(payload, usage=FABLE_USAGE) == f" {LEFT} · Fable 5.1"


def test_api_key_session_always_shows_cost(statusline: Statusline) -> None:
    line = statusline.render(
        {
            "model": {"display_name": "Opus 5 (1M context)"},
            "cost": {"total_cost_usd": 1.234},
        }
    )
    assert line == f" {LEFT} · Opus 5 (1M) · $1.23"
    assert statusline.render({"cost": {"total_cost_usd": 0}}) == f" {LEFT}"


@pytest.mark.parametrize(
    ("used", "tail"),
    [
        (99, f"{BOLD}1%{NOBOLD} · Fable ??"),
        (100, f"{BOLD}0%{NOBOLD} · Fable ?? · $0.50"),
    ],
)
def test_subscription_shows_cost_once_the_week_is_used_up(
    statusline: Statusline, used: int, tail: str
) -> None:
    line = statusline.render(
        {
            "cost": {"total_cost_usd": 0.5},
            "rate_limits": {"seven_day": window(used, 10 * HOUR)},
        }
    )
    assert line == f" {LEFT} · 10h {tail}"


def test_json_values_are_normalized(statusline: Statusline) -> None:
    # Percentages round, reset times floor, and wrong-typed fields are
    # treated as absent rather than aborting the line.
    line = statusline.render(
        {
            "model": {"display_name": 5},
            "effort": {"level": "high"},
            "rate_limits": {
                "five_hour": window("13", 59 * 60 + 59.9),
                "seven_day": window(37.6, 42 * HOUR + 0.9),
            },
        }
    )
    assert line == f" {LEFT} · 0:59 · 42h 62% · Fable ??"


@pytest.mark.parametrize("payload", [None, {}])
def test_empty_input(statusline: Statusline, payload: object) -> None:
    assert statusline.render(payload) == f" {LEFT}"


def test_starship_failure_aborts(statusline: Statusline) -> None:
    statusline.env["STATUSLINE_TEST_STARSHIP_FAIL"] = "1"
    result = statusline.run({"model": {"display_name": "Fable 5.1"}})
    assert result.returncode != 0
    assert result.stdout == ""


def test_first_run_fetches_usage(statusline: Statusline) -> None:
    statusline.credentials(CREDENTIALS)
    statusline.curl("ok", FABLE_USAGE)
    shutil.rmtree(statusline.usage.parent)  # not even the cache directory yet
    assert statusline.line(SUBSCRIBER) == f" {LEFT} · 100h 60% · {FABLE_SEGMENT}"
    assert json.loads(statusline.usage.read_text()) == FABLE_USAGE
    assert not list(statusline.usage.parent.glob("usage.json.*")), "temp file left"
    # The credentials file supplied the token, so the keychain was not
    # consulted; the token travelled in a header file and never in argv.
    assert statusline.calls() == ["curl"]
    argv = (statusline.log / "curl.argv").read_text()
    assert "https://api.anthropic.com/api/oauth/usage" in argv
    assert TOKEN not in argv
    assert f"Authorization: Bearer {TOKEN}" in statusline.headers()
    assert "anthropic-beta: oauth-2025-04-20" in statusline.headers()


@pytest.mark.parametrize(
    ("proxy", "seen"),
    [
        ("http://corp.example:3128", "http://corp.example:3128"),
        (None, "unset"),
    ],
    ids=["another-proxy", "no-proxy"],
)
def test_usage_is_fetched_with_the_environments_proxy(
    statusline: Statusline, proxy: str | None, seen: str
) -> None:
    statusline.credentials(CREDENTIALS)
    statusline.curl("ok", FABLE_USAGE)
    if proxy is not None:
        statusline.env["HTTPS_PROXY"] = proxy
    assert statusline.line(SUBSCRIBER) == f" {LEFT} · 100h 60% · {FABLE_SEGMENT}"
    assert (statusline.log / "curl.proxy").read_text() == seen


def test_the_environments_oauth_token_is_not_the_usage_token(
    statusline: Statusline,
) -> None:
    statusline.env["CLAUDE_CODE_OAUTH_TOKEN"] = "env-token"  # noqa: S105
    statusline.credentials(CREDENTIALS)
    statusline.curl("ok", FABLE_USAGE)
    assert statusline.line(SUBSCRIBER) == f" {LEFT} · 100h 60% · {FABLE_SEGMENT}"
    assert statusline.calls() == ["curl"]
    assert f"Authorization: Bearer {TOKEN}" in statusline.headers()
    assert "env-token" not in "".join(statusline.headers())


@pytest.mark.parametrize(
    ("age", "refetched"), [(CACHE_TTL, True), (CACHE_TTL - 1, False)]
)
def test_cache_is_refetched_once_stale(
    statusline: Statusline, age: int, *, refetched: bool
) -> None:
    statusline.credentials(CREDENTIALS)
    statusline.curl("ok", FABLE_USAGE)
    statusline.cache({}, age=age)
    segment = FABLE_SEGMENT if refetched else "Fable ??"
    assert statusline.line(SUBSCRIBER) == f" {LEFT} · 100h 60% · {segment}"
    assert statusline.calls() == (["curl"] if refetched else [])


@pytest.mark.parametrize("ahead", [1, 2 * HOUR])
def test_a_usage_cache_dated_after_the_clock_is_refetched(
    statusline: Statusline, ahead: int
) -> None:
    statusline.env["STATUSLINE_TEST_REAL_MTIME"] = "1"
    statusline.credentials(CREDENTIALS)
    statusline.curl("ok", FABLE_USAGE)
    statusline.cache({}, age=-ahead)
    assert statusline.line(SUBSCRIBER) == f" {LEFT} · 100h 60% · {FABLE_SEGMENT}"
    assert statusline.calls() == ["curl"]


def test_a_missing_cache_root_is_created_for_usage(statusline: Statusline) -> None:
    root = statusline.home / "new" / "cache"
    statusline.env["XDG_CACHE_HOME"] = str(root)
    statusline.credentials(CREDENTIALS)
    statusline.curl("ok", FABLE_USAGE)
    assert statusline.line(SUBSCRIBER) == f" {LEFT} · 100h 60% · {FABLE_SEGMENT}"
    assert (root / "claude-code-statusline" / "usage.json").exists()


def seed_temporaries(statusline: Statusline) -> tuple[list[Path], list[Path]]:
    directory = statusline.usage.parent
    hour_ago = time.time() - HOUR
    minutes_ago = time.time() - 3 * 60
    stale = [directory / "pool.json.AbCdEf", directory / "usage.json.GhIjKl"]
    old_kept = [directory / "pool.json.TooLong1", directory / "notes.txt"]
    recent = directory / "pool.json.MnOpQr"
    for path in [*stale, *old_kept]:
        _ = path.write_text("")
        os.utime(path, (hour_ago, hour_ago))
    _ = recent.write_text("")
    os.utime(recent, (minutes_ago, minutes_ago))
    folder = directory / "folder.json.AbCdEf"
    folder.mkdir()
    os.utime(folder, (hour_ago, hour_ago))
    return stale, [recent, *old_kept, folder]


def test_stale_temporary_files_are_swept_when_usage_is_fetched(
    statusline: Statusline,
) -> None:
    statusline.credentials(CREDENTIALS)
    statusline.curl("ok", FABLE_USAGE)
    stale, kept = seed_temporaries(statusline)
    assert statusline.line(SUBSCRIBER) == f" {LEFT} · 100h 60% · {FABLE_SEGMENT}"
    assert [path for path in stale if path.exists()] == []
    assert all(path.exists() for path in kept)


@pytest.mark.parametrize(
    ("ostype", "default_cache"),
    [("darwin25.0", "Library/Caches"), ("linux-gnu", ".cache")],
)
def test_default_cache_directory_depends_on_the_os(
    statusline: Statusline, ostype: str, default_cache: str
) -> None:
    del statusline.env["XDG_CACHE_HOME"]
    statusline.env["OSTYPE"] = ostype
    statusline.usage = (
        statusline.home / default_cache / "claude-code-statusline" / "usage.json"
    )
    statusline.usage.parent.mkdir(parents=True)
    assert statusline.render(SUBSCRIBER, usage=FABLE_USAGE) == (
        f" {LEFT} · 100h 60% · {FABLE_SEGMENT}"
    )


def test_keychain_supplies_the_token_without_a_credentials_file(
    statusline: Statusline,
) -> None:
    statusline.env["STATUSLINE_TEST_KEYCHAIN"] = json.dumps(CREDENTIALS)
    statusline.curl("ok", FABLE_USAGE)
    assert statusline.line(SUBSCRIBER) == f" {LEFT} · 100h 60% · {FABLE_SEGMENT}"
    assert statusline.calls() == ["security", "curl"]
    assert f"Authorization: Bearer {TOKEN}" in statusline.headers()


def test_keychain_backs_a_credentials_file_without_a_token(
    statusline: Statusline,
) -> None:
    statusline.credentials({"claudeAiOauth": {}})
    statusline.env["STATUSLINE_TEST_KEYCHAIN"] = json.dumps(CREDENTIALS)
    statusline.curl("ok", FABLE_USAGE)
    assert statusline.line(SUBSCRIBER) == f" {LEFT} · 100h 60% · {FABLE_SEGMENT}"
    assert statusline.calls() == ["security", "curl"]


@pytest.mark.parametrize("env_token", [None, "env-token"])
def test_no_token_means_no_request(
    statusline: Statusline, env_token: str | None
) -> None:
    if env_token is not None:
        statusline.env["CLAUDE_CODE_OAUTH_TOKEN"] = env_token
    statusline.curl("ok", FABLE_USAGE)
    assert statusline.line(SUBSCRIBER) == f" {LEFT} · 100h 60% · Fable ??"
    assert statusline.calls() == ["security"]
    assert json.loads(statusline.usage.read_text()) == {}


@pytest.mark.parametrize("failure", ["http-error", "timeout", "garbage"])
def test_failed_fetch_is_cached_and_not_retried(
    statusline: Statusline, failure: str
) -> None:
    statusline.credentials(CREDENTIALS)
    statusline.curl(failure)
    assert statusline.line(SUBSCRIBER) == f" {LEFT} · 100h 60% · Fable ??"
    assert json.loads(statusline.usage.read_text()) == {}
    assert not list(statusline.usage.parent.glob("usage.json.*")), "temp file left"
    # The failure is cached for as long as a success would be.
    statusline.curl("ok", FABLE_USAGE)
    assert statusline.line(SUBSCRIBER) == f" {LEFT} · 100h 60% · Fable ??"
    assert statusline.calls() == ["curl"]


def test_api_key_session_never_fetches(statusline: Statusline) -> None:
    statusline.credentials(CREDENTIALS)
    statusline.curl("ok", FABLE_USAGE)
    payload = {"model": {"display_name": "Fable 5.1"}}
    assert statusline.line(payload) == f" {LEFT} · Fable 5.1"
    assert statusline.calls() == []
    assert not statusline.usage.exists()


def test_unwritable_cache_directory_still_renders(statusline: Statusline) -> None:
    statusline.credentials(CREDENTIALS)
    statusline.curl("ok", FABLE_USAGE)
    shutil.rmtree(statusline.usage.parent)
    _ = statusline.usage.parent.write_text("")
    assert statusline.line(SUBSCRIBER) == f" {LEFT} · 100h 60% · Fable ??"
    assert statusline.calls() == []
    assert not statusline.usage.exists()


OWN_SEGMENTS = {
    "rate_limits": {
        "five_hour": window(13, 4 * HOUR + 32 * 60 + 30),
        "seven_day": window(38, 42 * HOUR + 30 * 60),
    }
}
OWN_TEXT = f"4:32 {BOLD}87%{NOBOLD} · 42h 62%"


def pooled(
    statusline: Statusline, *accounts: dict[str, object], current: str | None = None
) -> str:
    statusline.mac_pooled()
    statusline.seed_pool(pool_answer(*accounts, current=current))
    line = statusline.line()
    assert statusline.calls() == [], "the script fetched in a fresh cache"
    return line


def week_sum(line: str) -> str:
    prefix = f" {LEFT} · "
    assert line.startswith(prefix)
    assert ":" not in line, "the five-hour sum comes first"
    return line.removeprefix(prefix).split(" ")[0]


def jq_round(value: float) -> int:
    """`round(value)` as jq computes it: halves go away from zero, not to even."""
    return int(Decimal(value).quantize(Decimal(1), rounding=ROUND_HALF_UP))


def test_pooled_session_shows_the_pool_as_one(statusline: Statusline) -> None:
    statusline.mac_pooled()
    statusline.seed_pool(
        pool_answer(
            account("shields-msrl-com", held=62 * HOUR + 60),
            account(
                "shields2-msrl-com",
                bucket("7d", 0.31, 141 * HOUR),
                bucket("7d_oi", 0.06, 141 * HOUR),
            ),
            current="shields2-msrl-com",
        )
    )
    line = statusline.line({"model": {"display_name": "Fable 5.2"}, **OWN_SEGMENTS})
    # The account that is out has no reading, so it counts as unused, but it is
    # no capacity until it returns at 62h. By then the pool's rate has used
    # 71.2% of a week, and the 69% left in shields2's (31% used 27 hours in)
    # falls short of it; the 6% of the Fable window does not.
    assert line == (f" {LEFT} · Fable 5.2 · {BOLD}169%{NOBOLD} ƒ194% ●141h · out 62h")
    assert OWN_TEXT not in line
    assert "shields" not in line
    assert statusline.urls() == []


def test_the_pool_sums_its_accounts_and_lists_each_reset(
    statusline: Statusline,
) -> None:
    line = pooled(
        statusline,
        account(
            "c",
            bucket("5h", 0.1, 4 * HOUR + 12 * 60),
            bucket("7d", 0, 166 * HOUR + 1800),
            bucket("7d_oi", 0, 166 * HOUR + 1800),
        ),
        account(
            "a",
            bucket("5h", 0.03, 2 * HOUR + 30 * 60),
            bucket("7d", 0.99, 37 * HOUR + 1800),
            bucket("7d_oi", 0.51, 37 * HOUR + 1800),
        ),
        account(
            "b",
            bucket("7d", 0.59, 124 * HOUR + 1800),
            bucket("7d_oi", 0.45, 124 * HOUR + 1800),
        ),
    )
    assert line == f" {LEFT} · 287% 2:30/4:12 142% ƒ204% ○37/●124/●166h"


def test_resets_at_the_same_time_are_each_listed(statusline: Statusline) -> None:
    line = pooled(
        statusline,
        account("a", bucket("7d", 0.2, 50 * HOUR)),
        account("b", bucket("7d", 0.2, 50 * HOUR)),
    )
    assert line == f" {LEFT} · 160% ●50/●50h"


@pytest.mark.parametrize("names", [["a-one", "b-two"], ["a-one", "a-two"], ["solo"]])
def test_accounts_with_no_reading_are_unknown(
    statusline: Statusline, names: list[str]
) -> None:
    line = pooled(statusline, *(account(name) for name in names), current=names[0])
    assert line == f" {LEFT} · ??"


@pytest.mark.parametrize("current", ["a", "b", None, "elsewhere"])
def test_the_current_account_makes_no_difference(
    statusline: Statusline, current: str | None
) -> None:
    line = pooled(
        statusline,
        account("a", bucket("7d", 0.9, WEEK / 2)),
        account("b", bucket("7d", 0.9, WEEK / 2)),
        current=current,
    )
    assert line == f" {LEFT} · {BOLD}20%{NOBOLD} ●84/●84h"


@pytest.mark.parametrize(
    ("seconds", "text"),
    [
        (62 * HOUR, "out 62h"),
        (62 * HOUR + 59 * 60, "out 62h"),
        (HOUR, "out 1h"),
        (HOUR - 1, "out 59m"),
        (HOUR - 0.1, "out 59m"),
        (HOUR + 0.9, "out 1h"),
        (42 * 60, "out 42m"),
        (60, "out 1m"),
        (59.9, "out 0m"),
        (59, "out 0m"),
        (1, "out 0m"),
    ],
)
def test_held_account_shows_the_time_left(
    statusline: Statusline, seconds: float, text: str
) -> None:
    line = pooled(statusline, account("a", held=seconds))
    assert line == f" {LEFT} · {text}"


def test_a_held_accounts_reading_is_shown(statusline: Statusline) -> None:
    line = pooled(
        statusline,
        account("a", bucket("7d", 0.5, 10 * HOUR), held=HOUR),
        account("b", held=2 * HOUR),
    )
    # Every account is out, so the pool is dry until a returns.
    assert line == f" {LEFT} · {BOLD}150%{NOBOLD} ●10h · out 1h · out 2h"


@pytest.mark.parametrize(
    ("held_account", "text"),
    [
        (account("a", bucket("7d", 0.98, HOUR), held=HOUR), "○1h"),
        (account("a", bucket("7d", 0.97, HOUR), held=HOUR), "●1h · out 1h"),
        (account("a", bucket("7d", 1, HOUR), held=HOUR + 1), "○1h · out 1h"),
        (account("a", bucket("7d", 1, 42 * 60), held=42 * 60), "○0h · out 42m"),
        (
            account("a", bucket("7d", 1, HOUR), held=HOUR, hold_estimated=True),
            "○1h · out 1h",
        ),
        (account("a", bucket("7d", 1, HOUR, estimated=True), held=HOUR), "· out 1h"),
    ],
)
def test_out_is_omitted_only_when_the_weekly_reset_covers_it(
    statusline: Statusline, held_account: dict[str, object], text: str
) -> None:
    line = pooled(statusline, held_account)
    assert line == f" {LEFT} · {BOLD}0%{NOBOLD} {text}"


def test_a_weekly_reset_does_not_hide_another_accounts_hold(
    statusline: Statusline,
) -> None:
    line = pooled(
        statusline,
        account("a", bucket("7d", 1, HOUR), held=HOUR),
        account("b", held=HOUR),
    )
    assert line == f" {LEFT} · {BOLD}0%{NOBOLD} ○1h · out 1h"


def test_holds_come_in_the_order_the_accounts_come_back(
    statusline: Statusline,
) -> None:
    line = pooled(
        statusline,
        account("a", held=62 * HOUR),
        account("b", held=5 * 60, hold="refused"),
        account("c", held=HOUR),
    )
    assert line == f" {LEFT} · 401 5m · out 1h · out 62h"


@pytest.mark.parametrize(("hold", "text"), [("limit", "out 1h"), ("refused", "401 1h")])
def test_an_unread_account_beside_a_held_one_is_unknown(
    statusline: Statusline, hold: str, text: str
) -> None:
    line = pooled(statusline, account("a"), account("b", held=HOUR, hold=hold))
    assert line == f" {LEFT} · ?? · {text}"


@pytest.mark.parametrize(
    ("seconds", "text"),
    [(10 * 60 - 1, "401 9m"), (10 * 60, "401 10m"), (2 * HOUR, "401 2h")],
)
def test_an_account_whose_token_was_refused_says_so(
    statusline: Statusline, seconds: int, text: str
) -> None:
    # A refused account's reading is not counted.
    line = pooled(
        statusline,
        account("a", bucket("7d", 0.2, 10 * HOUR), held=seconds, hold="refused"),
    )
    assert line == f" {LEFT} · {text}"


@pytest.mark.parametrize("held", [0, -HOUR])
def test_a_hold_that_has_ended_is_not_a_hold(statusline: Statusline, held: int) -> None:
    line = pooled(statusline, account("a", bucket("7d", 0.5, 10 * HOUR), held=held))
    assert line == f" {LEFT} · 50% ●10h"


def test_buckets_come_in_a_fixed_order_and_others_are_ignored(
    statusline: Statusline,
) -> None:
    line = pooled(
        statusline,
        account(
            "a",
            bucket("7d_oi", 0.06, 100 * HOUR),
            bucket("30d", 0.9, 100 * HOUR),
            bucket("7d", 0.3, 100 * HOUR),
            bucket("5h", 0.13, 2 * HOUR + 30 * 60),
        ),
    )
    assert line == f" {LEFT} · 87% 2:30 70% ƒ94% ●100h"


@pytest.mark.parametrize(
    ("buckets", "text"),
    [
        ([bucket("5h", 0.4, 90 * 60)], "60% 1:30"),
        ([bucket("7d", 0.4, 100 * HOUR)], "60% ●100h"),
        ([bucket("7d_oi", 0.4, 100 * HOUR)], "ƒ60%"),
        ([bucket("30d", 0.4, 100 * HOUR)], "??"),
        ([], "??"),
        ([bucket("7d", 0.4, 0)], "??"),  # reset at the answer's now
        ([bucket("7d", 0.4, -HOUR)], "??"),
        ([bucket("7d", 0.4, -HOUR), bucket("5h", 0.4, 90 * 60)], "60% 1:30"),
    ],
)
def test_each_bucket_and_what_is_unknown(
    statusline: Statusline, buckets: list[dict[str, object]], text: str
) -> None:
    line = pooled(statusline, account("a", *buckets))
    # Every bucket here is behind pace, so none is bold.
    assert line == f" {LEFT} · {text}"


def test_a_window_appears_only_with_a_reading(statusline: Statusline) -> None:
    # b has no five-hour reading, but counts as unused in that window.
    line = pooled(
        statusline,
        account("a", bucket("5h", 0.4, 90 * 60)),
        account("b", bucket("7d", 0.4, 100 * HOUR)),
    )
    assert line == f" {LEFT} · 160% 1:30 160% ●100h"


@pytest.mark.parametrize(
    ("used", "text"),
    [
        (0, "100% ●100h"),
        (0.005, "99% ●100h"),
        (0.394, "61% ●100h"),
        (0.974, f"{BOLD}3%{NOBOLD} ●100h"),
        (0.975, f"{BOLD}2%{NOBOLD} ○100h"),
        (0.994, f"{BOLD}1%{NOBOLD} ○100h"),
        (0.995, f"{BOLD}0%{NOBOLD} ○100h"),
        (1, f"{BOLD}0%{NOBOLD} ○100h"),
        (2.5, f"{BOLD}0%{NOBOLD} ○100h"),
        (-0.5, "100% ●100h"),
    ],
)
def test_remaining_percent_is_rounded_and_clamped(
    statusline: Statusline, used: float, text: str
) -> None:
    # 100 hours left means 40% of the week has gone; bold only if used more.
    line = pooled(statusline, account("a", bucket("7d", used, 100 * HOUR)))
    assert line == f" {LEFT} · {text}"


@pytest.mark.parametrize(
    ("left", "clock", "hours"),
    [
        (FIVE_HOURS + 100, "5:00", None),
        (FIVE_HOURS, "5:00", None),
        (FIVE_HOURS - 1, "4:59", None),
        (11 * 60, "0:11", None),
        (10 * 60, "0:10", None),
        (9 * 60, "0:09", None),
        (61, "0:01", None),
        (59.9, "0:00", None),
        (59, "0:00", None),
        (WEEK + HOUR, None, "●168h"),
        (WEEK - 1, None, "●167h"),
        (HOUR - 0.1, None, "●0h"),
        (HOUR - 1, None, "●0h"),
    ],
)
def test_times_left_are_clamped_and_floored(
    statusline: Statusline, left: float, clock: str | None, hours: str | None
) -> None:
    name = "5h" if clock else "7d"
    line = pooled(statusline, account("a", bucket(name, 0, left)))
    assert line == f" {LEFT} · 100% {clock or hours}"


@pytest.mark.parametrize(
    ("name", "left", "text"),
    [
        # Halfway through the window, 60% used is ahead of pace and 40% is not.
        ("5h", FIVE_HOURS / 2, "{} 2:30"),
        ("7d", WEEK / 2, "{} ●84h"),
        ("7d_oi", WEEK / 2, "ƒ{}"),
    ],
)
@pytest.mark.parametrize(("used", "ahead"), [(0.6, True), (0.4, False)])
def test_each_window_is_bold_when_usage_runs_ahead_of_it(
    statusline: Statusline,
    name: str,
    left: float,
    text: str,
    used: float,
    *,
    ahead: bool,
) -> None:
    pct = f"{100 - jq_round(used * 100)}%"
    shown = f"{BOLD}{pct}{NOBOLD}" if ahead else pct
    line = pooled(statusline, account("a", bucket(name, used, left)))
    assert line == f" {LEFT} · {text.format(shown)}"


@pytest.mark.parametrize(
    ("name", "left", "text"),
    [
        ("5h", FIVE_HOURS / 2, "{} 2:30"),
        ("7d", WEEK / 2, "{} ●84h"),
        ("7d_oi", WEEK / 2, "ƒ{}"),
    ],
)
@pytest.mark.parametrize(("used", "ahead"), [(0.5, False), (0.51, True)])
def test_run_rate_is_exact_at_the_boundary(
    statusline: Statusline,
    name: str,
    left: float,
    text: str,
    used: float,
    *,
    ahead: bool,
) -> None:
    # 50% used halfway through a window is not ahead; 51% is.
    line = pooled(statusline, account("a", bucket(name, used, left)))
    pct = f"{100 - jq_round(used * 100)}%"
    shown = text.format(f"{BOLD}{pct}{NOBOLD}" if ahead else pct)
    assert line == f" {LEFT} · {shown}"


@pytest.mark.parametrize(
    ("name", "left", "text"),
    [
        ("5h", FIVE_HOURS / 2, "{} 2:30/2:30"),
        ("7d", WEEK / 2, "{} ●84/●84h"),
        ("7d_oi", WEEK / 2, "ƒ{}"),
    ],
)
@pytest.mark.parametrize(("used", "ahead"), [(0.5, False), (0.51, True)])
def test_pool_run_rate_is_exact_at_the_boundary(
    statusline: Statusline,
    name: str,
    left: float,
    text: str,
    used: float,
    *,
    ahead: bool,
) -> None:
    # Two accounts halfway through their windows sustain 100% between them.
    line = pooled(
        statusline,
        account("a", bucket(name, 0.5, left)),
        account("b", bucket(name, used, left)),
    )
    pct = f"{150 - jq_round(used * 100)}%"
    shown = text.format(f"{BOLD}{pct}{NOBOLD}" if ahead else pct)
    assert line == f" {LEFT} · {shown}"


def test_an_idle_account_keeps_the_pool_on_pace(statusline: Statusline) -> None:
    # 60% used halfway through the week is ahead for one account, not for two.
    line = pooled(statusline, account("a", bucket("7d", 0.6, WEEK / 2)), account("b"))
    assert line == f" {LEFT} · 140% ●84h"


def test_elapsed_time_is_weighted_by_use(statusline: Statusline) -> None:
    # The oldest window is nearly unused, so it does not stretch the pool's
    # time: 33% over a use-weighted 36 hours is 132% by b's reset, more than its
    # 70%. Over the plain mean of 90 hours it would be 52.8%. a's hold has a
    # stand-in end, so a offers nothing, and its reset is not the first.
    line = pooled(
        statusline,
        account(
            "a",
            bucket("7d", 0.03, WEEK - 6.5 * 24 * HOUR),
            held=5 * 60,
            hold_estimated=True,
        ),
        account("b", bucket("7d", 0.3, WEEK - 24 * HOUR)),
    )
    assert line == f" {LEFT} · {BOLD}70%{NOBOLD} ●12/●144h · out 5m"


def test_a_reading_with_no_reset_does_not_hide_a_fast_account(
    statusline: Statusline,
) -> None:
    # The gateway gives a reading with no reset an hour to live, which looks
    # like a window nearly over and, taken for a reset, would be the first.
    line = pooled(
        statusline,
        account("a", bucket("7d", 0.02, HOUR, estimated=True)),
        account("b", bucket("7d", 0.6, WEEK - 24 * HOUR)),
    )
    assert line == f" {LEFT} · {BOLD}138%{NOBOLD} ●144h"


def test_a_reading_with_no_reset_lists_no_time(statusline: Statusline) -> None:
    line = pooled(
        statusline,
        account(
            "a",
            bucket("5h", 0.1, HOUR, estimated=True),
            bucket("7d", 0.2, HOUR, estimated=True),
        ),
        account("b", bucket("5h", 0.3, 4 * HOUR)),
    )
    assert line == f" {LEFT} · 160% 4:00 180%"


@pytest.mark.parametrize(("hold", "held"), [("refused", 5 * 60), ("limit", WEEK)])
def test_a_held_account_with_no_reading_is_no_capacity_until_the_hold_ends(
    statusline: Statusline, hold: str, held: float
) -> None:
    line = pooled(
        statusline,
        account("a", bucket("7d", 0.6, WEEK / 2)),
        account("b", held=held, hold=hold),
    )
    assert week_sum(line) == f"{BOLD}40%{NOBOLD}"


def test_an_account_at_its_limit_counts_only_where_it_has_a_reading(
    statusline: Statusline,
) -> None:
    # Back in 6 hours with its week, a keeps the pool on pace there and counts
    # in its sum; it is out for all of b's five hours, so it adds nothing to
    # that sum and leaves b ahead.
    line = pooled(
        statusline,
        account("a", bucket("7d", 0.3, WEEK / 2), held=6 * HOUR),
        account("b", bucket("5h", 0.6, FIVE_HOURS / 2), bucket("7d", 0.6, WEEK / 2)),
    )
    assert line == f" {LEFT} · {BOLD}40%{NOBOLD} 2:30 110% ●84/●84h · out 6h"


def test_a_held_accounts_remainder_waits_for_its_hold_to_end(
    statusline: Statusline,
) -> None:
    # The pool uses 1.18% an hour, so b's 40% lasts 34 hours, but a's 90% is
    # out of reach for 60.
    line = pooled(
        statusline,
        account("a", bucket("7d", 0.1, 160 * HOUR), held=60 * HOUR),
        account("b", bucket("7d", 0.6, 100 * HOUR)),
    )
    assert line == f" {LEFT} · {BOLD}130%{NOBOLD} ●100/●160h · out 60h"


def test_a_refused_hold_that_has_ended_is_capacity_again(
    statusline: Statusline,
) -> None:
    line = pooled(
        statusline,
        account("a", bucket("7d", 0.6, WEEK / 2)),
        account("b", held=-5 * 60, hold="refused"),
    )
    assert line == f" {LEFT} · 140% ●84h"


def test_a_held_accounts_use_counts(statusline: Statusline) -> None:
    # 110% in half a week outruns the 90% on offer before the resets.
    line = pooled(
        statusline,
        account("a", bucket("7d", 1, WEEK / 2), held=WEEK / 2),
        account("b", bucket("7d", 0.1, WEEK / 2)),
    )
    assert line == f" {LEFT} · {BOLD}90%{NOBOLD} ○84/●84h"


def test_a_refused_accounts_use_does_not_count(statusline: Statusline) -> None:
    line = pooled(
        statusline,
        account("a", bucket("7d", 1, WEEK / 2), held=5 * 60, hold="refused"),
        account("b", bucket("7d", 0.1, WEEK / 2)),
        account("c"),
    )
    assert line == f" {LEFT} · 190% ●84h · 401 5m"


@pytest.mark.parametrize("left", [WEEK, WEEK + HOUR, 1])
def test_no_use_is_never_ahead(statusline: Statusline, left: float) -> None:
    line = pooled(statusline, account("a", bucket("7d", 0, left)))
    assert BOLD + "100%" not in line


def test_each_window_shows_its_own_bold(statusline: Statusline) -> None:
    # The pool is ahead on the week but not on the five hours, to which a,
    # held for half the week, adds nothing.
    line = pooled(
        statusline,
        account("a", bucket("7d", 0.5, 0.9 * WEEK), held=WEEK / 2),
        account("b", bucket("5h", 0.1, FIVE_HOURS / 2)),
    )
    assert line == f" {LEFT} · 90% 2:30 {BOLD}150%{NOBOLD} ●151h · out 84h"


def test_an_expired_reading_counts_for_nothing(statusline: Statusline) -> None:
    # Counted, the expired 100% would put the pool ahead.
    line = pooled(
        statusline,
        account("a", bucket("7d", 1, -HOUR)),
        account("b", bucket("7d", 0.9, WEEK / 2)),
    )
    assert line == f" {LEFT} · 110% ●84h"


def test_a_live_reading_after_an_expired_one_counts(statusline: Statusline) -> None:
    line = pooled(
        statusline,
        account("a", bucket("7d", 0.2, -HOUR), bucket("7d", 1, WEEK / 2)),
        account("b", bucket("7d", 0.1, WEEK / 2)),
    )
    assert line == f" {LEFT} · {BOLD}90%{NOBOLD} ○84/●84h"


def test_the_first_live_reading_of_a_window_counts(statusline: Statusline) -> None:
    # Counted, the second reading would put the pool ahead.
    line = pooled(
        statusline,
        account("a", bucket("7d", 0.3, WEEK / 2), bucket("7d", 1, WEEK / 2)),
        account("b", bucket("7d", 0.1, WEEK / 2)),
    )
    assert line == f" {LEFT} · 160% ●84/●84h"


@pytest.mark.parametrize(
    ("other", "total"),
    [
        # 250% counts as 100%: with b's 10%, 110% outruns the 90% left.
        (2.5, f"{BOLD}90%{NOBOLD}"),
        # -50% counts as 0%, leaving 10% against the 190% left.
        (-0.5, "190%"),
    ],
)
def test_use_is_clamped_before_it_is_summed(
    statusline: Statusline, other: float, total: str
) -> None:
    line = pooled(
        statusline,
        account("a", bucket("7d", other, WEEK / 2)),
        account("b", bucket("7d", 0.1, WEEK / 2)),
    )
    assert week_sum(line) == total


def test_a_reset_beyond_the_window_counts_no_elapsed_time(
    statusline: Statusline,
) -> None:
    # Below zero, a's elapsed time would cancel b's and put the pool ahead.
    line = pooled(
        statusline,
        account("a", bucket("7d", 0.01, WEEK + 100 * HOUR)),
        account("b", bucket("7d", 0.01, WEEK / 2)),
    )
    assert line == f" {LEFT} · 198% ●84/●168h"


def test_each_window_is_judged_for_the_pool_on_its_own(
    statusline: Statusline,
) -> None:
    # Ahead on the five hours and on Fable, behind on the week.
    line = pooled(
        statusline,
        account(
            "a",
            bucket("5h", 0.9, FIVE_HOURS / 2),
            bucket("7d", 0.9, WEEK / 2),
            bucket("7d_oi", 0.9, WEEK / 2),
        ),
        account(
            "b",
            bucket("5h", 0.2, FIVE_HOURS / 2),
            bucket("7d", 0.05, WEEK / 2),
            bucket("7d_oi", 0.5, WEEK / 2),
        ),
    )
    assert line == (
        f" {LEFT} · {BOLD}90%{NOBOLD} 2:30/2:30 105% ƒ{BOLD}60%{NOBOLD} ●84/●84h"
    )


def test_the_pool_is_judged_only_until_the_first_reset(
    statusline: Statusline,
) -> None:
    # At 1.34 %/h, s2's 35% lasts 26 hours, longer than the 11 until s resets.
    line = pooled(
        statusline,
        account("s", bucket("7d", 1, 11 * HOUR), held=11 * HOUR),
        account("s2", bucket("7d", 0.65, 98 * HOUR)),
    )
    assert line == f" {LEFT} · 35% ○11/●98h"


@pytest.mark.parametrize(("used", "ahead"), [(0.41, False), (0.9, True)])
def test_a_dry_spell_counts_only_before_the_first_reset(
    statusline: Statusline, used: float, *, ahead: bool
) -> None:
    # At 2.45 %/h, the 63% on offer lasts past s's reset in 13 hours, though
    # the pool would be dry well before s2 resets at 100. At 3.38 %/h, 14% does
    # not last.
    line = pooled(
        statusline,
        account("s", bucket("7d", 0.98, 13 * HOUR)),
        account("s2", bucket("7d", 0.98, 100 * HOUR)),
        account("s3", bucket("7d", used, 142 * HOUR)),
    )
    pct = f"{104 - jq_round(used * 100)}%"
    assert week_sum(line) == (f"{BOLD}{pct}{NOBOLD}" if ahead else pct)


@pytest.mark.parametrize(
    ("held", "reading", "total", "ahead"),
    [
        (11 * HOUR, True, "35%", False),
        (120 * HOUR, True, "35%", True),
        (11 * HOUR, False, "135%", False),
    ],
)
def test_a_limit_hold_counts_until_it_ends(
    statusline: Statusline, held: float, total: str, *, reading: bool, ahead: bool
) -> None:
    buckets = [bucket("7d", 1, 11 * HOUR)] if reading else []
    line = pooled(
        statusline,
        account("s", *buckets, held=held),
        account("s2", bucket("7d", 0.65, 98 * HOUR)),
    )
    assert week_sum(line) == (f"{BOLD}{total}{NOBOLD}" if ahead else total)


@pytest.mark.parametrize(("estimated", "ahead"), [(False, False), (True, True)])
def test_a_stand_in_hold_is_no_capacity_at_all(
    statusline: Statusline, *, estimated: bool, ahead: bool
) -> None:
    # A hold of 5 minutes is capacity at its end, unless the gateway made up
    # that end.
    line = pooled(
        statusline,
        account("a", bucket("7d", 0.6, WEEK / 2)),
        account("b", held=5 * 60, hold_estimated=estimated),
    )
    assert week_sum(line) == (f"{BOLD}40%{NOBOLD}" if ahead else "140%")


@pytest.mark.parametrize(("estimated", "ahead"), [(False, False), (True, True)])
def test_a_stand_in_hold_outlasts_the_accounts_reset(
    statusline: Statusline, *, estimated: bool, ahead: bool
) -> None:
    # b's reading resets in an hour, after its hold's end in 5 minutes, and is
    # the first reset. When the gateway made up that end, b may be held past
    # its reset, so the first reset is a's, and b is no capacity before it.
    line = pooled(
        statusline,
        account("a", bucket("7d", 0.6, WEEK / 2)),
        account("b", bucket("7d", 0, HOUR), held=5 * 60, hold_estimated=estimated),
    )
    assert week_sum(line) == (f"{BOLD}40%{NOBOLD}" if ahead else "140%")


@pytest.mark.parametrize(("estimated", "ahead"), [(False, False), (True, True)])
def test_an_estimated_reset_is_no_reset(
    statusline: Statusline, *, estimated: bool, ahead: bool
) -> None:
    # Given exactly, a's reset in an hour is the first. Estimated, it is none:
    # the first is b's in 120 hours, by which the pool uses 140.9% of the 137%
    # on offer.
    line = pooled(
        statusline,
        account("a", bucket("7d", 0.03, HOUR, estimated=estimated)),
        account("b", bucket("7d", 0.6, 120 * HOUR)),
    )
    assert week_sum(line) == (f"{BOLD}137%{NOBOLD}" if ahead else "137%")


@pytest.mark.parametrize(
    ("held", "ahead"),
    [
        # b's 60% lasts 46 hours, past a's reset at 12.
        (None, False),
        # Held past its reset at 12, a frees nothing until 140, and b's 60% is
        # gone by then.
        (140 * HOUR, True),
    ],
)
def test_a_reset_while_held_frees_nothing_until_the_hold_ends(
    statusline: Statusline, held: float | None, *, ahead: bool
) -> None:
    line = pooled(
        statusline,
        account("a", bucket("7d", 0.03, 12 * HOUR), held=held),
        account("b", bucket("7d", 0.4, 144 * HOUR)),
    )
    assert week_sum(line) == (f"{BOLD}60%{NOBOLD}" if ahead else "157%")


def test_a_refused_accounts_reset_is_no_reset(statusline: Statusline) -> None:
    # a's reset in an hour would end the horizon there, before b's 40% is gone.
    line = pooled(
        statusline,
        account("a", bucket("7d", 0.5, HOUR), held=5 * 60, hold="refused"),
        account("b", bucket("7d", 0.6, WEEK / 2)),
    )
    assert line == f" {LEFT} · {BOLD}40%{NOBOLD} ●84h · 401 5m"


def test_an_account_back_at_the_first_reset_is_no_capacity_before_it(
    statusline: Statusline,
) -> None:
    # a returns at the instant b resets, so only b's 40% is on offer before
    # then, and 60% outruns it.
    line = pooled(
        statusline,
        account("a", bucket("7d", 0, WEEK), held=WEEK / 2),
        account("b", bucket("7d", 0.6, WEEK / 2)),
    )
    assert week_sum(line) == f"{BOLD}40%{NOBOLD}"


@pytest.mark.parametrize(("estimated", "ahead"), [(False, False), (True, True)])
def test_with_no_reset_known_the_horizon_is_the_window(
    statusline: Statusline, *, estimated: bool, ahead: bool
) -> None:
    # 45% halfway through the week is 90% by its end, more than the 55% left,
    # but only 45% by the reset in 84 hours.
    line = pooled(
        statusline, account("a", bucket("7d", 0.45, WEEK / 2, estimated=estimated))
    )
    assert week_sum(line) == (f"{BOLD}55%{NOBOLD}" if ahead else "55%")


@pytest.mark.parametrize(("used", "ahead"), [(0.5, False), (0.6, True)])
def test_accounts_that_reset_together_share_one_horizon(
    statusline: Statusline, used: float, *, ahead: bool
) -> None:
    # Two windows halfway through sustain 100% between them: 60% each outruns
    # them, 50% each does not.
    line = pooled(
        statusline,
        account("a", bucket("7d", used, WEEK / 2)),
        account("b", bucket("7d", used, WEEK / 2)),
    )
    pct = f"{200 - 2 * jq_round(used * 100)}%"
    assert week_sum(line) == (f"{BOLD}{pct}{NOBOLD}" if ahead else pct)


def test_unusable_pool(statusline: Statusline) -> None:
    statusline.mac_pooled()
    statusline.seed_pool(
        {"state": "unusable", "now": POOL_NOW, "current": None, "accounts": []}
    )
    assert statusline.line(OWN_SEGMENTS) == f" {LEFT} · pool unusable"
    assert statusline.calls() == []


@pytest.mark.parametrize(
    "answer",
    [
        {},
        [],
        "usable",
        {**pool_answer(account("a")), "state": "other"},
        {k: v for k, v in pool_answer(account("a")).items() if k != "now"},
        {**pool_answer(account("a")), "now": "soon"},
        {**pool_answer(account("a")), "current": 5},
        {**pool_answer(account("a")), "accounts": {"x": account("a")}},
        {"state": "usable", "now": POOL_NOW, "current": None, "accounts": [5]},
        pool_answer({**account("a"), "held": "yes"}),
        pool_answer({**account("a"), "heldUntil": "later"}),
        pool_answer({**account("a"), "heldUntil": 1e300}),
        pool_answer({**account("a"), "heldUntil": -1}),
        pool_answer({**account("a", held=HOUR), "hold": "tired"}),
        pool_answer({**account("a"), "hold": 401}),
        pool_answer(),
        pool_answer(account("a"), now=-1),
        pool_answer(account("a"), now=1e300),
        pool_answer(
            account(
                "a",
                {
                    "bucket": "5h",
                    "utilization": 0,
                    "expires": 1e300,
                    "estimated": False,
                },
            )
        ),
        pool_answer({**account("a"), "buckets": {}}),
        pool_answer(
            account(
                "a", {"bucket": 5, "utilization": 0, "expires": 1, "estimated": False}
            )
        ),
        pool_answer(
            account(
                "a",
                {"bucket": "5h", "utilization": "0", "expires": 1, "estimated": False},
            )
        ),
        pool_answer(
            account(
                "a",
                {"bucket": "5h", "utilization": 0, "expires": "1", "estimated": False},
            )
        ),
        pool_answer(account("a"), {**account("b"), "name": 7}),
        pool_answer(account("a", {**bucket("7d", 0, HOUR), "estimated": None})),
        pool_answer(account("a", {**bucket("7d", 0, HOUR), "estimated": "no"})),
        pool_answer(account("a", {**bucket("7d", 0, HOUR), "estimated": 0})),
        pool_answer(
            account(
                "a",
                {k: v for k, v in bucket("7d", 0, HOUR).items() if k != "estimated"},
            )
        ),
        pool_answer({**account("a", held=HOUR), "holdEstimated": "yes"}),
        pool_answer({**account("a", held=HOUR), "holdEstimated": 1}),
        pool_answer({**account("a"), "holdEstimated": "no"}),
        pool_answer({**account("a", held=HOUR), "holdEstimated": None}),
        pool_answer({**account("a"), "holdEstimated": False}),
        pool_answer({k: v for k, v in account("a").items() if k != "holdEstimated"}),
    ],
)
def test_a_cached_answer_that_is_not_the_object_is_a_failure(
    statusline: Statusline, answer: object
) -> None:
    statusline.mac_pooled()
    statusline.seed_pool(answer)
    assert statusline.line(OWN_SEGMENTS) == f" {LEFT} · {OWN_TEXT} · pool ??"


@pytest.mark.parametrize(
    ("answer", "text"),
    [
        (pool_answer(account("a"), now=0), "??"),
        (pool_answer(account("a"), now=4e12), "??"),
        (pool_answer(account("a"), now=4e12 + 1), "pool ??"),
        (
            pool_answer(
                account(
                    "a",
                    {
                        "bucket": "7d",
                        "utilization": 0,
                        "expires": 4e12,
                        "estimated": False,
                    },
                )
            ),
            "100% ●168h",
        ),
        (
            pool_answer(
                account(
                    "a",
                    {
                        "bucket": "7d",
                        "utilization": 0,
                        "expires": 4e12 + 1,
                        "estimated": False,
                    },
                )
            ),
            "pool ??",
        ),
    ],
)
def test_times_are_valid_up_to_four_trillion_milliseconds(
    statusline: Statusline, answer: object, text: str
) -> None:
    statusline.mac_pooled()
    statusline.seed_pool(answer)
    assert statusline.line() == f" {LEFT} · {text}"


@pytest.mark.parametrize(
    "name",
    [
        "",
        "-a",
        "A",
        "a b",
        "a_b",
        "a.b",
        "a\x1b[31mb",
        "a\nb",
        "x\nabc",
        "abc\n",
        "a·b",
        "é",
        "a" * 33,
        "a;b",
        "aB",
        "a-B",
        "abC-d",
    ],
)
def test_an_unsafe_account_name_fails_the_whole_answer(
    statusline: Statusline, name: str
) -> None:
    statusline.mac_pooled()
    statusline.seed_pool(pool_answer(account("fine"), account(name)))
    result = statusline.line(OWN_SEGMENTS)
    assert result == f" {LEFT} · {OWN_TEXT} · pool ??"


@pytest.mark.parametrize("name", ["a", "0", "a-b-c", "a" * 32, "9a-"])
def test_names_in_the_accepted_pattern_are_accepted(
    statusline: Statusline, name: str
) -> None:
    line = pooled(statusline, account(name, bucket("7d", 0, WEEK)))
    assert line == f" {LEFT} · 100% ●168h"


def test_pooled_session_without_rate_limits_still_shows_the_pool(
    statusline: Statusline,
) -> None:
    line = pooled(statusline, account("a", bucket("7d", 0, WEEK)))
    assert line == f" {LEFT} · 100% ●168h"


@pytest.mark.parametrize(("used", "cost"), [(100, " · $0.50"), (99, "")])
def test_cost_keeps_its_rule_in_a_pooled_session(
    statusline: Statusline, used: int, cost: str
) -> None:
    statusline.mac_pooled()
    statusline.seed_pool(pool_answer(account("a")))
    payload = {
        "cost": {"total_cost_usd": 0.5},
        "rate_limits": {"seven_day": window(used, 10 * HOUR)},
    }
    assert statusline.line(payload) == f" {LEFT} · ??{cost}"


def test_first_run_fetches_the_pool_on_a_mac(statusline: Statusline) -> None:
    statusline.mac_pooled()
    statusline.pool_curl("ok", pool_answer(account("a", bucket("7d", 0, WEEK))))
    shutil.rmtree(statusline.usage.parent)
    assert statusline.line() == f" {LEFT} · 100% ●168h"
    assert statusline.calls() == ["curl"]
    assert statusline.urls() == [POOL_URL]
    ca = statusline.home / ".local" / "state" / "cog" / "ca.pem"
    argv = (statusline.log / "curl.argv").read_text().split()
    assert argv[:5] == ["-fsS", "--connect-timeout", "1", "--max-time", "2"]
    assert argv[argv.index("--cacert") + 1] == str(ca)
    assert json.loads(statusline.pool.read_text())["state"] == "usable"
    assert not list(statusline.pool.parent.glob("pool.json.*")), "temp file left"
    assert (statusline.log / "curl.proxy").read_text() == PROXY


def test_first_run_fetches_the_pool_on_linux_without_a_ca_file(
    statusline: Statusline,
) -> None:
    statusline.linux_pooled()
    statusline.pool_curl("ok", pool_answer(account("a", bucket("7d", 0, WEEK))))
    assert statusline.line() == f" {LEFT} · 100% ●168h"
    assert statusline.urls() == [POOL_URL]
    argv = (statusline.log / "curl.argv").read_text()
    assert "--cacert" not in argv
    assert argv.split()[:5] == ["-fsS", "--connect-timeout", "1", "--max-time", "2"]
    assert (statusline.log / "curl.proxy").read_text() == "unset"


@pytest.mark.parametrize("failure", ["http-error", "timeout", "garbage", "other"])
def test_a_failed_pool_fetch_is_visible_and_cached(
    statusline: Statusline, failure: str
) -> None:
    statusline.mac_pooled()
    statusline.pool_curl(failure)
    # The usage endpoint would answer Fable, and must not be asked.
    statusline.curl("ok", FABLE_USAGE)
    statusline.credentials(CREDENTIALS)
    assert statusline.line(OWN_SEGMENTS) == f" {LEFT} · {OWN_TEXT} · pool ??"
    assert json.loads(statusline.pool.read_text()) == {}
    assert not list(statusline.pool.parent.glob("pool.json.*")), "temp file left"
    # The failure lasts as long as a success would.
    statusline.pool_curl("ok", pool_answer(account("a")))
    assert statusline.line(OWN_SEGMENTS) == f" {LEFT} · {OWN_TEXT} · pool ??"
    assert statusline.urls() == [POOL_URL]


def test_failed_pool_fetch_without_rate_limits_shows_only_the_failure(
    statusline: Statusline,
) -> None:
    statusline.mac_pooled()
    statusline.pool_curl("timeout")
    assert statusline.line() == f" {LEFT} · pool ??"


@pytest.mark.parametrize(
    ("age", "refetched"), [(30, True), (29, False), (600, True), (0, False)]
)
def test_pool_cache_lasts_thirty_seconds(
    statusline: Statusline, age: int, *, refetched: bool
) -> None:
    statusline.mac_pooled()
    statusline.pool_curl("ok", pool_answer(account("a", held=HOUR)))
    statusline.seed_pool(pool_answer(account("a", held=2 * HOUR)), age=age)
    expected = "out 1h" if refetched else "out 2h"
    assert statusline.line() == f" {LEFT} · {expected}"
    assert statusline.urls() == ([POOL_URL] if refetched else [])


def test_pool_is_fetched_once_inside_its_lifetime(statusline: Statusline) -> None:
    statusline.mac_pooled()
    statusline.pool_curl("ok", pool_answer(account("a")))
    first = statusline.line()
    statusline.pool_curl("timeout")
    assert statusline.line() == first
    assert statusline.urls() == [POOL_URL]


@pytest.mark.parametrize(("command", "fetched"), [("mktemp", False), ("mv", True)])
def test_an_answer_that_cannot_be_saved_does_not_show_the_old_one(
    statusline: Statusline, command: str, *, fetched: bool
) -> None:
    statusline.mac_pooled()
    statusline.seed_pool(pool_answer(account("old")), age=31)
    statusline.pool_curl("ok", pool_answer(account("new")))
    shim(statusline.home / "shims" / command, "exit 1\n")
    assert statusline.line() == f" {LEFT} · pool ??"
    assert statusline.urls() == ([POOL_URL] if fetched else [])
    assert not list(statusline.pool.parent.glob("pool.json.*")), "temp file left"


@pytest.mark.parametrize("ahead", [1, 2 * HOUR])
@pytest.mark.parametrize("cached", [pool_answer(account("a", held=2 * HOUR)), {}])
def test_a_cache_dated_after_the_clock_is_refetched(
    statusline: Statusline, ahead: int, cached: object
) -> None:
    statusline.mac_pooled()
    statusline.env["STATUSLINE_TEST_REAL_MTIME"] = "1"
    statusline.pool_curl("ok", pool_answer(account("a", held=HOUR)))
    statusline.seed_pool(cached, age=-ahead)
    assert statusline.line() == f" {LEFT} · out 1h"
    assert statusline.urls() == [POOL_URL]


def test_a_missing_cache_root_is_created_for_the_pool(statusline: Statusline) -> None:
    root = statusline.home / "new" / "cache"
    statusline.env["XDG_CACHE_HOME"] = str(root)
    statusline.mac_pooled()
    statusline.pool_curl("ok", pool_answer(account("a")))
    assert statusline.line() == f" {LEFT} · ??"
    assert (root / "claude-code-statusline" / "pool.json").exists()


def test_stale_temporary_files_are_swept_when_the_pool_is_fetched(
    statusline: Statusline,
) -> None:
    statusline.mac_pooled()
    statusline.pool_curl("ok", pool_answer(account("a")))
    stale, kept = seed_temporaries(statusline)
    assert statusline.line() == f" {LEFT} · ??"
    assert [path for path in stale if path.exists()] == []
    assert all(path.exists() for path in kept)


ONE_ANSWER = json.dumps(pool_answer(account("a")))


@pytest.mark.parametrize("tail", ["", "\n", " \r\n\t\n"])
def test_whitespace_after_the_answer_is_accepted(
    statusline: Statusline, tail: str
) -> None:
    statusline.mac_pooled()
    statusline.pool_curl("ok", raw=ONE_ANSWER + tail)
    assert statusline.line() == f" {LEFT} · ??"


@pytest.mark.parametrize(
    "body",
    [
        f"{ONE_ANSWER}\n{ONE_ANSWER}",
        ONE_ANSWER + ONE_ANSWER,
        f"{{}}\n{ONE_ANSWER}",
        f"null\n{ONE_ANSWER}",
        f'{{"state": "unusable"}}\n{ONE_ANSWER}',
        f"{ONE_ANSWER}\n{{}}",
        f"{ONE_ANSWER}\nnot json",
        "",
        " \n",
        "null",
        f"[{ONE_ANSWER}]",
    ],
)
def test_a_body_that_is_not_one_answer_is_a_failure(
    statusline: Statusline, body: str
) -> None:
    statusline.mac_pooled()
    statusline.pool_curl("ok", raw=body)
    assert statusline.line(OWN_SEGMENTS) == f" {LEFT} · {OWN_TEXT} · pool ??"
    assert json.loads(statusline.pool.read_text()) == {}


def test_a_curl_error_message_stays_off_the_status_line(
    statusline: Statusline,
) -> None:
    statusline.mac_pooled()
    statusline.pool_curl("noisy-http-error")
    assert statusline.line(OWN_SEGMENTS) == f" {LEFT} · {OWN_TEXT} · pool ??"


def test_an_mv_error_message_stays_off_the_status_line(statusline: Statusline) -> None:
    statusline.mac_pooled()
    statusline.pool_curl("ok", pool_answer(account("a")))
    shim(statusline.home / "shims" / "mv", "echo 'mv: cannot move' >&2\nexit 1\n")
    assert statusline.line() == f" {LEFT} · pool ??"


def test_a_cache_that_is_not_json_stays_off_the_status_line(
    statusline: Statusline,
) -> None:
    statusline.mac_pooled()
    _ = statusline.pool.write_text("not json")
    os.utime(statusline.pool, (NOW, NOW))
    assert statusline.line(OWN_SEGMENTS) == f" {LEFT} · {OWN_TEXT} · pool ??"


def test_the_pool_answer_has_a_size_limit(statusline: Statusline) -> None:
    statusline.mac_pooled()
    statusline.pool_curl("ok", pool_answer(account("a")))
    _ = statusline.line()
    argv = (statusline.log / "curl.argv").read_text().split()
    assert argv[argv.index("--max-filesize") + 1] == "1048576"


@pytest.mark.parametrize("mac", [True, False])
def test_the_pool_fetch_verifies_the_certificate(
    statusline: Statusline, *, mac: bool
) -> None:
    if mac:
        statusline.mac_pooled()
    else:
        statusline.linux_pooled()
    statusline.pool_curl("ok", pool_answer(account("a")))
    _ = statusline.line()
    flags = [
        arg
        for arg in (statusline.log / "curl.argv").read_text().split()
        if arg[0] == "-"
    ]
    assert not {"--insecure", "--proxy-insecure"} & set(flags)
    assert not [flag for flag in flags if flag[1] != "-" and "k" in flag]


def test_unwritable_cache_directory_means_no_pool_fetch(
    statusline: Statusline,
) -> None:
    statusline.mac_pooled()
    statusline.pool_curl("ok", pool_answer(account("a")))
    shutil.rmtree(statusline.usage.parent)
    _ = statusline.usage.parent.write_text("")
    assert statusline.line() == f" {LEFT} · pool ??"
    assert statusline.urls() == []


@pytest.mark.parametrize(
    "ostype",
    ["darwin25.0", "linux-gnu"],
)
def test_a_pooled_session_never_asks_for_usage_or_reads_the_login(
    statusline: Statusline, ostype: str
) -> None:
    if ostype.startswith("darwin"):
        statusline.mac_pooled()
    else:
        statusline.linux_pooled()
    statusline.env["CLAUDE_CODE_OAUTH_TOKEN"] = "cog"  # noqa: S105
    statusline.env["STATUSLINE_TEST_KEYCHAIN"] = json.dumps(CREDENTIALS)
    statusline.credentials(CREDENTIALS)
    statusline.curl("ok", FABLE_USAGE)
    statusline.pool_curl("ok", pool_answer(account("a")))
    _ = statusline.line(SUBSCRIBER)
    statusline.seed_pool({}, age=100)
    _ = statusline.line(SUBSCRIBER)
    assert statusline.calls() == ["curl", "curl"]
    assert statusline.urls() == [POOL_URL, POOL_URL]
    assert not statusline.usage.exists()
    assert "Authorization" not in (statusline.log / "curl.headers").read_text()
    assert TOKEN not in (statusline.log / "curl.argv").read_text()


def test_the_proxy_key_reaches_no_argument_file_or_output(
    statusline: Statusline,
) -> None:
    statusline.mac_pooled()
    statusline.pool_curl("ok", pool_answer(account("a", bucket("7d", 0, WEEK))))
    result = statusline.run(OWN_SEGMENTS)
    assert result.returncode == 0
    assert PROXY_KEY not in result.stdout + result.stderr
    for name in ("curl.argv", "curl.headers", "calls", "urls"):
        assert PROXY_KEY not in (statusline.log / name).read_text()
    for path in statusline.pool.parent.rglob("*"):
        if path.is_file():
            assert PROXY_KEY not in path.read_text()
    assert PROXY_KEY in (statusline.log / "curl.proxy").read_text()


def test_the_proxy_key_is_not_printed_by_a_trace(statusline: Statusline) -> None:
    statusline.mac_pooled()
    statusline.env["SHELLOPTS"] = "xtrace"
    statusline.seed_pool(pool_answer(account("a")))
    result = statusline.run()
    assert result.returncode == 0
    assert PROXY_KEY not in result.stdout + result.stderr


@pytest.mark.parametrize(
    "proxy",
    [
        PROXY,
        "http://cog:k@[::1]:1",
        "http://cog:A-z_0@[::1]:65535",
    ],
)
def test_the_proxy_pattern_matches_cogs_url_with_any_port(
    statusline: Statusline, proxy: str
) -> None:
    statusline.mac_pooled(proxy)
    statusline.seed_pool(pool_answer(account("a")))
    assert statusline.line() == f" {LEFT} · ??"


@pytest.mark.parametrize(
    ("lower", "pooled_session"), [("", True), ("http://corp.example:3128", False)]
)
def test_the_lower_case_proxy_that_curl_prefers_decides_the_session(
    statusline: Statusline, lower: str, *, pooled_session: bool
) -> None:
    statusline.mac_pooled()
    statusline.env["https_proxy"] = lower
    statusline.credentials(CREDENTIALS)
    statusline.curl("ok", FABLE_USAGE)
    statusline.seed_pool(pool_answer(account("a")))
    expected = (
        f" {LEFT} · ??" if pooled_session else (f" {LEFT} · 100h 60% · {FABLE_SEGMENT}")
    )
    assert statusline.line(SUBSCRIBER) == expected


@pytest.mark.parametrize(
    "proxy",
    [
        "http://corp.example:3128",
        "http://cog:key@127.0.0.1:17443",
        "http://cog:key@localhost:17443",
        "http://user:key@[::1]:17443",
        "https://cog:key@[::1]:17443",
        "http://[::1]:17443",
        "http://cog@[::1]:17443",
        "http://cog:k@[::1]:",
        "http://cog:k@[::1]",
        "http://cog:@[::1]:17443",
        "http://cog:k@[::1]:17443/",
        "http://cog:k@[::1]:17443\n",
        "http://cog:k@evil.example:80/@[::1]:1",
        "http://cog:k k@[::1]:17443",
        "xhttp://cog:k@[::1]:1",
        "http://corp.example:3128/?u=http://cog:k@[::1]:1",
        "",
    ],
)
def test_another_proxy_on_a_mac_is_not_a_pooled_session(
    statusline: Statusline, proxy: str
) -> None:
    statusline.mac_pooled(proxy)
    statusline.credentials(CREDENTIALS)
    statusline.curl("ok", FABLE_USAGE)
    statusline.pool_curl("ok", pool_answer(account("a")))
    assert statusline.line(SUBSCRIBER) == f" {LEFT} · 100h 60% · {FABLE_SEGMENT}"
    assert statusline.urls() == [USAGE_URL]


def test_a_guests_marker_and_placeholder_do_not_make_a_mac_session_pooled(
    statusline: Statusline,
) -> None:
    statusline.linux_pooled()
    statusline.env["OSTYPE"] = "darwin25.0"
    statusline.credentials(CREDENTIALS)
    statusline.curl("ok", FABLE_USAGE)
    assert statusline.line(SUBSCRIBER) == f" {LEFT} · 100h 60% · {FABLE_SEGMENT}"
    assert statusline.urls() == [USAGE_URL]


def test_linux_session_with_marker_and_placeholder_is_pooled(
    statusline: Statusline,
) -> None:
    statusline.linux_pooled()
    statusline.seed_pool(pool_answer(account("a")))
    assert statusline.line() == f" {LEFT} · ??"


@pytest.mark.parametrize("machine", ["mac", "linux"])
@pytest.mark.parametrize(
    "base",
    [
        "https://api.fireworks.ai/inference",
        "https://api.anthropic.com.example",
        "http://api.anthropic.com",
        "https://example.com/https://api.anthropic.com/",
    ],
)
def test_a_session_on_another_provider_is_not_pooled(
    statusline: Statusline, machine: str, base: str
) -> None:
    if machine == "mac":
        statusline.mac_pooled()
    else:
        statusline.linux_pooled()
    statusline.env["ANTHROPIC_BASE_URL"] = base
    statusline.pool_curl("ok", pool_answer(account("a")))
    assert statusline.line({"model": {"display_name": "GLM-5.3"}}) == (
        f" {LEFT} · GLM-5.3"
    )
    assert statusline.urls() == []


@pytest.mark.parametrize("machine", ["mac", "linux"])
@pytest.mark.parametrize(
    "base", ["https://api.anthropic.com", "https://api.anthropic.com/", ""]
)
def test_a_base_url_that_names_anthropic_keeps_the_session_pooled(
    statusline: Statusline, machine: str, base: str
) -> None:
    if machine == "mac":
        statusline.mac_pooled()
    else:
        statusline.linux_pooled()
    statusline.env["ANTHROPIC_BASE_URL"] = base
    statusline.seed_pool(pool_answer(account("a")))
    assert statusline.line() == f" {LEFT} · ??"


@pytest.mark.parametrize("token", ["cog", "cog\n", "cog\n\n"])
def test_the_placeholder_is_read_as_the_zshrc_reads_it(
    statusline: Statusline, token: str
) -> None:
    statusline.linux_pooled(token)
    statusline.seed_pool(pool_answer(account("a")))
    assert statusline.line() == f" {LEFT} · ??"


@pytest.mark.parametrize(
    "token",
    [
        "",
        "cog2",
        "xcog",
        "sk-ant-oat-other",
        "cog cog",
        " cog",
        "cog ",
        "co g",
        "cog\t",
        "\ncog",
        "cog\r",
    ],
)
def test_marker_with_another_token_is_not_pooled_on_linux(
    statusline: Statusline, token: str
) -> None:
    statusline.linux_pooled(token)
    statusline.credentials(CREDENTIALS)
    statusline.curl("ok", FABLE_USAGE)
    statusline.pool_curl("ok", pool_answer(account("a")))
    assert statusline.line(SUBSCRIBER) == f" {LEFT} · 100h 60% · {FABLE_SEGMENT}"
    assert statusline.urls() == [USAGE_URL]


def test_placeholder_without_the_marker_is_not_pooled_on_linux(
    statusline: Statusline,
) -> None:
    statusline.linux_pooled()
    (statusline.home / "cog-gateway").unlink()
    statusline.credentials(CREDENTIALS)
    statusline.curl("ok", FABLE_USAGE)
    statusline.pool_curl("ok", pool_answer(account("a")))
    assert statusline.line(SUBSCRIBER) == f" {LEFT} · 100h 60% · {FABLE_SEGMENT}"
    assert statusline.urls() == [USAGE_URL]


def test_marker_without_a_token_file_is_not_pooled_on_linux(
    statusline: Statusline,
) -> None:
    statusline.linux_pooled()
    (statusline.home / ".config" / "secrets" / "CLAUDE_CODE_OAUTH_TOKEN").unlink()
    assert statusline.render(SUBSCRIBER) == f" {LEFT} · 100h 60% · Fable ??"


def test_a_cog_proxy_on_linux_is_not_a_pooled_session(
    statusline: Statusline,
) -> None:
    statusline.env["OSTYPE"] = "linux-gnu"
    statusline.env["HTTPS_PROXY"] = PROXY
    statusline.env["DOTFILES_GATEWAY_MARKER"] = str(statusline.home / "absent")
    statusline.credentials(CREDENTIALS)
    statusline.curl("ok", FABLE_USAGE)
    assert statusline.line(SUBSCRIBER) == f" {LEFT} · 100h 60% · {FABLE_SEGMENT}"
    assert statusline.urls() == [USAGE_URL]
    assert (statusline.log / "curl.proxy").read_text() == PROXY
