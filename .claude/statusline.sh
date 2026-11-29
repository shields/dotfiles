#!/bin/bash

# Copyright © 2025-2026 Michael Shields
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

# Commands are resolved via PATH, matching the other scripts in this repo;
# hardcoded /opt/homebrew paths would break Intel Macs. The style guide's
# "prefer absolute paths" refers to file paths.

set -euo pipefail

input=$(cat)
if [[ -z "$input" ]]; then
    input='{}'
fi

# Strip ANSI color codes for plain text output, to avoid confusing
# Claude Code's rendering engine. The $'...' quoting makes bash pass a
# literal ESC byte to sed, so no sed \x escape support is needed.
left=$(
    # Command substitution drops errexit/pipefail; restore them so a
    # failure in starship/tr/sed still aborts the whole script. The git
    # hash lookup is the exception: it fails on an unborn HEAD (a repo
    # with no commits yet) or outside a repo, and either is a valid state
    # in which we simply omit the hash rather than blanking the line.
    set -eo pipefail
    (
        starship module git_branch
        starship module git_commit
        starship module git_status
        echo '' # Starship does not print a newline
    ) | tr -d '\n' | sed -e $'s/\x1b\\[[0-9;]*m//g' -e 's/^ *//' -e 's/ *$//'
)

# Model, effort, cost, and rate-limit data from the statusline JSON; each
# field may be absent (rate_limits only appears after the first API response;
# effort is absent when the current model has no reasoning-effort setting).
# Cost is read as integer cents (dollars * 100, rounded) so the display can
# format it without bash floating-point arithmetic.
# The str()/num() helpers coerce each field to a single scalar line so the
# positional reads stay aligned: an absent or wrong-typed value becomes an
# empty line rather than being dropped or pretty-printed across several.
# The token count is left to Claude Code's own counter, shown in verbose
# mode. Claude Code always sends valid JSON; if it ever doesn't, jq emits
# nothing and the failing read aborts the script — intentional fail-fast,
# not a bug to paper over with `|| true`. Empty field values are omitted
# from display below and never reach bash arithmetic.
{
    read -r model
    read -r effort
    read -r cost_cents
    read -r five_pct
    read -r five_reset
    read -r week_pct
    read -r week_reset
} < <(jq -r '
    def num(v; r): v | if type == "number" then r else "" end;
    def str(v): v | if type == "string" then . else "" end;
    str(.model.display_name),
    str(.effort.level),
    num(.cost.total_cost_usd; . * 100 | round),
    num(.rate_limits.five_hour.used_percentage; round),
    num(.rate_limits.five_hour.resets_at; floor),
    num(.rate_limits.seven_day.used_percentage; round),
    num(.rate_limits.seven_day.resets_at; floor)
' <<<"$input")

bold=$'\e[1m'
nobold=$'\e[22m'
now=$(date +%s)
# The JSON carries only resets_at, so the countdown and the run-rate
# comparisons below depend on these assumed window lengths.
five_window=18000  # 5 hours
week_window=604800 # 7 days

# Set secs to the time elapsed, and remaining to the time left, in the
# window of length $2 that resets at $1, both clamped into [0, $2] so the
# bold comparisons and countdowns below cannot misfire on clock skew.
clamp_elapsed() {
    secs=$((now - ($1 - $2)))
    if ((secs < 0)); then
        secs=0
    elif ((secs > $2)); then
        secs=$2
    fi
    remaining=$(($2 - secs))
}

cache_dir_path() {
    local cache_root
    if [[ -n "${XDG_CACHE_HOME:-}" ]]; then
        cache_root=$XDG_CACHE_HOME
    elif [[ ${OSTYPE:-} == darwin* ]]; then
        cache_root=$HOME/Library/Caches
    else
        cache_root=$HOME/.cache
    fi
    printf '%s\n' "$cache_root/claude-code-statusline"
}

# Claude Code cancels a run that a newer update overtakes, which can leave the
# run's temporary cache file behind.
sweep_stale_temporaries() {
    find "$1" -maxdepth 1 -type f -name '*.json.??????' -mmin +5 -delete \
        2>/dev/null || true
}

# Fable's weekly usage is exposed only by the undocumented OAuth usage
# endpoint, never in the statusline JSON, so we fetch it ourselves. The
# outcome — success or failure — is cached for 600s and the request is
# time-bounded, so a slow, hung, or failing endpoint is retried at most once
# every ten minutes and never stalls the 5-second render loop. A cached
# failure is an empty object that parses to nothing, so the caller shows
# "Fable ??" rather than a stale number or a silently missing segment. Label
# and percent come from the endpoint.
fable_usage() {
    local cache_dir
    cache_dir=$(cache_dir_path)
    local cache="$cache_dir/usage.json"
    local mtime
    # date -r FILE prints a file's mtime on both BSD and GNU, whose stat
    # commands take incompatible format flags.
    mtime=$(date -r "$cache" +%s 2>/dev/null) || mtime=0
    if ((mtime > now || now - mtime >= 600)); then
        local tok=''
        if [[ -f "$HOME/.claude/.credentials.json" ]]; then
            tok=$(jq -r '.claudeAiOauth.accessToken // empty' \
                "$HOME/.claude/.credentials.json" 2>/dev/null) || tok=''
        fi
        if [[ -z "$tok" ]]; then
            tok=$(security find-generic-password -s 'Claude Code-credentials' -w 2>/dev/null |
                jq -r '.claudeAiOauth.accessToken // empty' 2>/dev/null) || tok=''
        fi
        mkdir -p "$cache_dir" 2>/dev/null
        sweep_stale_temporaries "$cache_dir"
        local tmp
        if tmp=$(mktemp "$cache.XXXXXX" 2>/dev/null); then
            # -f so an HTTP error (e.g. an expired token's 401) is a failure,
            # not a valid-JSON error body we would cache and misparse. The
            # token is passed through a process-substituted header file
            # (printf is a shell builtin) so it never lands in curl's argv,
            # where any same-user process could read it from ps.
            if [[ -n "$tok" ]] &&
                curl -fsS --connect-timeout 1 --max-time 2 \
                    -H @<(printf 'Authorization: Bearer %s\n' "$tok") \
                    -H 'anthropic-beta: oauth-2025-04-20' \
                    -o "$tmp" https://api.anthropic.com/api/oauth/usage 2>/dev/null &&
                jq -e . "$tmp" >/dev/null 2>&1; then
                : # $tmp holds the fresh response
            else
                printf '{}' >"$tmp" # cached failure → parses to nothing → "Fable ??"
            fi
            mv -f "$tmp" "$cache" 2>/dev/null || rm -f "$tmp"
        fi
    fi
    local line
    line=$(jq -r '
        .limits[]?
        | select(.scope.model.display_name == "Fable")
        | "\(.scope.model.display_name)\t\(.percent | floor)"
    ' "$cache" 2>/dev/null | head -n1) || true
    [[ -n "$line" ]] || return 1
    printf '%s\n' "$line"
}

# A pooled session sends its model traffic through cog's gateway, which holds
# the real accounts, so Anthropic's usage endpoint (it answers 403 to a pool
# token) cannot describe it. On a Mac the proxy URL holds a key: the script only
# tests it against a pattern, and curl reads it from the environment. A guest
# reads the file that .zshrc exports CLAUDE_CODE_OAUTH_TOKEN from, because
# Claude Code withholds that variable from the status line; its system CA bundle
# already trusts the gateway.
pool_ca=''
pool_proxy='^http://cog:[A-Za-z0-9_-]+@\[::1\]:[0-9]+$'
pooled_session() {
    # A session that names another provider, as cg does, uses no pool account
    # on a machine that is wired for the pool.
    local base=${ANTHROPIC_BASE_URL:-}
    if [[ -n $base && $base != https://api.anthropic.com &&
        $base != https://api.anthropic.com/* ]]; then
        return 1
    fi
    if [[ ${OSTYPE:-} == darwin* ]]; then
        # curl takes https_proxy before HTTPS_PROXY. The group's redirect keeps
        # xtrace from printing the key.
        if { [[ ${https_proxy:-${HTTPS_PROXY:-}} =~ $pool_proxy ]]; } 2>/dev/null; then
            pool_ca=$HOME/.local/state/cog/ca.pem
            return 0
        fi
        return 1
    fi
    local token=''
    [[ -e "${DOTFILES_GATEWAY_MARKER:-/etc/cog-gateway}" ]] || return 1
    [[ -e "$HOME/.config/secrets/CLAUDE_CODE_OAUTH_TOKEN" ]] || return 1
    { token=$(<"$HOME/.config/secrets/CLAUDE_CODE_OAUTH_TOKEN"); } 2>/dev/null ||
        return 1
    [[ $token == cog ]]
}

# The gateway's answer comes from another machine, and its account names reach
# the terminal, so an answer with any name outside cog's account-name pattern is
# rejected whole. The pattern ends with \z because $ also matches before a final
# newline.
pool_defs='
def name_ok: type == "string" and test("\\A[a-z0-9][a-z0-9-]{0,31}\\z");
def ms: type == "number" and . >= 0 and . <= 4e12;
def valid:
    type == "object"
    and (.state == "unusable"
        or (.state == "usable"
            and (.now | ms)
            and (.current == null or (.current | type == "string"))
            and (.accounts | type == "array" and length > 0)
            and all(.accounts[];
                type == "object"
                and (.name | name_ok)
                and (.held | type == "boolean")
                and (.heldUntil == null or (.heldUntil | ms))
                and (.hold == null or .hold == "limit" or .hold == "refused")
                and has("holdEstimated")
                and (if .heldUntil == null then .holdEstimated == null
                     else .holdEstimated | type == "boolean" end)
                and (.buckets | type == "array")
                and all(.buckets[];
                    type == "object"
                    and (.bucket | type == "string")
                    and (.utilization | type == "number")
                    and (.estimated | type == "boolean")
                    and (.expires | ms))))
    );
'
# The gateway keeps a VM on one account until it nears a limit, so the current
# account's figure for a window is bold when the pool, not that account, runs
# dry within the window's length at the pool's use-weighted rate. With u an
# account's use in percent, e the time elapsed in its window and W the window's
# length, the rate is (Σu)²/Σ(u·e) per unit of time. Each account offers its
# remainder until its reset and a fresh window after that, and the use is drawn
# from whatever is on offer that expires first, so this is the pool's best case;
# a remainder that the rate cannot reach before its reset is lost. Amounts are
# scaled by Σ(u·e) to keep the arithmetic in integers, which keeps the
# boundaries exact. An account held for a refused token may never serve again,
# so it is no capacity. One held at its limit offers nothing until its hold
# ends, or within the window at all when the gateway estimated the hold's end. A
# reading the gateway gave no reset offers its remainder throughout and no fresh
# window.
# shellcheck disable=SC2016 # jq variables, not shell
pool_render='
def clamp($lo; $hi): if . < $lo then $lo elif . > $hi then $hi else . end;
def bold: "\u001b[1m";
def nobold: "\u001b[22m";
def two: if . < 10 then "0\(.)" else "\(.)" end;
select(valid)
| if .state == "unusable" then "pool unusable" else
    .now as $now
    | .current as $current
    | (.accounts | map(.name | split("-")[0])) as $shorts
    | ($shorts | length == (unique | length)) as $unique
    | def left($exp; $win): ((($exp - $now) / 1000) | floor | clamp(0; $win));
      def used: (. * 100) | round | clamp(0; 100);
      (.accounts | map(select(.heldUntil != null and .heldUntil > $now
          and .hold == "refused" | not))) as $serving
      | def ahead($b; $win):
          [$serving[]
           | (if .heldUntil == null or .heldUntil <= $now then 0
              elif .holdEstimated == true then $win
              else left(.heldUntil; $win) end) as $h
           | ([.buckets[] | select(.bucket == $b and .expires > $now)]
              | .[0]) as $r
           | if $r == null then {u: 0, ue: 0, parts: [{a: $h, d: null, c: 100}]}
             else
                 ($r.utilization | used) as $u
                 | (if $r.estimated then null else left($r.expires; $win) end) as $x
                 | {u: $u, ue: ($u * ($win - left($r.expires; $win))),
                    parts: (if $x != null and $x <= $h then [{a: $h, d: null, c: 100}]
                            else [{a: $h, d: $x, c: (100 - $u)}]
                                 + (if $x == null then [] else [{a: $x, d: null, c: 100}] end)
                            end)}
             end] as $items
          | ($items | map(.u) | add // 0) as $su
          | ($su * $su) as $r2
          | ($items | map(.ue) | add // 0) as $d
          | ($items | map(.parts[]) | sort_by(.d == null, .d)) as $parts
          | ([0, $win] + ($parts | map(.a, (.d // empty))) | unique) as $times
          | reduce range(1; $times | length) as $i
              ({dry: false, left: ($parts | map(.c * $d))};
               ($r2 * ($times[$i] - $times[$i - 1])) as $need
               | reduce range($parts | length) as $j
                   (. + {need: $need};
                    $parts[$j] as $p
                    | if $p.a <= $times[$i - 1] and ($p.d == null or $p.d >= $times[$i])
                      then ([.left[$j], .need] | min) as $take
                           | .left[$j] -= $take
                           | .need -= $take
                      else . end)
               | .dry = (.dry or .need > 0))
          | .dry;
        {"5h": ahead("5h"; 18000), "7d": ahead("7d"; 604800),
         "7d_oi": ahead("7d_oi"; 604800)} as $ahead
      | def remaining($util; $b; $cur):
          ($util | used) as $used
          | (if $cur and $ahead[$b] then bold else "" end) as $style
          | "\($style)\(100 - $used)%\(if $style == "" then "" else nobold end)";
      [ .accounts[] as $a
        | ($a.name == $current) as $cur
        | (if $unique then ($a.name | split("-")[0]) else $a.name end) as $label
        | (if $cur then "\(bold)\($label)\(nobold)" else $label end) as $name
        | (if $a.heldUntil != null and $a.heldUntil > $now then
              ((($a.heldUntil - $now) / 1000) | floor) as $s
              | "\(if $a.hold == "refused" then "401" else "out" end) \(if $s >= 3600 then "\($s / 3600 | floor)h" else "\($s / 60 | floor)m" end)"
          else
              [$a.buckets[] | select(.expires > $now)] as $live
              | def one($b): [$live[] | select(.bucket == $b)] | .[0];
                one("5h") as $five | one("7d") as $week | one("7d_oi") as $fable
                | [ (if $five then
                        (left($five.expires; 18000)) as $s
                        | "\(remaining($five.utilization; "5h"; $cur)) \($s / 3600 | floor):\($s % 3600 / 60 | floor | two)"
                     else empty end),
                    (if $week then
                        "\(remaining($week.utilization; "7d"; $cur)) \(left($week.expires; 604800) / 3600 | floor)h"
                     else empty end),
                    (if $fable then
                        "Fable \(remaining($fable.utilization; "7d_oi"; $cur))"
                     else empty end)
                  ]
                | if length == 0 then "??" else join(" ") end
          end) as $state
        | "\($name) \($state)"
      ] | join(" · ")
  end
'

# A failure caches {}, which is invalid, so the caller shows "pool ??" rather
# than a stale figure. An answer that cannot be saved is a failure too: the file
# left in place is an older answer, which would be shown as the current one.
pool_status() {
    local cache_dir cache mtime tmp
    cache_dir=$(cache_dir_path)
    cache="$cache_dir/pool.json"
    mtime=$(date -r "$cache" +%s 2>/dev/null) || mtime=0
    if ((mtime > now || now - mtime >= 30)); then
        mkdir -p "$cache_dir" 2>/dev/null
        sweep_stale_temporaries "$cache_dir"
        tmp=$(mktemp "$cache.XXXXXX" 2>/dev/null) || return 1
        if curl -fsS --connect-timeout 1 --max-time 2 --max-filesize 1048576 \
            ${pool_ca:+--cacert "$pool_ca"} \
            -o "$tmp" https://api.anthropic.com/__cog__/pool 2>/dev/null &&
            jq -es "$pool_defs length == 1 and (.[0] | valid)" "$tmp" >/dev/null 2>&1; then
            : # $tmp holds the fresh answer
        else
            printf '{}' >"$tmp"
        fi
        if ! mv -f "$tmp" "$cache" 2>/dev/null; then
            rm -f "$tmp"
            return 1
        fi
    fi
    pool_seg=$(jq -er "$pool_defs $pool_render" "$cache" 2>/dev/null)
}

right=''
if [[ -n "$five_reset" ]]; then
    clamp_elapsed "$five_reset" "$five_window"
    # Time left, not elapsed, so it counts down 5:00 -> 0:00 alongside the
    # percentages.
    right=$(printf '%d:%02d' $((remaining / 3600)) $((remaining % 3600 / 60)))
fi
if [[ -n "$five_pct" ]]; then
    style=''
    # Bold when usage runs ahead of the elapsed share of the window.
    if [[ -n "$five_reset" ]] && ((five_pct * five_window > secs * 100)); then
        style=$bold
    fi
    # Displayed as remaining, not used, so it counts down 100% -> 0%.
    right+="${right:+ }$style$((100 - five_pct))%${style:+$nobold}"
fi
if [[ -n "$week_pct" ]]; then
    style=''
    if [[ -n "$week_reset" ]]; then
        clamp_elapsed "$week_reset" "$week_window"
        # Hours left, not elapsed, so the label counts down 168h -> 0h
        # like the five-hour clock.
        label=$((remaining / 3600))h
        if ((week_pct * week_window > secs * 100)); then
            style=$bold
        fi
    fi
    right+="${right:+ · }${label:-week} $style$((100 - week_pct))%${style:+$nobold}"
fi

if pooled_session; then
    # The five-hour and week segments above describe the account in use, and
    # stay when the answer is missing so the failure shows beside them.
    if pool_status; then
        right=$pool_seg
    else
        right+="${right:+ · }pool ??"
    fi
elif [[ -n "$five_reset" || -n "$week_reset" ]]; then
    # Fable's weekly-scoped limit isn't in the statusline JSON; fable_usage
    # pulls its label and percent from the usage endpoint. Only bother in a
    # subscriber session — one that reports rate limits — so API-key sessions
    # with no OAuth token don't show a permanent "Fable ??" or make needless
    # calls. The scoped window shares the account's weekly reset, so reuse
    # week_reset/week_window to bold it on the same run-rate basis as above.
    if fable_line=$(fable_usage); then
        IFS=$'\t' read -r fable_name fable_pct <<<"$fable_line"
        style=''
        if [[ -n "$week_reset" ]]; then
            clamp_elapsed "$week_reset" "$week_window"
            if ((fable_pct * week_window > secs * 100)); then
                style=$bold
            fi
        fi
        right+="${right:+ · }$fable_name $style$((100 - fable_pct))%${style:+$nobold}"
    else
        right+="${right:+ · }Fable ??"
    fi
fi

model_seg=''
if [[ -n "$model" ]]; then
    # The 1M-context model reports a verbose display name; abbreviate it.
    model=${model/'(1M context)'/(1M)}
    model_seg="$model${effort:+ $effort}"
fi

# On a subscription the cost is notional until the weekly quota is used up
# and extra usage is billed, so show it only then. A session with no
# rate-limit data (API key) is billed from the start and always shows it.
cost_seg=''
if [[ -n "$cost_cents" ]] && ((cost_cents != 0)) && ((${week_pct:-100} >= 100)); then
    cost_seg=$(printf '$%d.%02d' $((cost_cents / 100)) $((cost_cents % 100)))
fi

# Join the non-empty segments with ' · '. A leading space provides the
# left margin (the statusline config sets padding to 0); it is added only
# when there is something to show, and never doubles up because no segment
# carries its own leading space.
out=''
for seg in "$left" "$model_seg" "$right" "$cost_seg"; do
    [[ -z "$seg" ]] && continue
    out+="${out:+ · }$seg"
done
printf '%s' "${out:+ }$out"
