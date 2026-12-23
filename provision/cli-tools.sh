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

# shellcheck shell=bash

# New npm, cargo and go releases wait this long before provisioning installs
# them, as in bunfig.toml and Renovate. brew bundle hard-codes a one-day wait
# for npm (RELEASE_COOLDOWN_DAYS in Library/Homebrew/release_cooldown.rb) and
# none for cargo or go. Installing an npm package without scripts or building a
# go package runs none of its code, so brew bundle may install those first and
# npm_install_global and go_install_global replace them afterward. When no
# version is old enough, they fail and leave brew bundle's version installed.
# Building a crate runs its build scripts and macros, so cargo_install_global
# runs before brew bundle. The install functions here return nonzero on any
# failure; provision.sh calls them where errexit applies so that it stops.
release_cooldown_days=3

# usage: npm_install_global PACKAGE
# The version is chosen here because npm's --min-release-age passes over a
# prerelease latest tag, as cf has, for an old stable version; the flag still
# holds back the dependencies. The registry keeps the publish time of an
# unpublished version, so only the versions it still lists are candidates. The
# semver that npm bundles orders prereleases correctly, and node is in the base
# module.
npm_install_global() {
    local package=$1 global_root view_json version installed=
    local pick='
const semver = require(process.argv[1] + "/npm/node_modules/semver");
const view = JSON.parse(require("fs").readFileSync(0, "utf8"));
const [, , name, days] = process.argv;
const latest = view["dist-tags"]?.latest;
const cutoff = Date.now() - Number(days) * 86400000;
const listed = new Set(view.versions ?? []);
const version = semver.valid(latest) && Object.entries(view.time ?? {})
    .filter(([v, t]) => listed.has(v) && semver.valid(v) && semver.lte(v, latest) && Date.parse(t) <= cutoff)
    .filter(([v]) => semver.prerelease(latest) || !semver.prerelease(v))
    .map(([v]) => v)
    .sort(semver.rcompare)[0];
if (!version) {
    console.error(name + ": no release up to its latest tag is " + days + " days old");
    process.exit(1);
}
console.log(version);
'
    global_root=$(npm root -g) || return 1
    view_json=$(npm view "$package" time dist-tags versions --json) || return 1
    version=$(printf '%s' "$view_json" | node -e "$pick" "$global_root" "$package" "$release_cooldown_days") || return 1
    if [[ -f $global_root/$package/package.json ]]; then
        installed=$(node -p 'require(process.argv[1]).version' "$global_root/$package/package.json") || return 1
    fi
    if [[ $installed != "$version" ]]; then
        npm install -g --ignore-scripts "--min-release-age=$release_cooldown_days" "$package@$version" || return 1
    fi
}

# usage: npm_remove_global PACKAGE
npm_remove_global() {
    local package=$1 global_root
    global_root=$(npm root -g) || return 1
    if [[ -e $global_root/$package/package.json ]]; then
        npm uninstall -g "$package" || return 1
    fi
}

# usage: cargo_with_brew_env ARGS...
# brew bundle runs cargo with CARGO_HOME, CARGO_INSTALL_ROOT and RUSTUP_HOME
# from whichever of HOMEBREW_CARGO_HOME, HOMEBREW_CARGO_INSTALL_ROOT and
# HOMEBREW_RUSTUP_HOME are set, and with the ambient value of the others.
cargo_with_brew_env() {
    env ${HOMEBREW_CARGO_HOME+"CARGO_HOME=$HOMEBREW_CARGO_HOME"} \
        ${HOMEBREW_CARGO_INSTALL_ROOT+"CARGO_INSTALL_ROOT=$HOMEBREW_CARGO_INSTALL_ROOT"} \
        ${HOMEBREW_RUSTUP_HOME+"RUSTUP_HOME=$HOMEBREW_RUSTUP_HOME"} \
        cargo "$@"
}

# usage: cargo_install_global CRATE
# CRATE is a crates.io crate: brew bundle list prints a cargo entry's name
# without its source:, so tests/test_provision.py keeps source: out of the
# Brewfiles. A version without a publish time in the index counts as new. brew
# bundle counts a crate installed from a path as installed and one from git as
# not, so this leaves the first alone and replaces the second.
cargo_install_global() {
    local crate=$1 list installed lower index_path index global_root version
    local pick='
const semver = require(process.argv[1] + "/npm/node_modules/semver");
const [, , name, days] = process.argv;
const cutoff = Date.now() - Number(days) * 86400000;
const version = require("fs").readFileSync(0, "utf8").split("\n").filter(Boolean)
    .map((line) => JSON.parse(line))
    .filter((v) => !v.yanked && semver.valid(v.vers) && !semver.prerelease(v.vers) && Date.parse(v.pubtime) <= cutoff)
    .map((v) => v.vers)
    .sort(semver.rcompare)[0];
if (!version) {
    console.error(name + ": no release is " + days + " days old");
    process.exit(1);
}
console.log(version);
'
    list=$(cargo_with_brew_env install --list) || return 1
    installed=$(awk -v name="$crate" '/^[^ ]/ && $1 == name { print (NF == 2 ? substr($2, 2, length($2) - 2) : $3 ~ /^\(\// ? "(path)" : "(git)") }' <<<"$list") || return 1
    [[ $installed != "(path)" ]] || return 0
    lower=$(tr '[:upper:]' '[:lower:]' <<<"$crate") || return 1
    case ${#lower} in
    1 | 2) index_path=${#lower}/$lower ;;
    3) index_path=3/${lower:0:1}/$lower ;;
    *) index_path=${lower:0:2}/${lower:2:2}/$lower ;;
    esac
    index=$(curl -fsSL --proto =https "https://index.crates.io/$index_path") || return 1
    global_root=$(npm root -g) || return 1
    version=$(printf '%s\n' "$index" | node -e "$pick" "$global_root" "$crate" "$release_cooldown_days") || return 1
    if [[ $installed != "$version" ]]; then
        cargo_with_brew_env install --locked "$crate" --version "=$version" || return 1
    fi
}

# usage: cargo_remove_global CRATE
cargo_remove_global() {
    local crate=$1 list installed
    list=$(cargo_with_brew_env install --list) || return 1
    installed=$(awk -v name="$crate" '/^[^ ]/ && $1 == name' <<<"$list") || return 1
    if [[ -n $installed ]]; then
        cargo_with_brew_env uninstall "$crate" || return 1
    fi
}

# usage: go_global_binary PACKAGE
# Where go install puts PACKAGE's binary, with the caller's GOBIN and GOPATH.
go_global_binary() {
    local package=$1 name gobin gopath
    name=${package##*/}
    if [[ $name =~ ^v[1-9][0-9]*$ && $name != v1 ]]; then
        name=${package%/*}
        name=${name##*/}
    fi
    gobin=$(go env GOBIN) || return 1
    if [[ -z $gobin ]]; then
        gopath=$(go env GOPATH) || return 1
        gobin=${gopath%%:*}/bin
    fi
    printf '%s\n' "$gobin/$name"
}

# usage: go_build_info BINARY
# Prints go version -m's report, or nothing for a file that brew bundle does not
# count as a Go executable.
go_build_info() {
    local binary=$1 info
    if info=$(go version -m "$binary" 2>&1); then
        printf '%s\n' "$info"
        return
    fi
    case ${info#"$binary: could not read Go build info from $binary: "} in
    "not a Go executable" | "unrecognized file format") ;;
    *)
        printf '%s\n' "$info" >&2
        return 1
        ;;
    esac
}

# usage: go_install_global PACKAGE
# The candidates follow what `go install PACKAGE@latest` chooses: the highest
# release, else the highest prerelease, else the newest commit. A binary built
# from a checkout records no module checksum, which is how it is told apart
# from one that go install fetched. brew bundle takes GOBIN and GOPATH from
# HOMEBREW_GOBIN and HOMEBREW_GOPATH and skips symlinks and files that are not
# Go executables, so this finds the binary that brew bundle would.
go_install_global() {
    local GOBIN=${HOMEBREW_GOBIN-} GOPATH=${HOMEBREW_GOPATH-}
    export GOBIN GOPATH
    local package=$1 binary info fields ipath imodule iversion isum
    local installed='' module error versions candidates candidate found version='' now cutoff
    binary=$(go_global_binary "$package") || return 1
    if [[ -f $binary && -x $binary && ! -L $binary ]]; then
        info=$(go_build_info "$binary") || return 1
        fields=$(awk -F '\t' '$2 == "path" { path = $3 } $2 == "mod" { mod = $3 " " $4 " " $5 } END { print path, mod }' <<<"$info") || return 1
        read -r ipath imodule iversion isum <<<"$fields"
        if [[ $ipath == "$package" ]]; then
            [[ -n $isum ]] || return 0
            installed=$iversion
        fi
    fi
    module=$package
    until error=$(go list -m -f '{{.Path}}' "$module@latest" 2>&1 >/dev/null); do
        # These are how go reports a path that is not a module. After any other
        # error, such as a network failure, a shorter path can name the wrong
        # module: the one that holds a nested module's directory.
        if [[ $module != */* ]] || ! grep -Eq 'no matching versions for query "latest"|: (404 Not Found|410 Gone)$' <<<"$error"; then
            printf '%s\nprovision: could not find the module that provides %s\n' "$error" "$package" >&2
            return 1
        fi
        module=${module%/*}
    done
    # The owner of these dotfiles publishes msrl.dev, mostly without tags, so a
    # wait there would only stop provisioning for three days after each push.
    if [[ $package == msrl.dev/* ]]; then
        version=$(go list -m -f '{{.Version}}' "$module@latest") || return 1
    else
        versions=$(go list -m -versions -f '{{range .Versions}}{{println .}}{{end}}' "$module@latest") || return 1
        candidates=$(awk '!/-/' <<<"$versions") || return 1
        [[ -n $candidates ]] || candidates=$versions
        [[ -n $candidates ]] || candidates=latest
        now=$(date +%s) || return 1
        cutoff=$((now - release_cooldown_days * 86400))
        while read -r candidate; do
            found=$(go list -m -f '{{.Version}} {{.Time.Unix}}' "$module@$candidate") || return 1
            if ((${found#* } <= cutoff)); then
                version=${found%% *}
                break
            fi
        done < <(awk '{ line[NR] = $0 } END { for (i = NR; i > 0; i--) print line[i] }' <<<"$candidates")
    fi
    if [[ -z $version ]]; then
        if [[ -n $installed ]]; then
            found=$(go list -m -f '{{.Time.Unix}}' "$imodule@$installed") || return 1
            ((found > cutoff)) || return 0
        fi
        echo "$package: no version is $release_cooldown_days days old" >&2
        return 1
    fi
    if [[ $installed != "$version" ]]; then
        go install "$package@$version" || return 1
    fi
}

# usage: go_remove_global PACKAGE
go_remove_global() {
    local GOBIN=${HOMEBREW_GOBIN-} GOPATH=${HOMEBREW_GOPATH-}
    export GOBIN GOPATH
    local package=$1 binary info ipath
    binary=$(go_global_binary "$package") || return 1
    [[ -f $binary && -x $binary && ! -L $binary ]] || return 0
    info=$(go_build_info "$binary") || return 1
    ipath=$(awk -F '\t' '$2 == "path" { print $3 }' <<<"$info") || return 1
    if [[ $ipath == "$package" ]]; then
        rm -f "$binary" || return 1
    fi
}

# usage: dropped_packages_remove BREW_DIR MODULES
# brew bundle cleanup removes the npm, cargo or go packages that no selected
# module lists only while some selected module lists one of that type. For a
# type that none lists any more, this removes the dropped modules' packages.
dropped_packages_remove() {
    local dir=$1 modules=$2 type module listed package
    for type in npm cargo go; do
        listed=$(brew bundle list "--$type") || return 1
        [[ -z $listed ]] || continue
        for module in $modules; do
            listed=$(brew bundle list "--$type" "--file=$dir/$module.Brewfile") || return 1
            for package in $listed; do
                "${type}_remove_global" "$package" || return 1
            done
        done
    done
}

# usage: rustup_prune_toolchains DAYS
# Uninstalls each toolchain pinned to a version or a date that has run nothing
# from its bin directory in DAYS days, judged by access time. rustup installs
# such a toolchain whenever a rust-toolchain.toml names it, and again after
# this removes it. The channel toolchains update in place, and a custom one
# cannot be reinstalled, so those stay. The debugger wrapper scripts do not
# count: their access time changes without the toolchain being run.
rustup_prune_toolchains() {
    local days=$1 home list toolchain dir recent
    local pinned='^([0-9]+\.[0-9]+(\.[0-9]+)?(-beta(\.[0-9]+)?)?(-[0-9]{4}-[0-9]{2}-[0-9]{2})?|(stable|beta|nightly)-[0-9]{4}-[0-9]{2}-[0-9]{2})(-|$)'
    home=$(rustup show home) || return 1
    list=$(rustup toolchain list --quiet) || return 1
    for toolchain in $list; do
        [[ $toolchain =~ $pinned ]] || continue
        dir=$home/toolchains/$toolchain
        [[ ! -L $dir ]] || continue
        recent=$(find "$dir/bin" -type f ! -name 'rust-gdb*' ! -name rust-lldb -atime "-$days") || return 1
        [[ -z $recent ]] || continue
        rustup toolchain uninstall "$toolchain" || return 1
    done
}

# usage: go_prune_modules DAYS
# Removes each module version that no go command has used in DAYS days or since
# the previous run from the module cache, judged by the access time of its
# ziphash file, which go reads whenever it loads a package from the module. go
# downloads the module again when something needs it. `go clean -modcache`
# cannot do this: it removes the modules in use too, and fails when another go
# command adds one meanwhile.
go_prune_modules() {
    local days=$1 cache downloads unused ziphash used module version dir doomed
    cache=$(go env GOMODCACHE) || return 1
    downloads=$cache/cache/download
    [[ -d $downloads ]] || return 0
    unused=$(find "$downloads" -name '*.ziphash' ! -atime "-$days") || return 1
    while IFS= read -r ziphash; do
        [[ -n $ziphash ]] || continue
        # The modification time is no older than the previous run, which set it,
        # so a later access time shows a read since that run. On APFS that is
        # the first such read, not the last, so the module can be in use however
        # old the access time is.
        used=$(find "$ziphash" -neweram "$ziphash") || return 1
        [[ -z $used ]] || continue
        module=${ziphash#"$downloads/"}
        module=${module%/@v/*}
        version=${ziphash##*/}
        version=${version%.ziphash}
        dir=$cache/$module@$version
        doomed=$dir.tmp-pruned
        # go can take a partly deleted directory for the whole module, so the
        # directory loses its name first. The ziphash goes last, so that the next
        # run finishes a removal that was interrupted.
        if [[ -d $dir ]]; then
            mv "$dir" "$doomed" || return 1
        fi
        if [[ -d $doomed ]]; then
            chmod -R u+w "$doomed" || return 1
            rm -rf "$doomed" || return 1
        fi
        rm -f "${ziphash%hash}" || return 1
        rm -f "$ziphash" || return 1
    done <<<"$unused"
    # APFS updates an access time only when it is older than the modification
    # time, so without this the first use after a download would be the last one
    # recorded.
    find "$downloads" -name '*.ziphash' -exec touch -c -m {} +
}

# The directory that Oh My Zsh's generated completions live in, as .zshrc
# computes it.
completion_dir() {
    printf '%s/completions\n' "${ZSH_CACHE_DIR:-${XDG_CACHE_HOME:-$HOME/.cache}/oh-my-zsh}"
}

completion_remove_startup_cache() {
    rm -f "${XDG_CACHE_HOME:-$HOME/.cache}/zsh/$1-completion"
}

# usage: completion_install NAME COMMAND [ARGS...]
# The completion is written here so that no tool runs at shell startup to
# generate it.
completion_install() {
    local name=$1 dir temp
    shift
    dir=$(completion_dir) || return 1
    # compinit ignores a group-writable directory, which umask 002 creates.
    (umask 022 && mkdir -p "$dir") || return 1
    chmod go-w "$dir" || return 1
    temp=$(mktemp "$dir/.$name.XXXXXX") || return 1
    if ! "$@" >"$temp" || [[ ! -s $temp ]]; then
        rm -f "$temp"
        echo "provision: cannot generate the $name completion from: $*" >&2
        return 1
    fi
    if ! chmod 644 "$temp" || ! mv -f "$temp" "$dir/_$name"; then
        rm -f "$temp"
        return 1
    fi
    completion_remove_startup_cache "$name"
}

completion_remove() {
    local dir
    dir=$(completion_dir) || return 1
    rm -f "$dir/_$1"
    completion_remove_startup_cache "$1"
}
