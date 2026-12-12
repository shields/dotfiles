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

import re
import shutil
import subprocess
from pathlib import Path

REPO = Path(__file__).resolve().parents[1]
SSH_CONFIG = REPO / "home/private_dot_ssh/config"
LIMA_INCLUDE = "Include ~/.lima/*/ssh.config"

LIMA_HOST = """Host lima-test
    Hostname 127.0.0.1
    Port 60022
    Compression no
    ForwardAgent yes
"""


def resolved_options(
    tmp_path: Path, host: str, bin_dir: Path | None = None
) -> dict[str, list[str]]:
    ssh = shutil.which("ssh")
    assert ssh, "ssh is required"
    lima = tmp_path / ".lima/test"
    lima.mkdir(parents=True, exist_ok=True)
    config = lima / "ssh.config"
    _ = config.write_text(LIMA_HOST)
    # Upstream OpenSSH rejects an included file that is group- or world-writable.
    config.chmod(0o644)
    # Only HOME is set, and PATH when a test supplies its own programs, so that
    # nothing in the caller's environment reaches ssh or the Match exec
    # commands that -G runs.
    env = {"HOME": str(tmp_path)}
    if bin_dir is not None:
        env["PATH"] = str(bin_dir)
    result = subprocess.run(
        [ssh, "-F", str(SSH_CONFIG), "-G", host],
        env=env,
        stdin=subprocess.DEVNULL,
        capture_output=True,
        text=True,
        timeout=15,
        check=True,
    )
    # -G prints a yes as true for AddKeysToAgent, on macOS and Debian alike.
    options: dict[str, list[str]] = {}
    for line in result.stdout.splitlines():
        name, _, value = line.partition(" ")
        options.setdefault(name, []).append(value)
    return options


def test_ssh_config_includes_lima_hosts_before_anything_else() -> None:
    directives = [
        line
        for line in SSH_CONFIG.read_text().splitlines()
        if line.strip() and not line.startswith("#")
    ]
    assert directives[0] == LIMA_INCLUDE


def test_lima_hosts_keep_lima_settings_and_send_the_locale(tmp_path: Path) -> None:
    options = resolved_options(tmp_path, "lima-test")
    assert options["hostname"] == ["127.0.0.1"]
    assert options["port"] == ["60022"]
    assert options["compression"] == ["no"]
    assert options["forwardagent"] == ["yes"]
    assert {"COLORTERM", "LANG"} <= set(options["sendenv"])
    assert options["addkeystoagent"] == ["true"]


def test_other_hosts_get_the_defaults_and_no_locale(tmp_path: Path) -> None:
    options = resolved_options(tmp_path, "otherhost")
    assert options["compression"] == ["yes"]
    assert options["forwardagent"] == ["no"]
    assert options["addkeystoagent"] == ["true"]
    assert "COLORTERM" not in options.get("sendenv", [])


def fake_gpgconf(tmp_path: Path, status: int) -> Path:
    bin_dir = tmp_path / "bin"
    bin_dir.mkdir(exist_ok=True)
    gpgconf = bin_dir / "gpgconf"
    _ = gpgconf.write_text(f"#!/bin/sh\nexit {status}\n")
    gpgconf.chmod(0o755)
    return bin_dir


def install_yubikey_public_key(tmp_path: Path) -> None:
    ssh_dir = tmp_path / ".ssh"
    ssh_dir.mkdir(exist_ok=True)
    _ = (ssh_dir / "yubikey.pub").write_text("")


def install_keychain_key(tmp_path: Path) -> None:
    ssh_dir = tmp_path / ".ssh"
    ssh_dir.mkdir(exist_ok=True)
    _ = (ssh_dir / "id_rsa").write_text("")


def tag_local_host(tmp_path: Path) -> None:
    config_d = tmp_path / ".ssh/config.d"
    config_d.mkdir(parents=True)
    config = config_d / "local"
    _ = config.write_text("Host lan-test\n    Tag yubikey\n")
    config.chmod(0o644)


def test_ssh_config_names_no_private_address() -> None:
    private = re.compile(
        r"\b(10\.[0-9*]+|192\.168|172\.(1[6-9]|2[0-9]|3[01]))\.[0-9*]+\.[0-9*]+"
    )
    assert not private.search(SSH_CONFIG.read_text())


def test_tagged_hosts_avoid_256_bit_curves(tmp_path: Path) -> None:
    tag_local_host(tmp_path)
    for host in ("github.com", "lan-test"):
        options = resolved_options(tmp_path, host)
        assert options["kexalgorithms"] == [
            "mlkem768x25519-sha256,sntrup761x25519-sha512"
        ]
        assert options["hostkeyalgorithms"] == ["rsa-sha2-512,rsa-sha2-256"]
    options = resolved_options(tmp_path, "otherhost")
    assert "ecdh-sha2-nistp256" in options["kexalgorithms"][0].split(",")


def test_github_uses_only_the_keychain_key_through_the_default_agent(
    tmp_path: Path,
) -> None:
    install_keychain_key(tmp_path)
    install_yubikey_public_key(tmp_path)
    options = resolved_options(tmp_path, "github.com", fake_gpgconf(tmp_path, 0))
    assert options["identitiesonly"] == ["yes"]
    assert options["identityfile"] == ["~/.ssh/id_rsa"]
    assert "identityagent" not in options
    tag_local_host(tmp_path)
    for host in ("otherhost", "lan-test"):
        options = resolved_options(tmp_path, host, fake_gpgconf(tmp_path, 1))
        assert options["identitiesonly"] == ["no"]
        assert len(options["identityfile"]) > 1


def test_github_keeps_the_defaults_without_the_keychain_key(tmp_path: Path) -> None:
    options = resolved_options(tmp_path, "github.com")
    assert options["identitiesonly"] == ["no"]
    assert len(options["identityfile"]) > 1


def test_yubikey_hosts_use_only_the_card_key_through_gpg_agent(
    tmp_path: Path,
) -> None:
    tag_local_host(tmp_path)
    install_yubikey_public_key(tmp_path)
    bin_dir = fake_gpgconf(tmp_path, 0)
    options = resolved_options(tmp_path, "lan-test", bin_dir)
    assert options["identitiesonly"] == ["yes"]
    assert options["identityfile"] == ["~/.ssh/yubikey.pub"]
    # ssh expands ~ in IdentityAgent from the password database, not HOME.
    assert options["identityagent"][0].endswith("/.gnupg/S.gpg-agent.ssh")
    options = resolved_options(tmp_path, "otherhost", bin_dir)
    assert options["identitiesonly"] == ["no"]
    assert "identityagent" not in options


def test_yubikey_hosts_keep_the_defaults_without_the_public_key(
    tmp_path: Path,
) -> None:
    tag_local_host(tmp_path)
    options = resolved_options(tmp_path, "lan-test", fake_gpgconf(tmp_path, 0))
    assert options["identitiesonly"] == ["no"]
    assert "identityagent" not in options


def test_yubikey_hosts_keep_the_defaults_when_gpg_agent_cannot_start(
    tmp_path: Path,
) -> None:
    tag_local_host(tmp_path)
    install_yubikey_public_key(tmp_path)
    options = resolved_options(tmp_path, "lan-test", fake_gpgconf(tmp_path, 1))
    assert options["identitiesonly"] == ["no"]
    assert "identityagent" not in options
