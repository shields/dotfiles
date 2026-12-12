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

import os
import shutil
import subprocess
from pathlib import Path

REPO = Path(__file__).resolve().parents[1]
SCRIPT = REPO / "home/bin/executable_ssh-keygen-keychain"

# Stands in for Apple's ssh-add: it proves that the passphrase the askpass
# helper gives decrypts the key, and records it so the test can check that it
# is random and never printed.
FAKE_SSH_ADD = """#!/bin/sh
set -eu
[ "$1" = --apple-use-keychain ]
passphrase=$("$SSH_ASKPASS")
ssh-keygen -y -P "$passphrase" -f "$2" >"$2.derived"
printf '%s\\n' "$passphrase" >>"$PASSPHRASE_LOG"
exit "${FAKE_SSH_ADD_STATUS:-0}"
"""


def run_script(
    tmp_path: Path, key: Path, status: int = 0
) -> subprocess.CompletedProcess[str]:
    ssh_add = tmp_path / "ssh-add"
    _ = ssh_add.write_text(FAKE_SSH_ADD)
    ssh_add.chmod(0o755)
    tmpdir = tmp_path / "tmp"
    tmpdir.mkdir(exist_ok=True)
    env = {
        "HOME": str(tmp_path),
        "PATH": os.environ["PATH"],
        "TMPDIR": str(tmpdir),
        "SSH_KEYGEN_KEYCHAIN_SSH_ADD": str(ssh_add),
        "PASSPHRASE_LOG": str(tmp_path / "passphrases"),
        "FAKE_SSH_ADD_STATUS": str(status),
    }
    return subprocess.run(
        [str(SCRIPT), str(key)],
        env=env,
        stdin=subprocess.DEVNULL,
        capture_output=True,
        text=True,
        timeout=120,
        check=False,
    )


def test_key_is_encrypted_with_a_random_passphrase_it_never_prints(
    tmp_path: Path,
) -> None:
    assert shutil.which("ssh-keygen"), "ssh-keygen is required"
    keys = [tmp_path / "first", tmp_path / "second"]
    output = ""
    for key in keys:
        result = run_script(tmp_path, key)
        assert result.returncode == 0, result.stderr
        output += result.stdout + result.stderr
        assert key.read_text().startswith("-----BEGIN OPENSSH PRIVATE KEY-----")
        assert key.with_suffix(".pub").read_text().startswith("ssh-rsa ")
        derived = key.with_suffix(".derived").read_text().split()[:2]
        assert derived == key.with_suffix(".pub").read_text().split()[:2]
        unencrypted = subprocess.run(
            ["ssh-keygen", "-y", "-P", "", "-f", str(key)],
            stdin=subprocess.DEVNULL,
            capture_output=True,
            check=False,
        )
        assert unencrypted.returncode != 0
    passphrases = (tmp_path / "passphrases").read_text().split()
    assert len(passphrases) == 2
    assert passphrases[0] != passphrases[1]
    assert all(len(p) >= 40 for p in passphrases)
    for passphrase in passphrases:
        assert passphrase not in output
    assert list((tmp_path / "tmp").iterdir()) == []


def test_existing_key_is_left_alone(tmp_path: Path) -> None:
    key = tmp_path / "id_rsa"
    _ = key.write_text("existing")
    result = run_script(tmp_path, key)
    assert result.returncode != 0
    assert "already exists" in result.stderr
    assert key.read_text() == "existing"


def test_key_is_removed_when_the_keychain_does_not_take_it(tmp_path: Path) -> None:
    key = tmp_path / "id_rsa"
    result = run_script(tmp_path, key, status=1)
    assert result.returncode != 0
    assert not key.exists()
    assert not key.with_suffix(".pub").exists()
    assert list((tmp_path / "tmp").iterdir()) == []


def test_dangling_symlink_is_not_written_through(tmp_path: Path) -> None:
    target = tmp_path / "target"
    key = tmp_path / "id_rsa"
    key.symlink_to(target)
    result = run_script(tmp_path, key)
    assert result.returncode != 0
    assert "already exists" in result.stderr
    assert not target.exists()


def test_missing_directory_is_created_private(tmp_path: Path) -> None:
    key = tmp_path / ".ssh" / "id_rsa"
    result = run_script(tmp_path, key)
    assert result.returncode == 0, result.stderr
    assert key.is_file()
    assert (key.parent.stat().st_mode & 0o777) == 0o700
