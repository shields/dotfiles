<!--
Copyright © 2026 Michael Shields

Licensed under the Apache License, Version 2.0 (the "License");
you may not use this file except in compliance with the License.
You may obtain a copy of the License at

    http://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License.
-->

# SSH keys

`home/private_dot_ssh/config` gives hosts tagged `keychain` or `yubikey` only
the ML-KEM and sntrup hybrid key exchanges and RSA host keys, and authenticates
to each with an RSA-4096 key, since the NSA's December 2026 advisory treats
256-bit elliptic curves, Ed25519 among them, as broken. Each tag's key applies
only where its key file exists; other machines keep the defaults.

## Keychain

`github.com` is tagged `keychain` and uses `~/.ssh/id_rsa`, whose passphrase the
macOS Keychain holds. To set it up on a Mac:

1. `ssh-keygen-keychain` creates the key with a random passphrase, stores the
   passphrase in the Keychain and loads the key into the system ssh-agent. It
   hands the passphrase to `ssh-keygen` and to Apple's `ssh-add` (Homebrew's
   cannot use the Keychain) through an askpass helper, so it never appears on
   the screen, the clipboard or a command line, and the Keychain holds the
   only copy. If the Keychain does not take it, the script deletes the key.
1. Add `~/.ssh/id_rsa.pub` to GitHub (Settings > SSH and GPG keys).

At each login the `com.msrl.dotfiles.ssh-add` LaunchAgent runs
`/usr/bin/ssh-add --apple-load-keychain`, which loads the key again without
asking. Its output goes to `~/Library/Logs/com.msrl.dotfiles.ssh-add.err`.

## YubiKey

Hosts tagged `yubikey` use a key generated in a YubiKey's OpenPGP applet,
which holds RSA-4096 on recent YubiKeys; PIV needs firmware 5.7 or later for it.
`gpg-agent.conf` enables gpg-agent's ssh-agent socket, which serves the key.
To set it up, with the YubiKey's serial number from `ykman list`:

1. If the OpenPGP applet holds no keys you need, or its PINs are unknown,
   `ykman --device SERIAL openpgp reset` erases it and restores the default
   PIN `123456` and admin PIN `12345678`.
1. `ykman --device SERIAL openpgp access change-admin-pin` and
   `ykman --device SERIAL openpgp access change-pin`
1. `gpg-card generate --algo=rsa4096 OPENPGP.3` generates the key in the
   authentication slot; pinentry asks for the admin PIN, possibly twice. With
   more than one OpenPGP card attached, first check that `gpg-card list` shows
   this YubiKey's serial number, since `gpg-card` acts on the card scdaemon
   selected.
1. `ykman --device SERIAL openpgp keys set-touch aut on` requires a touch for
   each use. Generating a key turns touch off, so set it afterwards.
1. Save the public key: run
   `SSH_AUTH_SOCK=$(gpgconf --list-dirs agent-ssh-socket) ssh-add -L` and
   write the line whose comment names the card's serial number to
   `~/.ssh/yubikey.pub`.
1. Tag the hosts that should use it in an untracked file in `~/.ssh/config.d`,
   which keeps their names out of this repository:

   ```
   Host HOSTNAME
       Tag yubikey
   ```

The first use after plugging the YubiKey in asks for the PIN, and every use
waits for a touch. If that YubiKey is not plugged in, even with another
OpenPGP card attached, ssh reports
`Load key "~/.ssh/yubikey.pub": invalid format`, because gpg-agent offers no
matching key and ssh then tries the public key file as a private key.
`gpg --card-status` shows the serial number of the card gpg-agent is using.

A host that also authorizes `~/.ssh/id_rsa` can be reached without the YubiKey
with `ssh -P keychain HOST`: the tag on the command line takes precedence over
the one in `~/.ssh/config.d`, so ssh uses the Keychain key through the system
ssh-agent.
