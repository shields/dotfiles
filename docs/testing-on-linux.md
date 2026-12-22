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

# Testing on Linux

`make test-linux` needs Docker. It copies the checkout into a temporary
directory outside the repository with `tools/stage_tree.sh`, which includes
files that are not yet committed and scans them with gitleaks. It then builds
`tools/linux-test.Dockerfile` for the machine's own architecture with that
directory as the context, which runs `./provision.sh` just as on a Linux box,
and finally runs `make actions-lock-install test lint` in the image as an
unprivileged user, which installs the locked dependencies first. The
image also has the cf that `tools/cf-version` pins, as CI does, and any skipped
test fails the run. It fails if any step fails.

The Codex tests start Codex's bubblewrap sandbox, which Docker's defaults
prevent, so the container runs with `/proc` unmasked (`systempaths=unconfined`)
and a seccomp profile that is Docker's default plus `clone`, `mount`,
`pivot_root`, `umount2` and `unshare` for every process.
`tools/moby-seccomp-default.json` is that default, unchanged from
[moby/profiles](https://github.com/moby/profiles) `seccomp/v0.2.3`, the version
Docker 29.8 builds in; `make test-linux` needs `jq` to add the rule. It needs
no AppArmor option because OrbStack's Docker runs without AppArmor.

`make test-linux MODULES="dev cloud"` provisions other modules (the default is
`dev`, whose tools `make test lint` needs, so keep it in the list), and
`LINUX_IMAGE` names the image (the default is `dotfiles-linux-test`).
