<!--
Copyright © 2020, 2022, 2026 Michael Shields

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

# macOS provisioning

1. `git clone https://github.com/shields/dotfiles.git ~/src/github.com/shields/dotfiles`
   (macOS offers to install git with the command line tools the first time you
   run it)
1. `cd ~/src/github.com/shields/dotfiles`
1. `./provision.sh`
1. Reboot

Additional steps not yet automated:

- Open Karabiner-Elements and grant permissions
- Open Chrome and sign in
- Open System Preferences:
  - Users & Groups > Login Items: add Karabiner-Elements

Many preferences can be translated to `defaults write` settings using
`tools/diff_defaults.py`.

# Dotfile preview and apply

Chezmoi reads its source files from `home/`, selected by `.chezmoiroot`.

| Source                                                                     | Installed file                                          |
| -------------------------------------------------------------------------- | ------------------------------------------------------- |
| `home/dot_gitconfig.tmpl`                                                  | `~/.gitconfig`                                          |
| `home/bin/`                                                                | `~/bin/`                                                |
| `home/dot_agents/AGENTS.md.tmpl`                                           | `~/.agents/AGENTS.md`                                   |
| `home/dot_agents/skills/`                                                  | `~/.agents/skills/`                                     |
| `home/dot_bash_profile`                                                    | `~/.bash_profile`                                       |
| `home/dot_bashrc`                                                          | `~/.bashrc`                                             |
| `home/dot_claude/CLAUDE.md.tmpl`                                           | `~/.claude/CLAUDE.md`                                   |
| `home/dot_claude/executable_statusline.sh`                                 | `~/.claude/statusline.sh`                               |
| `home/dot_claude/hooks/executable_dependency_guard.py`                     | `~/.claude/hooks/dependency_guard.py`                   |
| `home/dot_claude/skills/`                                                  | `~/.claude/skills/`                                     |
| `home/dot_codex/AGENTS.md.tmpl`                                            | `~/.codex/AGENTS.md`                                    |
| `home/dot_codex/hooks.json`                                                | `~/.codex/hooks.json`                                   |
| `home/dot_codex/hooks/git_guard.py`                                        | `~/.codex/hooks/git_guard.py`                           |
| `home/dot_codex/rules/`                                                    | `~/.codex/rules/`                                       |
| `home/dot_config/alacritty/alacritty.toml`                                 | `~/.config/alacritty/alacritty.toml`                    |
| `home/dot_config/bat/config`                                               | `~/.config/bat/config`                                  |
| `home/dot_config/emacs-plus/build.yml`                                     | `~/.config/emacs-plus/build.yml`                        |
| `home/dot_config/ghostty/config`                                           | `~/.config/ghostty/config`                              |
| `home/dot_config/git/ignore`                                               | `~/.config/git/ignore`                                  |
| `home/dot_config/herdr-app/settings.json`                                  | `~/.config/herdr-app/settings.json`                     |
| `home/dot_config/herdr-app/themes/shields.json`                            | `~/.config/herdr-app/themes/shields.json`               |
| `home/dot_config/repomix/repomix.config.json`                              | `~/.config/repomix/repomix.config.json`                 |
| `home/dot_config/starship.toml`                                            | `~/.config/starship.toml`                               |
| `home/dot_config/yt-dlp/config`                                            | `~/.config/yt-dlp/config`                               |
| `home/dot_emacs.d/early-init.el`                                           | `~/.emacs.d/early-init.el`                              |
| `home/dot_emacs.d/init.el`                                                 | `~/.emacs.d/init.el`                                    |
| `home/dot_emacs.d/lisp/`                                                   | `~/.emacs.d/lisp/`                                      |
| `home/dot_emacs.d/shields-theme.el`                                        | `~/.emacs.d/shields-theme.el`                           |
| `home/dot_iTerm2/shell_integration.zsh`                                    | `~/.iTerm2/shell_integration.zsh`                       |
| `home/dot_inputrc`                                                         | `~/.inputrc`                                            |
| `home/dot_mailrc`                                                          | `~/.mailrc`                                             |
| `home/dot_npmrc`                                                           | `~/.npmrc`                                              |
| `home/dot_profile`                                                         | `~/.profile`                                            |
| `home/dot_ripgreprc`                                                       | `~/.ripgreprc`                                          |
| `home/dot_tmux.conf`                                                       | `~/.tmux.conf`                                          |
| `home/dot_vimrc`                                                           | `~/.vimrc`                                              |
| `home/dot_wgetrc`                                                          | `~/.wgetrc`                                             |
| `home/dot_zprofile`                                                        | `~/.zprofile`                                           |
| `home/dot_zshenv`                                                          | `~/.zshenv`                                             |
| `home/dot_zshrc`                                                           | `~/.zshrc`                                              |
| `home/exact_dot_zsh.d/`                                                    | `~/.zsh.d/`                                             |
| `home/private_Library/LaunchAgents/`                                       | `~/Library/LaunchAgents/`                               |
| `home/private_Library/private_Application Support/desktoppr/navy_blue.png` | `~/Library/Application Support/desktoppr/navy_blue.png` |
| `home/private_Library/private_Fonts/`                                      | `~/Library/Fonts/`                                      |
| `home/private_Library/private_Keyboard Layouts/`                           | `~/Library/Keyboard Layouts/`                           |
| `home/private_dot_gnupg/gpg-agent.conf`                                    | `~/.gnupg/gpg-agent.conf`                               |
| `home/private_dot_ssh/config`                                              | `~/.ssh/config`                                         |

`home/.chezmoiignore` installs the Alacritty, emacs-plus, Ghostty, gpg-agent and
Herdr files, the transcribe skill, `~/Library` and the scripts in `~/bin` that
need a Mac only on macOS. It never installs `home/dot_emacs.d/AGENTS.md`, the
instructions for agents that edit the Emacs configuration, the
`home/dot_emacs.d/CLAUDE.md` that imports them for Claude Code, or
`home/dot_emacs.d/provision.el`, which `provision.sh` runs from the checkout.
Where `/etc/cog-gateway` exists, it leaves out `~/.codex/rules/no-push.rules`,
which `cog` removes in a gateway guest. `exact_dot_zsh.d` makes `~/.zsh.d` hold
only its files: `.zshrc` sources every `*.zsh` there, so apply reports any other
file as a conflict to remove. The `private_` directories are installed with
mode 0700 and the others with 0755. Where one already exists with another mode,
as `~/.ssh` may, the first apply reports the change as a conflict.

Edit the source files and, from this checkout, run:

```sh
make diff
make apply
```

Both targets use this checkout explicitly, so they work from git worktrees too.
Chezmoi reads the working files, including uncommitted and untracked files in
`home/`. Keep only deployable configuration there, apart from the files that
`home/.chezmoiignore` never installs. Use `./provision.sh` to install the other
dotfiles.

Chezmoi is in the base Brewfile module; on an existing machine, install it
with `brew install chezmoi` before the first preview. `provision.sh` applies
these files before installing packages. Both it and `make apply` fail if an
existing file conflicts, including on the first adoption. Debian starts a new
account with copies of `/etc/skel/.bashrc` and `/etc/skel/.profile`, and in a
Lima VM Lima's boot script appends a block that adds `/usr/sbin` and `/sbin` to
`PATH` to those and to `.zshrc`, creating whichever is missing. On Linux
`provision.sh` first removes each of the three that, without those blocks, is
empty or still identical to its skeleton. The installed `.profile`, `.bashrc`
and `.zshrc` mention `# Lima BEGIN`, which keeps Lima from appending the block
to them, so a Lima VM's login shells do not have `/usr/sbin` and `/sbin` on
`PATH`. After reviewing `make diff`, resolve the differences in the source
files or use:

```sh
chezmoi --source "$PWD" --less-interactive apply
```

That command asks before replacing conflicting files. To keep edits made
directly to an installed, untemplated file, use
`chezmoi --source "$PWD" re-add ~/.config/bat/config` (substituting its path)
and review the git diff. For `.gitconfig`, edit its template or use
`chezmoi --source "$PWD" merge ~/.gitconfig`. The templates for
`~/.agents/AGENTS.md`, `~/.claude/CLAUDE.md` and `~/.codex/AGENTS.md` only
include `.agents/AGENTS.md`, `.claude/CLAUDE.md` and `.codex/instructions.md`
from the checkout, and `re-add` skips a templated file without an error, so
make an edit to one of those installed files in the checkout's file instead.

The Git template sets the personal email and GitHub username for `shields`
on Linux and on Macs with neither DEP nor MDM enrollment. Other accounts and
enrolled Macs receive the shared settings without those identity fields. A
failed enrollment query stops the update. `~/.config/git/config`, including
the guest's credential helper, stays outside chezmoi's managed files.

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
waits for a touch. If the YubiKey is not plugged in, ssh reports
`Load key "~/.ssh/yubikey.pub": invalid format`, because gpg-agent offers no
matching key and ssh then tries the public key file as a private key.

# Terminal look

Ghostty (`home/dot_config/ghostty/config`) and Herdr
(`home/dot_config/herdr-app/`) use the font and colors of the iTerm2 profile in
`.iTerm2/com.googlecode.iterm2.plist`: CommitMonoShields Nerd Font at 12
points, black on white, and the same 16 ANSI colors. iTerm2 reads 8-bit color
values as Display P3, and Ghostty does too with
`window-colorspace = display-p3`. Herdr draws only sRGB, so its theme,
`home/dot_config/herdr-app/themes/shields.json`, holds Ghostty's colors
converted to sRGB; all twelve chromatic ANSI colors lie outside sRGB and lose
some saturation. Generate it after changing Ghostty's colors:

```sh
bun run tools/herdr-theme.ts > home/dot_config/herdr-app/themes/shields.json
```

`tests/test_terminal_look.py` checks that Ghostty's colors are the iTerm2
profile's, that the Herdr theme is up to date, and that Herdr's font and
minimum contrast are Ghostty's. Herdr has no setting for the colors of the text
under the cursor or in a selection: the cursor's text is the background color,
white as in the other two, and selected text keeps its own color where iTerm2
and Ghostty draw it black. Herdr takes the theme and font from `settings.json`
only where its layout sets none: the main layout sets neither, and the
Terminals and Herdr 98 layouts set their own theme and font size. A theme
chosen in Herdr's theme picker overrides both the layout's and the one in
`settings.json`. Herdr rewrites `settings.json` when its Settings window
changes something. `make apply` and provisioning then report a conflict
instead of replacing it; to keep the change, run
`chezmoi --source "$PWD" re-add ~/.config/herdr-app/settings.json` as described
in [Dotfile preview and apply](#dotfile-preview-and-apply).

# Whitespace display

Emacs and Vim wrap long lines without inserting newlines. Display markers use
dark blue (`#365773`) on pale blue (`#e8f4ff`) to distinguish them from file
contents, except that a no-break space that is not trailing is gray (`#949494`)
with no background of its own. That is the lightest gray with 3:1 contrast
against white, the background in Vim and graphical Emacs. Terminal Emacs uses
the terminal's own background and foreground, which are white and black in
Ghostty, Herdr and iTerm2, and assumes that background is white, so the gray
keeps its 3:1 contrast there too. Ghostty's `minimum-contrast = 2.95` and
Herdr's `minimum_contrast` of the same value then keep the gray in Vim and
terminal Emacs instead of replacing it with black. CommitMonoShields
Nerd Font contains all four glyphs, two of which its build adds (see
`commit-mono/README.md`); iTerm2 uses the same font as graphical Emacs.

| Meaning        | Marker       | Emacs                                        | Vim                                 |
| -------------- | ------------ | -------------------------------------------- | ----------------------------------- |
| Soft wrap      | `⸗` (U+2E17) | End of the screen line                       | Start of the continuation           |
| Tab            | `⇥` (U+21E5) | Preserves tab stops, except a one-column tab | Preserves tab stops                 |
| Trailing space | `␣` (U+2423) | One per space, except at point               | One per space, except at the cursor |
| No-break space | `⍽` (U+237D) | Gray; marker colors if trailing              | Same                                |

In Emacs the tab marker is `⇥` followed by the tab itself, so a tab that is only
one column wide (it starts in the last column before a tab stop) pushes the text
after it a full tab width to the right. With tab width 8, `abcdefg<Tab>X` puts
`X` 16 columns from the left edge instead of 8. Tabs two or more columns wide,
and the blank tabs described below, keep their stops.

Ordinary spaces remain blank. Tabs remain blank in Go source, `go.mod`,
`go.work`, and Makefiles, including trailing tabs. Trailing spaces remain
visible in those files. TSV tabs remain visible as `⇥`. Emacs recognizes these
formats by major mode: `go-ts-mode`, `go-mod-ts-mode`, `go-work-ts-mode`, and
`makefile-mode` with the modes derived from it. Vim recognizes them by
filetype: `go`, `gomod`, `gowork`, `make`, and `automake`. The editors do not
agree on every file name: `Makefile.common` has blank tabs in Vim, where it is a
Makefile, but `⇥` in Emacs, where it is not. For another format that requires
tabs, add its mode to `shields/tab-required-modes` in Emacs or its filetype to
`g:shields_tab_required_filetypes` in Vim. Emacs buffer-local
`shields/show-tabs` and Vim buffer-local `b:shields_show_tabs` can also disable
tab markers. Emacs applies `shields/show-tabs` when a major mode starts and
after file-local and directory-local variables load, so set it there, for
example with `-*- shields/show-tabs: nil -*-` on a file's first line. After
changing it by hand, evaluate `(shields/update-whitespace-style)` with `M-:`; a
hand-set value lasts only until the next major mode change, including
`M-x normal-mode` and `M-x revert-buffer`. In Emacs, a `whitespace-style` set by
`.dir-locals.el` or a file's local variables replaces this configuration's style
for that buffer, tab handling included, and a `space-mark` in it draws U+00A0 as
its own mark (`¤`) instead of `⍽`. The `␣` markers and the `⍽` markers on
trailing no-break spaces are not part of the style: every style keeps them
except `nil`, which turns them off too, leaving every no-break space a gray
`⍽`.

Both editors draw U+00A0 and U+202F as `⍽`: in the marker colors in trailing
whitespace, a run of spaces, tabs, and no-break spaces that ends the line, and
in gray elsewhere. In Emacs, trailing whitespace that ends at point stays
unmarked, so a `␣` does not flash while you type a word and a space; the markers
return when point moves away, but its no-break spaces stay gray. Vim does the
same for trailing whitespace that ends at the cursor when the cursor is past the
end of its line: in Insert and Replace mode, after `$` in Visual mode, in a
prompt buffer, and with `'virtualedit'` past the end. In Normal mode the cursor
rests on the last character, so after `<Esc>` the run is marked, as it is in
Emacs with point before its last blank. Each window follows its own cursor, and
GUI Vim marks trailing whitespace always. Vim's `trail:` draws `␣` only for
spaces followed by nothing but spaces and tabs, so a space before a trailing
no-break space is blank in Vim, where Emacs draws `␣`; Vim gives that cell the
marker colors, so only the glyph differs. Emacs also keeps `whitespace-mode`'s
highlights for a space before a tab (orange), `tab-width` or more spaces after a
tab (yellow), and a missing final newline (olive, on the last character, except
while point is at the end of the buffer), including in buffers where tabs are
blank. They cover the spaces when `indent-tabs-mode` is on, as in Makefiles, and
the tab when it is off. Vim has none of them.

In Emacs the `␣` and trailing `⍽` markers are overlays, not a `display` text
property set by font-lock. Indirect buffers share text properties but each has
its own point and `whitespace-mode` state, and copied text would carry the
property into other buffers. A hook mirrors edits among the buffers that share
text so that each refreshes its own overlays.

Vim paints every cell that `'listchars'` draws for a tab, a trailing space, or a
no-break space with the `SpecialKey` group, in every window. To let tabs be
blank, `.vimrc` gives `SpecialKey` no attributes (set explicitly, because Vim
restores the defaults of a cleared group when `'background'` changes) and colors
the markers with window-local `matchadd()` matches below `hlsearch`. At priority
-1 they cover `⇥`, `␣`, the spaces and no-break spaces in trailing whitespace,
and the characters Vim shows as `^X` or `<xx>`; at priority -2 a gray match
covers every no-break space, so trailing ones keep the marker colors. `⸗`
and `…` come from `NonText`. Vim applies the matches when a buffer is displayed,
when its filetype changes, when a window is created, and when `'list'` is set,
so after changing `b:shields_show_tabs` by hand, run `:doautocmd BufWinEnter`.
The tradeoffs: `:map` listings no longer color special keys, `clearmatches()`
removes the marker and no-break space colors from a window until one of those
events (moving the cursor onto trailing whitespace restores only the trailing
markers), `'cursorcolumn'` and `'colorcolumn'` do not tint marker cells, a line
of a million characters redraws slowly (about 0.35 s), and a long stretch of
alternating spaces and tabs followed by more text takes time that grows with the
square of its length: 0.3 s at 8,000 characters. From about 22,000 characters a
redraw reaches Vim's `'redrawtime'` of 2 s, and Vim stops coloring that line and
the lines below it.

On the line where the cursor ends trailing whitespace, the marker match skips
the line, and a match at priority -3 gives the spaces there `ShieldsHidden`,
whose only attribute is standout. No highlight attribute hides a glyph, and
terminals that enforce a minimum contrast, as Ghostty does here, show a
foreground that matches the background, so in a terminal with colors `.vimrc`
sets `t_so` and `t_se` to SGR 8 and 28, the terminal's invisible attribute, in
place of standout. Strikethrough would hide the text that the syntax files for
Markdown and HTML strike. These matches name the line, and Vim replaces them
when the cursor moves, when Insert mode is entered or left, when a window is
entered, and when an edit moves the cursor of another window on the buffer. The
tradeoffs: any highlight with standout is invisible in a terminal with colors,
though Vim's default colors do not use it there and only the `lss` syntax, the
`quiet` and `sorbet` color schemes, and `blue` with true color do; a terminal
without SGR 8 shows the `␣` there in the default colors (tmux passes SGR 8 on
when the outer terminal's terminfo has `invis`), and one without colors shows it
as it shows the other markers; a search match there shows its `␣`, because the
hiding match is below `hlsearch` too; an edit to a buffer that is not current,
such as `setbufline()` from a timer, leaves the matches in the windows on it
where they were until their cursors move; and an edit from a timer or job
callback while Vim waits in Insert mode, as in a prompt buffer that shows
output, takes effect at the next key.

Vim uses true color in iTerm2 and terminals advertising it through `COLORTERM`;
its 256-color fallback uses colors 24 and 195, and 246 for the gray. Emacs
uses the exact colors in true-color terminals and graphical frames, and the same
palette colors in terminals whose xterm palette it knows: the xterm family and
those it treats alike, such as rxvt, st, screen, and tmux. Other terminals get
the nearest of the colors Emacs registers for them, which for putty-256color,
gnome-256color, vte-256color, mlterm-256color, and nsterm-256color are only 8.
With 16 colors the markers are bright blue on bright white and the gray `⍽` is
bright black, the nearest color to the gray. With 8, or without bright black,
the markers are blue on white and the `⍽` is cyan, because the nearest color to
the gray is the white background. With wrapping explicitly disabled, both
editors use `…` to mark truncated text.

`~/bin/pager` keeps less's normal line wrapping. Less 710 has no setting for a
soft-wrap marker, custom tab markers, trailing-space markers, or filetype
exceptions. Its `--rscroll` option marks **truncation**, not wrapping, so the
pager uses `…` with colors 24 and 195 when `-S` is requested. It sets
`LESSCHARSET=utf-8` because less otherwise reads only the first byte of `…` in
the C locale or in a UTF-8 locale that is not installed. Input is passed
through unchanged, preserving searching, copying, and ANSI formatting. The
optional `--PROC-TAB` flag can reveal tabs as `^I` for inspection. See
`man less`, the [less release notes][less-rscroll], and
[Vim's display options][vim-display].

These settings change display only. In Emacs, `whitespace-style` does not
include `trailing`, because the `␣` and trailing `⍽` markers replace its
highlight, but `whitespace-cleanup`, `whitespace-cleanup-region`,
`whitespace-report` and `whitespace-report-region` see `trailing` in this
configuration's style while they run. They trim and count trailing spaces, tabs
and U+00A0 as they do with whitespace.el's own style (which does not treat
U+202F as trailing). The style's `space-before-tab`, `space-after-tab` and
`missing-newline-at-eof` apply too, so the cleanup commands add a missing final
newline and rewrite tabs next to spaces. With `indent-tabs-mode` off, as it is
by default here, a tab that follows spaces or precedes `tab-width` or more
spaces becomes spaces. With it on, the spaces before a tab are deleted and
`tab-width` spaces after one become a tab. Do not run the cleanup commands on
tab-separated files. The `cleanup`, `auto-cleanup`, `report-on-bogus` and
`abort-on-bogus` values of `whitespace-action`, which call these commands,
behave the same way.
Only the current buffer sees the added `trailing`, and only while the command
runs, even if it fails or is interrupted. A `whitespace-style` set by
`.dir-locals.el` or a file's local variables is used exactly as given: without
`trailing`, these commands neither trim nor count trailing blanks, and with
`nil` they change and report nothing. On save, ws-butler removes trailing
whitespace from the lines that were edited; `whitespace-cleanup` trims the whole
buffer.

Run `./provision.sh` to install the configuration and the font (it copies the
font into `~/Library/Fonts/` rather than linking it, so run it again after the
font is rebuilt), then restart Emacs and Vim; new pager processes use the
configuration immediately. Restart iTerm2 if it still has the old font cached.

[less-rscroll]: https://www.greenwoodsoftware.com/less/news.661.html
[vim-display]: https://vimhelp.org/options.txt.html#%27listchars%27

# Brewfile modules

What `provision.sh` installs with Homebrew is split into modules,
`brew/<module>.Brewfile`. The `Brewfile` in the root only loads `base`, the
operating system's own module (`macos` or `linux`) and the optional modules
that are selected.

| Module  | Contents                                                                                                       |
| ------- | -------------------------------------------------------------------------------------------------------------- |
| `base`  | Always installed: git, gh, shell tools, Python, Node, Go, uv, and the Claude Code and Codex casks.             |
| `dev`   | Linters, formatters, language servers, compilers and other development tools, and the cargo, go and npm tools. |
| `cloud` | Cloud and Kubernetes command-line tools, including the Google Cloud CLI and Cloudflare's `cf` (from npm).      |
| `data`  | Databases, notebooks, mail and sync tools.                                                                     |
| `media` | Image, audio and video tools.                                                                                  |
| `macos` | Always installed on macOS: casks, Mac App Store apps, GNU tools, Emacs Plus and other macOS-only packages.     |
| `linux` | Always installed on Linux: Emacs.                                                                              |

```
./provision.sh [--remove-modules] [MODULE... | none]
```

- The selection is saved in `~/.config/dotfiles/brew-modules`, as a
  space-separated list that may be empty. Without arguments, `./provision.sh`
  uses the saved selection. Where none is saved, macOS installs every optional
  module and Linux installs `dev`.
- Module names on the command line replace the saved selection. `none` selects
  no optional modules.
- Naming fewer modules than are installed would uninstall their packages, so
  `provision.sh` stops and prints what `brew bundle cleanup` would uninstall.
  Pass `--remove-modules` to go ahead. That also uninstalls a dropped module's
  npm, cargo or go packages when no remaining module lists any of that type,
  which `brew bundle cleanup` leaves alone and its preview leaves out.
- A module added to `brew/` is not installed on a machine that has a saved
  selection until you name it once, for example
  `./provision.sh dev cloud newmodule`.
- To change what a module installs, edit `brew/<module>.Brewfile`, or run
  `brew bundle add --file=brew/<module>.Brewfile ...` (or `remove`).
- To check a machine against its modules, run
  `brew bundle check --verbose --no-upgrade` and `brew bundle cleanup` (without
  `--force`) in an interactive shell. Without `--no-upgrade`, the check also
  fails for any npm, cargo or go entry with a newer version, since provisioning
  holds each release back for three days. The cargo entries are found only where
  rustup's `bin` is on the `PATH`, which `.zshrc` arranges.
- Do not run `brew bundle dump`: it would replace the loader with a flat list.

Provisioning upgrades formulae through Bundle, which also manages services
declared with `restart_service: :changed` in a Brewfile. Cask upgrades run
separately and exclude Chrome. The macOS Brewfile installs
`shields/tap/mute-on-lock` with `restart_service: :changed` to start its login
service and restart it on upgrades. The dev Brewfile installs ghist and freshl
from the same tap as bottles, so Homebrew's `rust` formula is not installed. The
tap has bottles for Apple silicon on macOS 15 and later and for Linux on arm64
and x86_64; anywhere else, Homebrew builds them from source with its `rust`.

With `dev`, provisioning also uninstalls each rustup toolchain pinned to a
version or a date, as a project's `rust-toolchain.toml` names one, that nothing
has run in 30 days, and clears bun's package cache. rustup installs a toolchain
again when a project's `rust-toolchain.toml` next calls for it.

# Persistent Linux box

A Linux machine that you reach over SSH gets the same shell, git, Emacs (in the
terminal) and agent setup as the Mac. It needs Debian 13 on x86_64 or arm64 and
a regular user with sudo; Homebrew refuses to run as root.

1. `sudo apt update && sudo apt install git tmux`
1. `git clone https://github.com/shields/dotfiles.git ~/src/github.com/shields/dotfiles`
1. `cd ~/src/github.com/shields/dotfiles`
1. Run `tmux`, then `./provision.sh [MODULE...]` inside it, so that a dropped
   connection does not stop a run that takes tens of minutes. The default is the
   `dev` module; see Brewfile modules above.
1. If sudo asks for a password, expect two prompts: one at the start, for the
   packages that `provision/linux-system.sh` installs from apt, and a second one
   near the end, for the libraries that Playwright's browser needs and for
   making zsh the login shell.

`provision.sh` makes Debian's `/usr/bin/zsh` the login shell, generates the
`en_US.UTF-8` locale and installs Homebrew in `/home/linuxbrew/.linuxbrew`.
Running it again is safe, and takes a few minutes.

Nothing secret is in the repository, so log in once on each machine:

- GitHub: `gh auth login`, or a fine-grained token that is limited to the
  repositories you need: `gh auth login --with-token`. git uses `gh` as its
  credential helper.
- Claude Code: `claude auth login`, or run `claude setup-token` and put the
  token in `~/.config/secrets/CLAUDE_CODE_OAUTH_TOKEN` (mode 0600). Interactive
  zsh shells on Linux export it from there.
- Codex: `codex login --device-auth`
- Cloudflare, for the agents (optional): an API token, and nothing else, in
  `~/.config/secrets/CLOUDFLARE_API_TOKEN` (mode 0600). `c`, `cg` and `cx` pass
  it to the agent as `CLOUDFLARE_API_TOKEN`, drop every other Cloudflare
  credential from its environment, and refuse to start when the file holds
  anything else. `.codex/README.md` says what the token should allow.

`cg` starts Claude Code like `c`, but on GLM-5.3 through Fireworks'
Anthropic-compatible API, and `cgw` is `cg --worktree`. It needs a Fireworks API
key in `~/.config/secrets/FIREWORKS_API_KEY` (mode 0600), which it reads at
launch and passes only to that `claude`, in place of the Claude login. Outside a
throwaway VM the sandbox hides the key from the commands that `claude` runs, but
its hooks and MCP servers inherit it. A Lima VM made by `cog` holds no key: when
the Mac has one, the file there holds the placeholder `cog`, which `cog`'s
gateway on the Mac replaces with the key (see "Throwaway VMs"), and otherwise
the file is absent and `cg` fails. Every model alias maps to
`accounts/fireworks/models/glm-5p3`, and so does every subagent, whatever model
it names. The status line's cost is at Fireworks' rates, because provisioning
installs `provision/claude-model-pricing.json` as a managed-settings drop-in
(`managed-settings.d/50-model-pricing.json` in
`/Library/Application Support/ClaudeCode/` on a Mac, which takes `sudo` once,
and in `/etc/claude-code/` on Linux); Claude Code reads `modelPricing` from
managed settings only. On GLM, Claude Code's WebSearch, image input and fast
mode do not work.

Login shells set `LANG` to `en_US.UTF-8` when the SSH client did not send one,
but a non-interactive `ssh box command` runs without a `LANG` unless the client
sends it (`SendEnv LANG`). The system `ssh_config` of Debian and of macOS's own
`/usr/bin/ssh` does, but Homebrew's `ssh`, which `provision.sh` installs and
`.zshrc` puts first in `PATH` on a Mac, does not.

# Throwaway VMs

Throwaway VMs, on this Mac with Lima or in Cloudflare containers, where Claude
Code and Codex run with no sandbox and no permission prompts, are made by the
`cog` command from [shields/cog](https://github.com/shields/cog), which also
runs the gateway that keeps a VM's GitHub access to the repositories it is
granted and, for a Lima VM, holds the model credentials. Its README describes
installing and using it. A VM is a clone of a base that `cog base` provisions
from a dotfiles checkout, so what follows is what `cog` needs from this
repository and what this repository reads from a VM.

`cog` needs from a dotfiles checkout:

- a git work tree with an executable `./provision.sh [MODULE...]` that honours
  `DOTFILES_KEEP_BREW_DOWNLOADS` and leaves Homebrew at
  `/home/linuxbrew/.linuxbrew` with `uv`, `gh` and the `claude-code@latest` and
  `codex` casks;
- `.claude/settings.json` with a non-empty `permissions.deny` that includes the
  five `git push` rules the gateway setup removes (`Bash(git push*)`,
  `Bash(git -C * push*)`, `Bash(git -c * push*)`, `Bash(git --git-dir* push*)`
  and `Bash(git --work-tree* push*)`), a `PreToolUse` hook whose command
  contains `git_guard.py`, and optionally `statusLine`;
- `tools/configure_codex.py`, which `cog` runs again after it writes the
  throwaway marker;
- `~/.codex/rules/no-push.rules`, which `cog` removes in a gateway guest.

This repository reads two marker files that `cog` writes in the guest:
`/etc/cog-throwaway`, whose presence makes the machine a throwaway VM, and
`/etc/cog-gateway`, one line holding the VM's UUID, or `cloudflare`.
`home/dot_zshrc`, `home/dot_zshenv`, `home/exact_dot_zsh.d/wt.zsh`,
`home/dot_codex/hooks/git_guard.py`, `home/dot_claude/executable_statusline.sh`,
`home/.chezmoiignore`, `tools/configure_codex.py`,
`provision/claude-throwaway-prompts.json` and `provision.sh` read them,
`.claude/CLAUDE.md` tells Claude Code what the second requires of a branch it
pushes, and `tests/test_cog_contract.py` checks that each names its marker and
that `.claude/settings.json` satisfies the list above. Where the second file
holds a UUID, `wt` names a new worktree's branch `cog/UUID/worktree-NAME`, since
the gateway accepts pushes only to `cog/UUID/*`. Where `/etc/cog-gateway`
exists, `provision.sh` leaves the credential helper for `https://github.com` in
`~/.config/git/config` alone, because `cog` puts the gateway's helper there
(replacing the `gh` helper that an earlier run wrote).

`DOTFILES_GITHUB_GATEWAY_MARKER` points `wt` at another path than
`/etc/cog-gateway`, so a test can run on a cog VM. `git_guard.py` takes it only
as a way to hide the marker: when it names any other path, the hook denies
`git push` as on a machine with no gateway, so nothing that sets the hook's
environment can lift the push check. Export it only in a test.

In a throwaway VM, Claude Code runs in bypass permissions mode, and the managed
settings that `cog` writes allow only managed permission rules and hooks, so the
Bash prompts that remain come from Claude Code's own safety checks, such as the
one for an `rm` that could reach `/`, the home directory or the working
directory. Claude Code denies that prompt itself after two minutes (at once
after three have gone unanswered in a session, and in `claude -p`); the other
checks wait for an answer. On every Linux machine, `provision/linux-system.sh`
installs `provision/claude-throwaway-prompts.json` as the managed settings
drop-in `/etc/claude-code/managed-settings.d/60-throwaway-prompts.json`, since
the VM runs only managed hooks. Its `PermissionRequest` hook for `Bash` and
`Monitor` denies each prompt of those tools at once, in any permission mode,
where `/etc/cog-throwaway` exists, and does nothing elsewhere; if the hook
itself fails, Claude Code denies the prompt too. A person attached to the VM
cannot approve what it denies. Its message tells the model not to work around
the check, to send a command that deletes nothing again in plain syntax, to give
a removal a literal path or skip it, and to tell the user. Claude's questions
and plan mode still wait for an answer.

A Lima VM holds no Claude token and no Fireworks key. `cog` points
`api.anthropic.com` and `api.fireworks.ai` at its gateway in the VM's
`/etc/hosts` and writes the placeholder `cog` to
`~/.config/secrets/CLAUDE_CODE_OAUTH_TOKEN`, unless `cog new` got
`--no-claude`, and, when the Mac has a Fireworks key, to
`~/.config/secrets/FIREWORKS_API_KEY`; the gateway on the Mac replaces the
placeholder with a real credential. That works because of three things here,
which `cog` relies on:

- on Linux, where `/etc/cog-gateway` is a regular file, `.zshenv`
  exports `SSL_CERT_FILE`, `NODE_EXTRA_CA_CERTS` and `REQUESTS_CA_BUNDLE` as
  the system bundle, which holds the gateway's CA, so Claude Code trusts the
  gateway for those names;
- on Linux, where `~/.config/secrets/CLAUDE_CODE_OAUTH_TOKEN` exists, `.zshrc`
  exports `CLAUDE_CODE_OAUTH_TOKEN` from it, so Claude Code sends
  `Authorization: Bearer cog` and stays in direct mode;
- `cg` sends the content of `FIREWORKS_API_KEY` as the bearer token to
  `https://api.fireworks.ai/inference` and no other credential.

When Claude or Fireworks is wired, `cog new` checks in the VM's interactive zsh,
before it hands over the VM, that `NODE_EXTRA_CA_CERTS` is exported as
`/etc/ssl/certs/ca-certificates.crt` and, unless `--no-claude`, that
`CLAUDE_CODE_OAUTH_TOKEN` is exported as `cog`. A change to either needs the
same change in `cog`. `home/bin/executable_review-with` starts a `claude` too,
and exports the placeholder for it where
`~/.config/secrets/CLAUDE_CODE_OAUTH_TOKEN` holds exactly `cog`, so a change to
that file or word needs the same change in it.

On a Mac, `cog proxy enable` makes the gateway serve the Mac's own Claude Code
too, and `c` uses that where `~/.config/secrets/cog/proxy-url` exists. That file
holds the whole value for `HTTPS_PROXY`, including a key, so `c` reads it with
a builtin and exports it only in the subshell that runs `claude`, never in an
argument. It first runs `cog proxy status` and starts nothing unless the output
begins with `listening `, because behind a proxy that does not listen Claude
Code and everything it starts would have no HTTPS at all. In that subshell it
exports `NODE_EXTRA_CA_CERTS` as `~/.local/state/cog/ca.pem` (cog's copy of the
gateway's CA, in place of any inherited value), `CLAUDE_CODE_OAUTH_TOKEN` as
`cog`, and `NO_PROXY` with `localhost`, `127.0.0.1`, `::1`, `[::1]` and
`github.com` added. It also unsets what Claude Code would read before these: `https_proxy`, `no_proxy`
(which joins `NO_PROXY`), and the credentials and provider switches that
outrank the placeholder, `ANTHROPIC_API_KEY`, `ANTHROPIC_AUTH_TOKEN`,
`ANTHROPIC_CUSTOM_HEADERS`, `ANTHROPIC_BASE_URL` and `CLAUDE_CODE_USE_*`.

Claude Code then sends its HTTPS connections through the gateway, which answers
`api.anthropic.com` itself with a pool account and tunnels other hosts
untouched, but only to port 443. A connection to any other port fails, and so
does a call to `api.anthropic.com` from a program that neither trusts the
gateway's CA (curl needs `--cacert ~/.local/state/cog/ca.pem`) nor reads
`NODE_EXTRA_CA_CERTS`. The sandbox takes `HTTPS_PROXY` as the upstream of its
own proxy, so the connections of sandboxed commands go through the gateway too,
and one to another port, as for git over ssh, fails. The sandbox connects
directly, on any port, to a host that `NO_PROXY` names, which is why `c` adds
`github.com`; for another host, export `NO_PROXY` naming it before `c`, which
keeps it. The README of `cog` lists these and the other limits under "Claude
Code on the Mac". Programs that Claude Code starts outside its sandbox inherit
`HTTPS_PROXY`, and so the key, with `NODE_EXTRA_CA_CERTS` and `NO_PROXY`, but
not `CLAUDE_CODE_OAUTH_TOKEN`, which Claude Code withholds from them: a `claude`
that one of them starts needs `CLAUDE_CODE_OAUTH_TOKEN=cog` or `HTTPS_PROXY`
unset. `cg` and `cx` are not affected. Claude Code treats
`CLAUDE_CODE_OAUTH_TOKEN` as a long-lived, inference-only login, so a `c`
session has no Remote Control, Claude in Chrome, background sessions or
`/ultrareview`; plain `claude` has the Mac's own login for those.
`cog proxy disable` removes the file, and `c` then uses the Mac's own login
again. `cog` relies on those two paths, on that word and on the placeholder, and
a change to any of them needs the same change there.
`home/bin/executable_review-with` starts a `claude` too, and exports the
placeholder for it where `NODE_EXTRA_CA_CERTS` is the CA path, so a change to
that path or the placeholder needs the same change in it.

In a pooled session, the status line script does not ask Anthropic's usage
endpoint, which answers 403 to a pool token, and never reads the Mac's own
login. The session is pooled on a Mac when the proxy that curl uses
(`https_proxy`, else `HTTPS_PROXY`) has the shape `http://cog:KEY@[::1]:PORT`
(the script only tests it against a pattern; curl reads it from the
environment, so the key is in no argument, file or output), and on Linux when
`/etc/cog-gateway` exists and the file that `.zshrc` exports
`CLAUDE_CODE_OAUTH_TOKEN` from holds exactly `cog`. Neither counts when
`ANTHROPIC_BASE_URL` names another host, as in a `cg` session, which uses no
pool account. The script then fetches
`https://api.anthropic.com/__cog__/pool` from the gateway, with
`--cacert ~/.local/state/cog/ca.pem` on a Mac (the system bundle already trusts
the CA on Linux), and caches the outcome, a failure too, for 30 seconds in
`pool.json` beside the usage cache. In place of the five-hour, week and Fable
segments it shows one segment for the whole pool, followed by one for each
account that the gateway has stopped using. For each window, the pool's segment
sums the remaining percents of the accounts that can serve before the first
reset of that window in any of them, by the rules for bold below: an account
held for a refused token never counts, and one held at its limit counts only
when its hold ends before that reset and that end is not the gateway's
stand-in. One with no reading of the window counts as unused, even when it has
no access to Fable. The five-hour sum is followed by the time left until each
five-hour reset, and the week's and Fable's sums by the hours left in each
week, soonest first, of every account not held for a refused token. Three
accounts, one of them with no five-hour reading, can show
`287% 2:30/4:12 142% F.204% 37/124/166h`. Only buckets that have not expired
count, and a reading that the gateway gave no reset adds no time. A window
appears only when an account not held for a refused token has a reading of it. With no window to
show, the pool's segment is `??`, or is left out when every account is held.
The held accounts' segments come in the order that the accounts come back, and
each says why and for how long: `out 62h` (or `42m`) when its limit rejected a
request, `401 9m` when its token was refused. Times are taken from the answer's
own clock.
A window's sum is bold when, at the pool's use-weighted rate, what remains in its
accounts runs out before any of them resets that window. An account held for a
refused token counts as none, and its reset with it. One held
at its limit offers nothing until its hold ends, and its reset frees nothing
before then; when the hold's end is only the gateway's stand-in, it offers
nothing and has no reset. Any other account with no reading counts as unused,
as it may not be when the gateway has just restarted or the account is also
used elsewhere. Fable counts every account, even one without access to it. A
reading that the gateway gave no reset counts its remainder but is no reset, and
ends an hour after it was taken, so that account's use looks older than it is.
With no reset known, the horizon is the window's length.
`pool unusable` replaces the segments when the gateway has no usable pool. When
the fetch fails or the answer is not exactly one object of the expected shape,
including any account name outside the lower-case letters, digits and hyphens
that `cog` allows, the session's own five-hour and week segments stay, followed
by `pool ??`. A gateway that does not serve the path forwards the request
upstream, and an older one leaves out `estimated` and `holdEstimated`, which say
whether a time is only the gateway's stand-in, so the status line shows
`pool ??` until `./install.sh` of `cog` has run again. `cog` relies on that
path, on the shape of the answer and on the proxy URL's shape.

# Testing on Linux

`make test-linux` needs Docker. It copies the checkout into a temporary
directory outside the repository with `tools/stage_tree.sh`, which includes
files that are not yet committed and scans them with gitleaks. It then builds
`tools/linux-test.Dockerfile` for the machine's own architecture with that
directory as the context, which runs `./provision.sh` just as on a Linux box,
and finally runs `bun install --frozen-lockfile` and `make test lint` in the
image as an unprivileged user. The image also has the cf that
`tools/cf-version` pins, as CI does, and any skipped test fails the run. It
fails if any step fails.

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
