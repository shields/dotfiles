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

# Whitespace display

Emacs and Vim wrap long lines without inserting newlines. Display markers are
dark blue (`#365773`) on pale blue (`#e8f4ff`), except a no-break space that is
not trailing, which is gray (`#949494`) on the normal background. The font is
CommitMonoShields Nerd Font, which has all four glyphs (see
`commit-mono/README.md`).

| Meaning        | Marker       | Emacs                                        | Vim                                 |
| -------------- | ------------ | -------------------------------------------- | ----------------------------------- |
| Soft wrap      | `⸗` (U+2E17) | End of the screen line                       | Start of the continuation           |
| Tab            | `⇥` (U+21E5) | Preserves tab stops, except a one-column tab | Preserves tab stops                 |
| Trailing space | `␣` (U+2423) | One per space, except at point               | One per space, except at the cursor |
| No-break space | `⍽` (U+237D) | Gray; marker colors if trailing              | Same                                |

With wrapping disabled, both editors mark truncated text with `…`. Ordinary
spaces stay blank.

## Tabs

Tabs stay blank in Go source, `go.mod`, `go.work` and Makefiles, trailing tabs
included, but trailing spaces stay visible there. Elsewhere tabs show as `⇥`.
Emacs recognizes these formats by major mode (`go-ts-mode`, `go-mod-ts-mode`,
`go-work-ts-mode`, and `makefile-mode` with the modes derived from it) and Vim
by filetype (`go`, `gomod`, `gowork`, `make`, `automake`). The editors can
disagree on a file name: `Makefile.common` has blank tabs in Vim but `⇥` in
Emacs.

To add a format that requires tabs, add its mode to `shields/tab-required-modes`
in Emacs or its filetype to `g:shields_tab_required_filetypes` in Vim. To turn
tab markers off for one buffer, set the buffer-local `shields/show-tabs` to nil
in Emacs or `b:shields_show_tabs` to 0 in Vim. In Emacs, set it for a file with
`-*- shields/show-tabs: nil -*-` on its first line; after setting it by hand,
evaluate `(shields/update-whitespace-style)` with `M-:`. A hand-set value lasts
only until the next major mode change, including `M-x normal-mode` and
`M-x revert-buffer`. In Vim, run `:doautocmd BufWinEnter` after setting it.

In Emacs, a `whitespace-style` from `.dir-locals.el` or a file's local variables
replaces this configuration's style for that buffer, tab handling included, and
a `space-mark` in it draws U+00A0 as `¤` instead of `⍽`. The `␣` markers and the
`⍽` on trailing no-break spaces are not part of the style: every style keeps
them except `nil`, which turns them off and leaves every no-break space a gray
`⍽`.

## Trailing and no-break spaces

Both editors draw U+00A0 and U+202F as `⍽`: gray elsewhere, and in the marker
colors in trailing whitespace, which is a run of spaces, tabs and no-break
spaces that ends the line.

Trailing whitespace that ends at the cursor stays unmarked while you type, so a
`␣` does not flash after each word, and its no-break spaces stay gray. The
markers return when the cursor moves away. In Vim this applies when the cursor
is past the end of its line: in Insert and Replace mode, after `$` in Visual
mode, in a prompt buffer, and with `'virtualedit'` past the end. In Normal mode
the cursor rests on the last character, so after `<Esc>` the run is marked. GUI
Vim always marks trailing whitespace.

The editors differ in two ways. Vim draws `␣` only for spaces followed by
nothing but spaces and tabs, so a space before a trailing no-break space is
blank in Vim but `␣` in Emacs; Vim gives that cell the marker colors, so only
the glyph differs. Emacs also keeps `whitespace-mode`'s highlights for a space
before a tab (orange), `tab-width` or more spaces after a tab (yellow), and a
missing final newline (olive), also where tabs are blank; Vim has none of
them.

## Known limits

- In Emacs, a tab one column wide (starting in the last column before a tab
  stop) pushes the text after it a full tab width to the right.
- In Vim, `:map` listings no longer color special keys.
- In Vim, `clearmatches()` removes the marker colors from the window until the
  next `BufWinEnter`, `FileType`, `WinNew` or `'list'` change.
- In Vim, `'cursorcolumn'` and `'colorcolumn'` do not tint marker cells.
- In Vim, very long lines redraw slowly, and from about 22,000 characters of
  alternating spaces and tabs followed by text, a redraw reaches `'redrawtime'`
  and Vim stops coloring that line and the lines below it.
- In Vim, any highlight with standout is invisible in a terminal with colors;
  only the `lss` syntax, the `quiet` and `sorbet` color schemes, and `blue` with
  true color use it.
- In Vim, a terminal without SGR 8 (invisible text) shows the `␣` that should be
  hidden at the cursor; tmux passes SGR 8 on when the outer terminal's terminfo
  has `invis`.
- In Vim, a search match on the line where the cursor ends trailing whitespace
  shows its `␣`.
- In Vim, an edit to a buffer that is not current, such as `setbufline()` from a
  timer, leaves the matches in the windows on it until their cursors move, and
  an edit from a timer or job callback while Vim waits in Insert mode takes
  effect at the next key.

## Terminals with fewer colors

Vim uses true color in iTerm2 and in terminals advertising it through
`COLORTERM`, and otherwise the xterm colors 24 and 195, and 246 for the gray.
Emacs uses the exact colors in true-color terminals and graphical frames, and
the same palette colors in terminals whose xterm palette it knows, such as the
xterm family, rxvt, st, screen and tmux. Other terminals get the nearest of the
colors Emacs registers for them, which for putty-256color, gnome-256color,
vte-256color, mlterm-256color and nsterm-256color are only 8. With 16 colors the
markers are bright blue on bright white and the gray `⍽` is bright black. With 8
colors the markers are blue on white and the `⍽` is cyan.

## Pager

`~/bin/pager` runs less with its normal line wrapping: less 710 has no soft-wrap
marker, tab marker or trailing-space marker. When `-S` truncates lines, it marks
the truncation with `…` in colors 24 and 195 through `--rscroll`. Input is
passed through unchanged, so searching, copying and ANSI formatting work. The
`--PROC-TAB` flag reveals tabs as `^I`. See `man less` and the
[less release notes][less-rscroll].

## Emacs cleanup commands

The markers change display only. `whitespace-cleanup`,
`whitespace-cleanup-region`, `whitespace-report` and `whitespace-report-region`
still trim and count trailing spaces, tabs and U+00A0 (not U+202F), and they
add a missing final newline and rewrite tabs next to spaces: with
`indent-tabs-mode` off, as it is by default here, a tab that follows spaces or
precedes `tab-width` or more spaces becomes spaces. **Do not run them on
tab-separated files.** The
`cleanup`, `auto-cleanup`, `report-on-bogus` and `abort-on-bogus` values of
`whitespace-action` call them and behave the same way. With a `whitespace-style`
from `.dir-locals.el` or a file's local variables, these commands use that style
as given: without `trailing` they neither trim nor count trailing blanks, and
with `nil` they change and report nothing. On save, ws-butler removes trailing
whitespace from the lines that were edited; `whitespace-cleanup` trims the whole
buffer.

## Installing

Run `./provision.sh` to install the configuration and the font (it copies the
font into `~/Library/Fonts/`, so run it again after the font is rebuilt), then
restart Emacs and Vim; new pager processes use the configuration immediately.
Restart iTerm2 if it still has the old font cached.

[less-rscroll]: https://www.greenwoodsoftware.com/less/news.661.html
