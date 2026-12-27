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

macOS font smoothing thickens strokes, more for lighter text colors: black text
at this font and size gets about 19% more ink. iTerm2 turns it off on Retina
displays and Ghostty turns it off by default. Herdr and Emacs leave it on and
have no setting that turns it off, so `provision/macos.sh` sets
`AppleFontSmoothing` to 0 for all apps, which also makes the text in Chrome and
in native apps lighter. An app that is already running needs a restart to pick
it up.

Herdr and Ghostty center this font's 14.4-pixel advance in the 14-pixel cell,
which moves glyphs 0.2 pixels left of where iTerm2 draws them; Herdr rounds that
to a quarter of a pixel.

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
in [Dotfile preview and apply](../README.md#dotfile-preview-and-apply).
