#!/usr/bin/env bun

// Copyright © 2026 Michael Shields
//
// Licensed under the Apache License, Version 2.0 (the "License");
// you may not use this file except in compliance with the License.
// You may obtain a copy of the License at
//
//     http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing, software
// distributed under the License is distributed on an "AS IS" BASIS,
// WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
// See the License for the specific language governing permissions and
// limitations under the License.

// herdr-theme - Print the Herdr theme for the colors in the Ghostty config
//
// The Ghostty config's colors are Display P3. Herdr draws every color as sRGB,
// so each one is converted to sRGB and, where it lies outside sRGB, mapped
// into it by CSS Color 4 gamut mapping, which keeps its OKLCH lightness and
// hue and reduces its chroma.

import { readFileSync } from "node:fs";
import Color from "colorjs.io";

const GHOSTTY_CONFIG = new URL(
  "../home/dot_config/ghostty/config",
  import.meta.url,
);

function fail(message: string): never {
  console.error(`herdr-theme: ${message}`);
  process.exit(1);
}

const settings = new Map<string, string>();
const palette = new Map<number, string>();
for (const line of readFileSync(GHOSTTY_CONFIG, "utf8").split("\n")) {
  const match = /^([a-z-]+) = (.*)$/.exec(line);
  if (!match?.[1] || match[2] === undefined) {
    continue;
  }
  const [, name, value] = match;
  if (name === "palette") {
    const entry = /^(\d+)=#?([0-9a-f]{6})$/.exec(value);
    if (!entry?.[1] || !entry[2]) {
      fail(`unparsed palette entry: ${value}`);
    }
    palette.set(Number(entry[1]), entry[2]);
  } else {
    settings.set(name, value);
  }
}

if (settings.get("window-colorspace") !== "display-p3") {
  fail("the Ghostty config does not set window-colorspace = display-p3");
}

function srgb(hex: string): string {
  const match = /^#?([0-9a-f]{2})([0-9a-f]{2})([0-9a-f]{2})$/.exec(hex);
  if (!match?.[1] || !match[2] || !match[3]) {
    fail(`not a #rrggbb color: ${hex}`);
  }
  const [red, green, blue] = [match[1], match[2], match[3]].map(
    (component) => Number.parseInt(component, 16) / 255,
  ) as [number, number, number];
  return new Color("p3", [red, green, blue])
    .to("srgb")
    .toGamut({ method: "css" })
    .toString({ format: "hex", collapse: false });
}

function setting(name: string): string {
  const value = settings.get(name);
  if (value === undefined) {
    fail(`the Ghostty config does not set ${name}`);
  }
  return srgb(value);
}

const ansi = Array.from({ length: 16 }, (_, index) => {
  const value = palette.get(index);
  if (value === undefined) {
    fail(`the Ghostty config does not set palette ${String(index)}`);
  }
  return srgb(value);
});

const theme = {
  background: setting("background"),
  foreground: setting("foreground"),
  selection: setting("selection-background"),
  cursor: setting("cursor-color"),
  ansi,
};
process.stdout.write(`${JSON.stringify(theme, undefined, 2)}\n`);
