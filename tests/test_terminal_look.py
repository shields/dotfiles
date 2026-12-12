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

# pyright: reportMissingTypeStubs=false

import json
import math
import plistlib
import subprocess
from pathlib import Path
from typing import cast

from fontTools.ttLib import TTFont

REPO = Path(__file__).resolve().parents[1]
ITERM2_PREFS = REPO / ".iTerm2/com.googlecode.iterm2.plist"
GHOSTTY_CONFIG = REPO / "home/dot_config/ghostty/config"
HERDR_SETTINGS = REPO / "home/dot_config/herdr-app/settings.json"
HERDR_THEME = REPO / "home/dot_config/herdr-app/themes/shields.json"
REGULAR_FONT = (
    REPO / "home/private_Library/private_Fonts/CommitMonoShieldsNerdFont-Regular.otf"
)

ITERM2_TO_GHOSTTY = {
    "Background Color": "background",
    "Foreground Color": "foreground",
    "Cursor Color": "cursor-color",
    "Cursor Text Color": "cursor-text",
    "Selection Color": "selection-background",
    "Selected Text Color": "selection-foreground",
    **{f"Ansi {index} Color": f"palette {index}" for index in range(16)},
}

# Linear sRGB to linear Display P3, both with a D65 white point.
SRGB_TO_P3 = (
    (0.8224621, 0.1775380, 0.0000000),
    (0.0331941, 0.9668058, 0.0000000),
    (0.0170827, 0.0723974, 0.9105199),
)


def _ghostty_settings() -> dict[str, str]:
    settings: dict[str, str] = {}
    for line in GHOSTTY_CONFIG.read_text().splitlines():
        name, _, value = line.partition(" = ")
        if name == "palette":
            index, _, color = value.partition("=")
            settings[f"palette {index}"] = color.removeprefix("#")
        elif value:
            settings[name] = value
    return settings


def _decode(value: float) -> float:
    if value <= 0.04045:
        return value / 12.92
    return math.pow((value + 0.055) / 1.055, 2.4)


def _encode(value: float) -> float:
    if value <= 0.0031308:
        return value * 12.92
    return 1.055 * math.pow(value, 1 / 2.4) - 0.055


def _display_p3_hex(color: dict[str, float | str]) -> str:
    components = [
        float(color[f"{name} Component"]) for name in ("Red", "Green", "Blue")
    ]
    space = color.get("Color Space")
    assert space in {"P3", "sRGB", None}, color
    p3 = components
    if space == "sRGB":
        linear = [_decode(value) for value in components]
        p3 = [_encode(sum(row[i] * linear[i] for i in range(3))) for row in SRGB_TO_P3]
    elif space is None:
        # iTerm2 reads a color without a color space as calibrated RGB, whose
        # black and white are the same in every color space.
        assert set(components) <= {0.0, 1.0}, color
    return "".join(f"{round(value * 255):02x}" for value in p3)


def test_ghostty_colors_match_the_iterm2_profile() -> None:
    prefs = cast("dict[str, object]", plistlib.loads(ITERM2_PREFS.read_bytes()))
    bookmarks = cast("list[dict[str, object]]", prefs["New Bookmarks"])
    (profile,) = (
        bookmark
        for bookmark in bookmarks
        if bookmark["Guid"] == prefs["Default Bookmark Guid"]
    )
    settings = _ghostty_settings()
    assert settings["window-colorspace"] == "display-p3"
    assert {ghostty: settings[ghostty] for ghostty in ITERM2_TO_GHOSTTY.values()} == {
        ghostty: _display_p3_hex(cast("dict[str, float | str]", profile[iterm2]))
        for iterm2, ghostty in ITERM2_TO_GHOSTTY.items()
    }


def test_herdr_theme_is_generated_from_the_ghostty_config() -> None:
    result = subprocess.run(
        ["bun", "run", "tools/herdr-theme.ts"],
        cwd=REPO,
        capture_output=True,
        text=True,
        timeout=60,
        check=False,
    )
    assert result.returncode == 0, result.stderr
    assert HERDR_THEME.read_text() == result.stdout


def test_herdr_settings_match_ghostty() -> None:
    settings = cast("dict[str, object]", json.loads(HERDR_SETTINGS.read_text()))
    ghostty = _ghostty_settings()
    assert settings["theme"] == HERDR_THEME.stem
    assert settings["font"] == ghostty["font-family"]
    assert settings["font_size"] == int(ghostty["font-size"])
    assert settings["minimum_contrast"] == float(ghostty["minimum-contrast"])
    with TTFont(REGULAR_FONT) as font:
        weight = cast("int", getattr(font["OS/2"], "usWeightClass"))  # noqa: B009
    assert settings["font_weight"] == weight
