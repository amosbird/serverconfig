"""Pure-data scratchpad declarations loaded from scratchpads.toml."""

import copy
import math
from pathlib import Path
import tomllib

from libqtile.config import DropDown, Match, MatchAny


_MAX_SOURCE_BYTES = 64 * 1024
_MAX_DROPDOWNS = 64
_MAX_MATCHES = 16
_MAX_TEXT = 4096

_DEFAULTS = {
    "x": 0.1, "y": 0.0, "width": 0.8, "height": 0.35, "opacity": 0.9,
    "on_focus_lost_hide": True, "warp_pointer": True,
}
_MATCH_FIELDS = {"title", "wm_class", "wm_instance_class", "role", "wm_type"}
_FIELDS = {"name", "command", "match", *_DEFAULTS}


def _text(value, label):
    if (not isinstance(value, str) or not value.strip() or "\0" in value
            or len(value) > _MAX_TEXT):
        raise ValueError(
            f"{label} must be a nonempty string, at most {_MAX_TEXT} characters, no NUL")


def _validate(data):
    if not isinstance(data, dict) or set(data) != {"dropdowns"}:
        raise ValueError("declarations must contain only 'dropdowns'")
    raw_dropdowns = data["dropdowns"]
    if not isinstance(raw_dropdowns, list) or not 1 <= len(raw_dropdowns) <= _MAX_DROPDOWNS:
        raise ValueError(f"dropdowns must contain 1..{_MAX_DROPDOWNS} entries")
    result = []
    names = set()
    for index, raw in enumerate(raw_dropdowns):
        label = f"dropdowns[{index}]"
        if not isinstance(raw, dict):
            raise ValueError(f"{label} must be a table")
        unknown = set(raw) - _FIELDS
        missing = {"name", "command", "match"} - set(raw)
        if unknown or missing:
            raise ValueError(
                f"{label}: unknown fields {sorted(unknown)}, missing {sorted(missing)}")
        item = {**_DEFAULTS, **copy.deepcopy(raw)}
        for field in ("name", "command"):
            _text(item[field], f"{label}.{field}")
        if item["name"] in names:
            raise ValueError(f"duplicate dropdown name: {item['name']}")
        names.add(item["name"])
        for field in ("x", "y", "width", "height", "opacity"):
            value = item[field]
            if (type(value) not in (int, float)
                    or (type(value) is float and not math.isfinite(value))):
                raise ValueError(f"{label}.{field} must be a finite number")
            if not 0 <= value <= 1 or (field in ("width", "height") and value == 0):
                raise ValueError(f"{label}.{field} is outside its allowed range")
        for field in ("on_focus_lost_hide", "warp_pointer"):
            if type(item[field]) is not bool:
                raise ValueError(f"{label}.{field} must be a boolean")
        matches = item["match"]
        if not isinstance(matches, list) or not 1 <= len(matches) <= _MAX_MATCHES:
            raise ValueError(f"{label}.match must contain 1..{_MAX_MATCHES} tables")
        for match in matches:
            if not isinstance(match, dict) or not match or set(match) - _MATCH_FIELDS:
                raise ValueError(f"{label}.match allows only {sorted(_MATCH_FIELDS)}")
            for field, value in match.items():
                _text(value, f"{label}.match.{field}")
        result.append(item)
    return {"dropdowns": result}


def load(path=None):
    """Read and validate scratchpads.toml."""
    path = Path(path) if path is not None else Path(__file__).parent.parent / "scratchpads.toml"
    with path.open("rb") as handle:
        source = handle.read(_MAX_SOURCE_BYTES + 1)
    if len(source) > _MAX_SOURCE_BYTES:
        raise ValueError(f"scratchpad declarations exceed {_MAX_SOURCE_BYTES} bytes")
    return _validate(tomllib.loads(source.decode("utf-8")))


def _match(alternatives):
    matches = [Match(**fields) for fields in alternatives]
    return matches[0] if len(matches) == 1 else MatchAny(*matches)


def build_matches(declarations):
    return {item["name"]: _match(item["match"])
            for item in _validate(declarations)["dropdowns"]}


def build_dropdowns(declarations):
    result = []
    for item in _validate(declarations)["dropdowns"]:
        options = {field: item[field] for field in _DEFAULTS}
        result.append(DropDown(item["name"], item["command"],
                               match=_match(item["match"]), **options))
    return result
