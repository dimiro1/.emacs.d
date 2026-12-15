"""Read the nearest Python tool settings without importing project code."""

import configparser
import sys
import tomllib
from pathlib import Path


def read_toml(path):
    if not path.is_file():
        return {}
    with path.open("rb") as source:
        return tomllib.load(source)


def uses_isort(directory):
    for name in (".isort.cfg", "setup.cfg", "tox.ini"):
        config = configparser.ConfigParser(interpolation=None, strict=False)
        config.read(directory / name, encoding="utf-8")
        if "isort" in config or (name == ".isort.cfg" and "settings" in config):
            return True
    return False


def sorts_with_ruff(ruff):
    lint = ruff.get("lint", ruff)
    selected = lint.get("select", []) + lint.get("extend-select", [])
    ignored = lint.get("ignore", []) + lint.get("extend-ignore", [])
    # Only import sorting (I001), never Ruff's other fixes or required imports.
    rules = {"ALL", "I", "I0", "I00", "I001"}
    return not rules.intersection(ignored) and (
        bool(rules.intersection(selected)) or "isort" in lint
    )


def detect(directory):
    tools = read_toml(directory / "pyproject.toml").get("tool", {})
    ruff = tools.get("ruff")
    for name in (".ruff.toml", "ruff.toml"):
        if (directory / name).is_file():
            ruff = read_toml(directory / name)
            break

    black = "black" in tools
    isort = "isort" in tools or uses_isort(directory)
    if ruff is None and not black and not isort:
        return None

    # A Ruff lint configuration alone says nothing about the formatter.
    format_ruff = "format" in (ruff or {})
    sort_ruff = sorts_with_ruff(ruff or {})
    formatter = "none" if black == format_ruff else ("black" if black else "ruff")
    sorter = "none" if isort == sort_ruff else ("isort" if isort else "ruff")
    return formatter, sorter


for directory in sys.argv[1:]:
    result = detect(Path(directory))
    if result:
        print(*result)
        break
