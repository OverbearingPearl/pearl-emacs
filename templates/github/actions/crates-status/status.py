#!/usr/bin/env python3
"""Ask crates.io which of this workspace's crates are published.

Not published is a state, not an error: the registry answers 404 and the
probe stays green. A failed request is an error, because a broken probe
must not look like an unpublished crate.
"""

from __future__ import annotations

import datetime as dt
import json
import os
import pathlib
import re
import time
import tomllib
import urllib.error
import urllib.parse
import urllib.request

BASE = "https://crates.io/api/v1/crates"
UA = "ci-rust-status/1.0 (github-actions)"
OUTPUT = pathlib.Path(os.environ.get("GITHUB_OUTPUT", os.devnull))
_last_request = 0.0


def emit(name: str, value: object) -> None:
    """Write one output; the delimiter cannot occur in a crate name."""
    text = str(value)
    with OUTPUT.open("a", encoding="utf-8") as stream:
        if "\n" in text:
            stream.write(
                f"{name}<<CRATES_STATUS_EOF\n{text}\nCRATES_STATUS_EOF\n"
            )
        else:
            stream.write(f"{name}={text}\n")


def get(url: str) -> dict | None:
    """Fetch one JSON document, throttled for the anonymous API's limit."""
    global _last_request
    wait = 0.25 - (time.monotonic() - _last_request)
    if wait > 0:
        time.sleep(wait)
    _last_request = time.monotonic()
    request = urllib.request.Request(
        url,
        headers={"User-Agent": UA, "Accept": "application/json"},
    )
    try:
        with urllib.request.urlopen(request, timeout=30) as response:
            return json.load(response)
    except urllib.error.HTTPError as exc:
        if exc.code == 404:
            return None
        raise SystemExit(f"crates.io returned HTTP {exc.code} for {url}") from exc
    except urllib.error.URLError as exc:
        raise SystemExit(f"could not reach crates.io: {exc.reason}") from exc


def crate_names() -> list[str]:
    """Take the explicit list, then main-crate, then every workspace member."""
    explicit = os.environ.get("CRATES", "").strip()
    if explicit:
        return list(dict.fromkeys(re.split(r"[,\s]+", explicit)))

    main = os.environ.get("CI_MAIN_CRATE", "").strip()
    if main:
        return [main]

    manifest = pathlib.Path("Cargo.toml")
    if not manifest.is_file():
        return []
    with manifest.open("rb") as stream:
        doc = tomllib.load(stream)

    found: list[str] = []
    root_package = doc.get("package", {}).get("name")
    if root_package:
        found.append(root_package)
    for pattern in doc.get("workspace", {}).get("members", []):
        for path in sorted(pathlib.Path(".").glob(pattern)):
            member = path / "Cargo.toml"
            if not member.is_file():
                continue
            with member.open("rb") as stream:
                name = tomllib.load(stream).get("package", {}).get("name")
            if name and name not in found:
                found.append(name)
    return found


def probe(name: str) -> dict:
    """Resolve one crate name to a published-or-not row."""
    data = get(f"{BASE}/{urllib.parse.quote(name, safe='')}")
    if data is None:
        return {"name": name, "published": False, "version": "", "recent": 0,
                "all_time": 0}
    crate = data.get("crate")
    if not isinstance(crate, dict):
        raise SystemExit(f"crates.io returned no crate record for {name}")
    return {
        "name": name,
        "published": True,
        "version": str(crate.get("max_version") or ""),
        "recent": int(crate.get("recent_downloads") or 0),
        "all_time": int(crate.get("downloads") or 0),
    }


def page_of(name: str) -> str:
    """The human-facing registry page for one crate."""
    return f"https://crates.io/crates/{urllib.parse.quote(name, safe='')}"


def plural(count: int, noun: str) -> str:
    """Read naturally in the one-line report."""
    return f"{count} {noun}" if count == 1 else f"{count} {noun}s"


def main() -> None:
    names = crate_names()
    main_crate = os.environ.get("CI_MAIN_CRATE", "").strip()
    repo = os.environ.get("GITHUB_REPOSITORY", "this repository")
    server = os.environ.get("GITHUB_SERVER_URL", "https://github.com")
    run = f"{server}/{repo}/actions/runs/{os.environ.get('GITHUB_RUN_ID', '')}"
    stamp = dt.datetime.now(dt.timezone.utc).strftime("%Y-%m-%d %H:%M UTC")

    rows = [probe(name) for name in names]
    published = [row for row in rows if row["published"]]
    unpublished = [row["name"] for row in rows if not row["published"]]
    focus = next(
        (row for row in published if row["name"] == main_crate),
        published[0] if published else None,
    )

    if not names:
        report = "the workspace names no crates to ask crates.io about"
    elif not published:
        report = f"none of {plural(len(names), 'crate')} is published"
    elif len(published) == len(names):
        verb = "is" if len(names) == 1 else "are"
        report = f"all {plural(len(names), 'crate')} {verb} published"
    else:
        report = f"{len(published)} of {plural(len(names), 'crate')} published"
    if focus is not None:
        report += f"; {focus['name']} {focus['version']}"

    text = [f"crates.io status for {repo}", ""]
    if published:
        text.append("published:")
        for row in published:
            text.append(
                f"  {row['name']} {row['version']}: "
                f"{row['recent']:,} in 90 days, {row['all_time']:,} all time"
            )
            text.append(f"    {page_of(row['name'])}")
    else:
        text.append("published: none")
    if unpublished:
        text += ["", "not published:"]
        text += [f"  {name}" for name in unpublished]
    text += ["", f"Retrieved {stamp}.", f"Run: {run}"]

    emit("crates", ",".join(names))
    emit("main", main_crate)
    emit("focus", focus["name"] if focus else "")
    emit("exists", "true" if published else "false")
    emit("all_published", "true" if names and not unpublished else "false")
    emit("published", ",".join(row["name"] for row in published))
    emit("unpublished", ",".join(unpublished))
    emit("published_count", len(published))
    emit("unpublished_count", len(unpublished))
    emit("page", page_of(focus["name"]) if focus else "")
    emit("version", focus["version"] if focus else "")
    emit("recent", focus["recent"] if focus else "")
    emit("all_time", focus["all_time"] if focus else "")
    emit("report", report)
    emit("time", stamp)
    emit("text", "\n".join(text))
    print(f"crates-status: {report}")


if __name__ == "__main__":
    main()
