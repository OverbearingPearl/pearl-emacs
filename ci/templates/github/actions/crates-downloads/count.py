#!/usr/bin/env python3
"""Ask crates.io for this workspace's weekly download counts.

A crate that is not published is a state, not an error: the registry answers
404 and the workflow stays green with nothing to mail. A failed request is
an error, because a broken probe must not look like an unpublished crate.
"""

from __future__ import annotations

import datetime as dt
import html
import json
import os
import pathlib
import re
import time
import tomllib
import urllib.error
import urllib.parse
import urllib.request
from collections import defaultdict

BASE = "https://crates.io/api/v1/crates"
UA = "ci-rust-downloads/1.0 (github-actions)"
WINDOW = 7
OUTPUT = pathlib.Path(os.environ.get("GITHUB_OUTPUT", os.devnull))
_last_request = 0.0


def emit(name: str, value: object) -> None:
    """Write one output; the delimiter cannot occur in a crate name."""
    text = str(value)
    with OUTPUT.open("a", encoding="utf-8") as stream:
        if "\n" in text:
            stream.write(
                f"{name}<<CRATES_DOWNLOADS_EOF\n{text}\nCRATES_DOWNLOADS_EOF\n"
            )
        else:
            stream.write(f"{name}={text}\n")


def get(url: str) -> dict | None:
    """Fetch one JSON document, throttled for the anonymous API's rate limit."""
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


def daily_counts(name: str) -> dict[str, int]:
    """Sum version counts and extra counts by day, keeping the last WINDOW."""
    data = get(f"{BASE}/{urllib.parse.quote(name)}/downloads")
    if data is None:
        return {}
    by_day: dict[str, int] = defaultdict(int)
    for row in data.get("version_downloads", []):
        by_day[row["date"]] += int(row["downloads"])
    # crates.io keeps downloads of versions it no longer lists here. Without
    # them the weekly sum disagrees with the registry's own recent_downloads.
    for row in data.get("meta", {}).get("extra_downloads", []):
        by_day[row["date"]] += int(row["downloads"])
    days = sorted(by_day)[-WINDOW:]
    return {day: by_day[day] for day in days}


def main() -> None:
    names = crate_names()
    if not names:
        emit("published", "false")
        emit("total", "0")
        emit("window", "")
        emit("subject", "")
        emit("report", "no crates named by the workspace")
        emit("text", "The workspace names no crates to ask crates.io about.")
        emit("html", "")
        print("downloads: the workspace names no crates")
        return

    rows: list[dict] = []
    unpublished: list[str] = []
    first_days: list[str] = []
    last_days: list[str] = []

    for name in names:
        crate = get(f"{BASE}/{urllib.parse.quote(name)}")
        if crate is None:
            unpublished.append(name)
            continue
        details = crate["crate"]
        counts = daily_counts(name)
        days = sorted(counts)
        if days:
            first_days.append(days[0])
            last_days.append(days[-1])
        rows.append(
            {
                "name": name,
                "week": sum(counts.values()),
                "days": len(days),
                "recent": int(details.get("recent_downloads") or 0),
                "all_time": int(details.get("downloads") or 0),
                "version": details.get("max_version", ""),
                "page": f"https://crates.io/crates/{urllib.parse.quote(name)}",
            }
        )

    total = sum(row["week"] for row in rows)
    window = f"{min(first_days)} to {max(last_days)}" if first_days else "no data"
    repo = os.environ.get("GITHUB_REPOSITORY", "this repository")
    repo_name = repo.split("/")[-1]
    stamp = dt.datetime.now(dt.timezone.utc).strftime("%Y-%m-%d %H:%M UTC")
    server = os.environ.get("GITHUB_SERVER_URL", "https://github.com")
    run = f"{server}/{repo}/actions/runs/{os.environ.get('GITHUB_RUN_ID', '')}"

    if total:
        summary = f"{total:,} downloads across {len(rows)} published crates"
    elif rows:
        summary = f"no downloads recorded across {len(rows)} published crates"
    else:
        summary = "no crate in this workspace is published on crates.io"
    subject = f"[crates.io] {repo_name}: {summary} in {WINDOW} days"

    text = [
        f"crates.io downloads for {repo}",
        f"window: {window} (last {WINDOW} days reported)",
        "",
    ]
    for row in rows:
        text.append(
            f"{row['name']} {row['version']}: "
            f"{row['week']:,} in {row['days']} days, "
            f"{row['recent']:,} in 90 days, {row['all_time']:,} all time"
        )
        text.append(f"  {row['page']}")
    if unpublished:
        text += ["", "not published (nothing claimed for these):"]
        text += [f"  {name}" for name in unpublished]
    text += ["", f"Retrieved {stamp}.", f"Run: {run}"]

    body_rows = "".join(
        "<tr>"
        f"<td style='padding:8px 10px;border-bottom:1px solid #eef0f2;'>"
        f"<a href='{html.escape(row['page'], quote=True)}'>"
        f"{html.escape(row['name'])}</a> "
        f"<span style='color:#8a9099;'>{html.escape(row['version'])}</span></td>"
        f"<td style='padding:8px 10px;border-bottom:1px solid #eef0f2;"
        f"text-align:right;font-weight:600;'>{row['week']:,}</td>"
        f"<td style='padding:8px 10px;border-bottom:1px solid #eef0f2;"
        f"text-align:right;'>{row['recent']:,}</td>"
        f"<td style='padding:8px 10px;border-bottom:1px solid #eef0f2;"
        f"text-align:right;'>{row['all_time']:,}</td>"
        "</tr>"
        for row in rows
    )
    unpublished_html = ""
    if unpublished:
        names_html = ", ".join(html.escape(name) for name in unpublished)
        unpublished_html = (
            "<p style='color:#777;font-size:13px;'>Not published, so not "
            f"counted: {names_html}.</p>"
        )
    page = html.escape(f"{server}/{repo}")
    page_link = html.escape(f"{server}/{repo}", quote=True)
    run_link = html.escape(run, quote=True)
    html_doc = (
        "<div style='margin:0;padding:24px 12px;background:#f5f6f8;"
        "font-family:-apple-system,BlinkMacSystemFont,'Segoe UI',Roboto,"
        "Helvetica,Arial,sans-serif;'>"
        "<div style='max-width:600px;margin:0 auto;background:#ffffff;"
        "border:1px solid #e3e5e8;border-radius:10px;overflow:hidden;'>"
        "<div style='padding:20px 24px;background:#1976d2;'>"
        "<div style='font-size:20px;font-weight:600;color:#ffffff;'>"
        "crates.io downloads</div>"
        f"<div style='font-size:13px;color:#c8e1fa;margin-top:4px;'>"
        f"<a href='{page_link}' style='color:#ffffff;'>{page}</a></div>"
        "</div>"
        "<div style='padding:24px;'>"
        f"<p style='color:#333;font-size:15px;'>{html.escape(summary)}. "
        f"Window: {html.escape(window)}.</p>"
        "<table style='width:100%;border-collapse:collapse;font-size:14px;'>"
        "<thead><tr style='color:#777;text-align:left;'>"
        "<th style='padding:8px 10px;'>crate</th>"
        "<th style='padding:8px 10px;text-align:right;'>7 days</th>"
        "<th style='padding:8px 10px;text-align:right;'>90 days</th>"
        "<th style='padding:8px 10px;text-align:right;'>all time</th>"
        "</tr></thead>"
        f"<tbody>{body_rows}</tbody></table>"
        f"{unpublished_html}"
        "</div>"
        "<div style='padding:14px 24px;background:#fafbfc;border-top:1px "
        f"solid #eef0f2;font-size:12px;color:#8a9099;'>Retrieved {stamp}. "
        f"<a href='{run_link}'>Run</a>.</div>"
        "</div></div>"
    )

    emit("published", "true" if rows else "false")
    emit("total", total)
    emit("window", window)
    emit("subject", subject)
    emit("report", summary)
    emit("text", "\n".join(text))
    emit("html", html_doc)
    print(f"downloads: {summary}; {window}")


if __name__ == "__main__":
    main()
