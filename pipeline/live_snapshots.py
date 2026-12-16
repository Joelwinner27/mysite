"""Recover every set of ratings the site published, from the repo's git history.

Usage:  python pipeline/live_snapshots.py

The Pi commits src/data/ratings/nfl.json every morning, so git history is a complete
record of what visitors saw. For each week we keep the FIRST published version: it
comes right after the week's last game, before any of next week's games are final,
so it's a clean "ratings after week N" that the rebuild can match exactly.
Later versions in the same week also include the new week's early games.

Writes LIVE/nfl/<season>-<stype>-<week>.json. Exit 0 if a week is new since the
last run, 3 if not (same convention as fetch.py).
"""
import json
import os
import subprocess
import sys

from common import HERE, LIVE

FILE = "src/data/ratings/nfl.json"


def git(*args):
    return subprocess.run(["git", *args], cwd=os.path.join(HERE, ".."), capture_output=True,
                          text=True, encoding="utf-8", check=True).stdout


def main():
    out = os.path.join(LIVE, "nfl")
    os.makedirs(out, exist_ok=True)
    before = set(os.listdir(out))
    first = {}
    for sha in git("log", "--reverse", "--format=%H", "--", FILE).split():
        try:
            d = json.loads(git("show", f"{sha}:{FILE}"))
        except (subprocess.CalledProcessError, ValueError):
            continue  # deleted or unreadable in that commit
        t = d["through"]
        first.setdefault(f"{d['season']}-{t['stype']}-{t['week']}.json", d)
    for name, d in first.items():
        with open(os.path.join(out, name), "w", encoding="utf-8") as f:
            json.dump(d, f)
    new = sorted(set(first) - before)
    print(f"live snapshots: {len(first)} published week(s) in git history" + (f", new: {', '.join(new)}" if new else ""))
    return 0 if new else 3


if __name__ == "__main__":
    sys.exit(main())
