"""Download raw nflverse Parquet files into the local data folder, only when they changed.

Usage:  python pipeline/fetch.py [--data ~/sports-data] [--first 1999]

nflverse republishes its files as GitHub release assets, each with an `updated_at`
time. We remember the time of every file we have (raw/nfl/manifest.json) and
download a file only when it's new or nflverse updated it. Past seasons almost
never change, so a normal run downloads only the current season's files, and only
on mornings after games. The big players file is refreshed at most once a week.

Exit codes (same convention as the ratings job): 0 = downloaded something,
3 = nothing changed.
"""
import argparse
import datetime as dt
import json
import os
import re
import sys
import time
import urllib.request

API = "https://api.github.com/repos/nflverse/nflverse-data/releases/tags/{}"

# release tag -> regex of asset names to keep ({season} is captured)
WANTED = {
    "pbp": r"play_by_play_(?P<season>\d{4})\.parquet",
    "schedules": r"games\.parquet",
    "teams": r"teams_colors_logos\.parquet",
    "players": r"players\.parquet",
    "stats_team": r"stats_team_week_(?P<season>\d{4})\.parquet",
    "stats_player": r"stats_player_week_(?P<season>\d{4})\.parquet",
    "injuries": r"injuries_(?P<season>\d{4})\.parquet",
    "weekly_rosters": r"roster_weekly_(?P<season>\d{4})\.parquet",
    "snap_counts": r"snap_counts_new_(?P<season>\d{4})\.parquet",  # the "new" files carry gsis_id
}
# Files nflverse refreshes daily for small changes (rosters): take at most one update a week.
WEEKLY = {"players/players.parquet"}
WEEK = dt.timedelta(days=7)


def list_assets(tag):
    req = urllib.request.Request(API.format(tag), headers={"Accept": "application/vnd.github+json",
                                                          "User-Agent": "sports-data-pipeline"})
    with urllib.request.urlopen(req, timeout=60) as r:
        return json.load(r)["assets"]


def parse_time(s):
    return dt.datetime.fromisoformat(s.replace("Z", "+00:00"))


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--data", default=os.environ.get("SPORTS_DATA", os.path.expanduser("~/sports-data")))
    ap.add_argument("--first", type=int, default=1999)
    args = ap.parse_args()

    root = os.path.join(args.data, "raw", "nfl")
    os.makedirs(root, exist_ok=True)
    manifest_path = os.path.join(root, "manifest.json")
    manifest = json.load(open(manifest_path)) if os.path.exists(manifest_path) else {}

    total, changed = 0, []
    for tag, pattern in WANTED.items():
        out_dir = os.path.join(root, tag)
        os.makedirs(out_dir, exist_ok=True)
        for a in list_assets(tag):
            m = re.fullmatch(pattern, a["name"])
            if not m:
                continue
            season = int(m.group("season")) if "season" in m.groupdict() else None
            if season is not None and season < args.first:
                continue
            key = f"{tag}/{a['name']}"
            path = os.path.join(out_dir, a["name"])
            have = os.path.exists(path)
            known = manifest.get(key)
            if have and known is None and os.path.getsize(path) == a["size"]:
                manifest[key] = a["updated_at"]  # downloaded before the manifest existed: trust it
                continue
            if have and known == a["updated_at"]:
                continue
            if have and known and key in WEEKLY and parse_time(a["updated_at"]) - parse_time(known) < WEEK:
                continue
            t = time.time()
            urllib.request.urlretrieve(a["browser_download_url"], path + ".part")
            os.replace(path + ".part", path)
            manifest[key] = a["updated_at"]
            total += a["size"]
            changed.append(key)
            print(f"{tag:13} {a['name']:40} {a['size'] / 1e6:7.1f} MB  {time.time() - t:4.1f}s  (updated {a['updated_at']})")

    with open(manifest_path + ".tmp", "w") as f:
        json.dump(manifest, f, indent=1, sort_keys=True)
    os.replace(manifest_path + ".tmp", manifest_path)
    print(f"downloaded {len(changed)} file(s), {total / 1e6:.1f} MB")
    return 0 if changed else 3


if __name__ == "__main__":
    sys.exit(main())
