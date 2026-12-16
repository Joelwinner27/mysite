"""Download raw nflverse Parquet files into the local data folder.

Usage:  python pipeline/fetch.py [--data C:/Users/winne/sports-data] [--first 1999] [--refresh-current]

Past seasons are downloaded once and kept. The current season (and the
small all-seasons files) are re-downloaded when --refresh-current is given.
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
}


def current_season(today=None):
    today = today or dt.date.today()
    # NFL seasons start in September; Jan-Aug belongs to the previous season.
    return today.year if today.month >= 9 else today.year - 1


def list_assets(tag):
    req = urllib.request.Request(API.format(tag), headers={"Accept": "application/vnd.github+json"})
    with urllib.request.urlopen(req, timeout=60) as r:
        return json.load(r)["assets"]


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--data", default=os.environ.get("SPORTS_DATA", "C:/Users/winne/sports-data"))
    ap.add_argument("--first", type=int, default=1999)
    ap.add_argument("--refresh-current", action="store_true")
    args = ap.parse_args()

    season_now = current_season()
    total = 0
    for tag, pattern in WANTED.items():
        out_dir = os.path.join(args.data, "raw", "nfl", tag)
        os.makedirs(out_dir, exist_ok=True)
        for a in list_assets(tag):
            m = re.fullmatch(pattern, a["name"])
            if not m:
                continue
            season = int(m.group("season")) if "season" in m.groupdict() else None
            if season is not None and season < args.first:
                continue
            path = os.path.join(out_dir, a["name"])
            fresh = season is None or season == season_now
            if os.path.exists(path) and os.path.getsize(path) == a["size"] and not (fresh and args.refresh_current):
                continue
            t = time.time()
            urllib.request.urlretrieve(a["browser_download_url"], path + ".part")
            os.replace(path + ".part", path)
            total += a["size"]
            print(f"{tag:13} {a['name']:40} {a['size'] / 1e6:7.1f} MB  {time.time() - t:4.1f}s")
    print(f"downloaded {total / 1e6:.1f} MB")


if __name__ == "__main__":
    sys.exit(main())
