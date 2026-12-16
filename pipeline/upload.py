"""Upload the exported files (OUT/web) to the Hugging Face dataset the website reads.

Usage:  python pipeline/upload.py               # upload with a token saved by `hf auth login`
        python pipeline/upload.py --card-only   # only write the dataset's README.md

On GitHub Actions the workflow uses --card-only and then `hf upload`, which signs in
with Hugging Face Trusted Publishers (no stored token). Running it by hand needs HF_REPO
(e.g. "yourname/sports-data") and a token from `hf auth login`; without either it says
so and exits 0. Only files whose contents changed are sent; past seasons upload once.
"""
import datetime as dt
import os
import sys

from common import HERE, OUT

WEB = f"{OUT}/web"

CARD_HEADER = """---
license: cc-by-4.0
pretty_name: Sports database (NFL, 1999 to now)
tags: [sports, nfl, football, duckdb, parquet]
---

Built from [nflverse](https://github.com/nflverse/nflverse-data) data (CC-BY 4.0) by the pipeline in
[Joelwinner27/mysite](https://github.com/Joelwinner27/mysite/tree/main/pipeline), and queried live at joelwinner.org.
`catalog.json` lists every table, its files and columns. Tables split by season sit in
`season=<year>/` folders, so DuckDB skips the seasons a query filters out:

```sql
select passer, avg(epa) from read_parquet(
  'hf://datasets/Joelwin18/sports-data/nfl/plays/*/*.parquet', hive_partitioning = true)
where season >= 2020 and is_pass group by passer
```

"""


def write_card():
    """The dataset's front page: license header + the data dictionary."""
    with open(os.path.join(HERE, "DATA-DICTIONARY.md"), encoding="utf-8") as f:
        card = CARD_HEADER + f.read()
    with open(os.path.join(WEB, "README.md"), "w", encoding="utf-8") as f:
        f.write(card)


def main():
    if "--card-only" in sys.argv:
        write_card()
        print(f"wrote {WEB}/README.md")
        return 0
    repo = os.environ.get("HF_REPO")
    try:
        from huggingface_hub import HfApi, get_token
    except ImportError:
        print("upload skipped: huggingface_hub isn't installed (pip install huggingface_hub)")
        return 0
    if not repo:
        print("upload skipped: HF_REPO isn't set")
        return 0
    if not get_token():
        print("upload skipped: no Hugging Face token on this machine (run `hf auth login`)")
        return 0

    write_card()

    api = HfApi()
    info = api.upload_folder(folder_path=WEB, repo_id=repo, repo_type="dataset",
                             commit_message=f"Data update {dt.date.today().isoformat()}")
    print(f"uploaded to https://huggingface.co/datasets/{repo}  ({info})")
    return 0


if __name__ == "__main__":
    sys.exit(main())
