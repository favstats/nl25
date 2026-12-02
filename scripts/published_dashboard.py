"""Verify retained pages on a coverage hold, or record a successful render."""
import csv
import hashlib
import json
import re
import sys
from datetime import date
from pathlib import Path

PAGES = ("index", "targeting", "demographics", "location", "detailed")
MANIFEST = Path("docs/targeting-publication.json")
ARCHIVE_INDEX = "4309a698a05cdf752cb08d485305698efc1c146b296a40a946d8f96d1f38b295"

def record(end):
    if date.fromisoformat(end) > date.today():
        raise ValueError("Invalid publication date")
    files = {}
    for name in PAGES:
        file = Path("docs") / (name + ".html")
        if file.stat().st_size == 0:
            raise ValueError(f"Empty published page: {file}")
        files[file.name] = hashlib.sha256(file.read_bytes()).hexdigest()
    return {"period_end": end, "pages": files}


def label_existing_archive():
    # The 6 October 2025 HTML contains valid charts and duplicates the Meta
    # table under Google. Preserve every chart payload and correct the outer
    # labels once. The caller verifies the exact input files before this runs.
    notice = ('\n<aside role="note" class="alert alert-info"><strong>Dutch election archive.</strong> '
              'The charts show the 2025 reporting windows ending 3 October. '
              'A complete update for the more recent windows is unavailable.</aside>')
    for name in PAGES:
        path = Path("docs") / (name + ".html")
        page = path.read_bytes().decode("utf-8")
        if name == "index":
            start = page.index('<div id="tabset-3-2" class="tab-pane" role="tabpanel"')
            start = page.index(">", start) + 1
            depth = 1
            for tag in re.finditer(r"<(/?)div\b[^>]*>", page[start:]):
                depth += -1 if tag.group(1) else 1
                if depth == 0:
                    page = (page[:start] + "\n<p>Verified Google ad spending is unavailable for "
                            "this Dutch reporting period. The Meta tab contains the Facebook "
                            "and Instagram figures.</p>\n" + page[start + tag.start():])
                    break
            if depth or "advertisements on Google" in page:
                raise ValueError("Unexpected archived spending page")
        page = page.replace("according to the latest data", "for the reporting dates shown")
        page, count = re.subn(r"<main\b[^>]*>", lambda m: m.group() + notice, page)
        if count != 1 or "3 Oct 2025" not in page:
            raise ValueError("Unexpected archived chart page")
        path.write_bytes(page.encode("utf-8"))


def main(state):
    if state == "refreshed":
        with Path("dates.csv").open(newline="") as src:
            dates = list(csv.DictReader(src))
        if len(dates) != 1:
            raise ValueError("Missing or ambiguous reporting period")
        end = dates[0]["fin"]
    elif state == "held":
        saved = json.loads(MANIFEST.read_text())
        end = saved["period_end"]
        if record(end) != saved:
            raise ValueError("Previous Dutch publication cannot be verified")
        if end == "2025-10-03" and saved["pages"]["index.html"] == ARCHIVE_INDEX:
            label_existing_archive()
        print(f"Coverage hold. Preserved the verified Dutch report ending {end}.")
    else:
        raise ValueError("Unknown dashboard result")
    MANIFEST.write_text(json.dumps(record(end), indent=2) + "\n")


if __name__ == "__main__":
    main(sys.argv[1])
