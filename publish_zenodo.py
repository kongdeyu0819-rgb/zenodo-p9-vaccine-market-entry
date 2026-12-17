"""Publish the P9 replication package to Zenodo and print the resulting DOI.

Credential policy (mandatory):
  - The Zenodo token is read ONLY from the environment variable ZENODO_TOKEN.
  - It is never written to disk, never printed, never embedded in the deposit
    metadata, README, manifest or any uploaded file.
  - If ZENODO_TOKEN is absent, the script exits with an error before any request.

Usage:
  ZENODO_TOKEN=<zenodo personal access token> python publish_zenodo.py [--sandbox]

Requires: pip install requests
"""

import os
import sys
import json
import hashlib

try:
    import requests
except ImportError:
    sys.exit("ERROR: 'requests' is required (pip install requests).")

HERE = os.path.dirname(os.path.abspath(__file__))
SANDBOX = "--sandbox" in sys.argv
API = "https://sandbox.zenodo.org/api" if SANDBOX else "https://zenodo.org/api"

TOKEN = os.environ.get("ZENODO_TOKEN", "").strip()
if not TOKEN:
    sys.exit("ERROR: ZENODO_TOKEN environment variable is not set. "
             "Create a Zenodo personal access token with deposit:write and "
             "deposit:actions scopes at https://zenodo.org/account/settings/applications/tokens/new/")

HEADERS = {"Authorization": "Bearer " + TOKEN}

# --- Deposit metadata (English only; no credentials, no internal codes) -------
METADATA = {
    "metadata": {
        "title": ("Replication package for: Entry of Chinese vaccine manufacturers and "
                  "procurement prices - a staggered event study using WHO market "
                  "information, 2005-2025"),
        "upload_type": "dataset",
        "description": (
            "Analysis scripts (R and Python) and all derived results files supporting "
            "the event-study estimates reported in the manuscript submitted to Vaccine. "
            "The WHO MI4A purchase dataset is a restricted third-party source and is NOT "
            "redistributed here; README.txt describes how eligible users obtain it and "
            "re-run every script. MANIFEST.txt lists SHA-256 checksums for all files."
        ),
        "creators": [
            {"name": "Kong, Deyu", "orcid": "0009-0002-3621-5719"},
            {"name": "Huang, Minghao", "orcid": "0000-0001-9129-1744"},
            {"name": "Dong, Jige", "orcid": "0009-0006-5606-8305"},
        ],
        "keywords": [
            "vaccine procurement", "WHO MI4A", "event study", "staggered adoption",
            "China vaccine manufacturers", "replication",
        ],
        "license": "cc-by-4.0",
    }
}


def check(resp):
    if not resp.ok:
        sys.exit("ERROR %s from Zenodo: %s" % (resp.status_code, resp.text[:400]))


def main():
    # 1) create deposit
    r = requests.post(API + "/deposit/depositions", json=METADATA,
                      headers=dict(HEADERS, **{"Content-Type": "application/json"}),
                      timeout=60)
    check(r)
    dep = r.json()
    dep_id = dep["id"]
    bucket = dep["links"]["bucket"]
    print("Created deposit id:", dep_id)

    # 2) upload every file (README, MANIFEST, scripts/, results/)
    files = []
    for root, _dirs, names in os.walk(HERE):
        for n in sorted(names):
            if n == os.path.basename(__file__):
                continue
            full = os.path.join(root, n)
            rel = os.path.relpath(full, HERE).replace("\\", "/")
            files.append((rel, full))
    for rel, full in files:
        with open(full, "rb") as fh:
            rr = requests.put(bucket + "/" + rel, data=fh,
                              headers=HEADERS, timeout=120)
        check(rr)
        print("  uploaded:", rel, "(%d bytes)" % os.path.getsize(full))

    # 3) publish (DOI becomes fixed and permanent)
    r = requests.post(API + "/deposit/depositions/%d/actions/publish" % dep_id,
                      headers=HEADERS, timeout=60)
    check(r)
    published = r.json()
    doi = published.get("doi", "")
    rec = published.get("links", {}).get("record_html", "")
    print("\nPUBLISHED")
    print("DOI:", doi)
    print("Record:", rec)
    # machine-readable summary for the report (no credential)
    summary = {"deposit_id": dep_id, "doi": doi, "record": rec,
               "sandbox": SANDBOX, "files_uploaded": [f[0] for f in files],
               "sha256_manifest": hashlib.sha256(
                   open(os.path.join(HERE, "MANIFEST.txt"), "rb").read()).hexdigest()}
    out = os.path.join(HERE, "publish_result.json")
    with open(out, "w", encoding="utf-8") as fh:
        json.dump(summary, fh, indent=2)
    print("Summary written:", out)


if __name__ == "__main__":
    main()
