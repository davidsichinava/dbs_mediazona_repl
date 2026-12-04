"""Upload the repository to a Dataverse dataset as a draft.

Used by .github/workflows/dataverse.yml. Files already in the dataset (same folder
and file name) are skipped, so the script can be run again after a failed run.
With --replace, files already in the dataset are uploaded again as new versions
of those files.

Usage: python dataverse_upload.py SERVER DOI [--replace]
The API token is read from the DATAVERSE_TOKEN environment variable.
"""

import argparse
import json
import os
import sys
import time

import requests

parser = argparse.ArgumentParser()
parser.add_argument("server")
parser.add_argument("doi")
parser.add_argument("--replace", action="store_true")
args = parser.parse_args()

server = args.server.rstrip("/")
headers = {"X-Dataverse-key": os.environ["DATAVERSE_TOKEN"]}
# ruEthnicNamesPublic is the Bessudnov et al. repository; the README points to it on GitHub
skip_dirs = {".git", ".github", "ruEthnicNamesPublic"}


def get_json(url, **kwargs):
    resp = requests.get(url, headers=headers, timeout=120, **kwargs)
    if resp.status_code != 200:
        sys.exit("GET {} failed: {} {}".format(url, resp.status_code, resp.text[:300]))
    return resp.json()["data"]


def wait_for_locks(dataset_id, max_wait=1800):
    # Ingest of tabular files locks the dataset for a while
    waited = 0
    while waited < max_wait:
        locks = get_json("{}/api/datasets/{}/locks".format(server, dataset_id))
        if not locks:
            return
        time.sleep(5)
        waited += 5
    sys.exit("Dataset still locked after {} seconds".format(max_wait))


dataset = get_json(
    "{}/api/datasets/:persistentId/".format(server),
    params={"persistentId": args.doi},
)
dataset_id = dataset["id"]

# Files already in the latest version (the draft, if there is one)
existing = {}
for f in dataset["latestVersion"].get("files", []):
    key = os.path.join(f.get("directoryLabel", ""), f["label"])
    existing[key] = f["dataFile"]["id"]
print("Files already in the dataset:", len(existing))

uploaded, skipped, failed = 0, 0, 0
for root, dirs, files in os.walk("."):
    dirs[:] = sorted(d for d in dirs if d not in skip_dirs)
    folder = os.path.relpath(root, ".")
    folder = "" if folder == "." else folder.replace(os.sep, "/")

    for name in sorted(files):
        key = os.path.join(folder, name)
        # Tabular files get the extension .tab after ingest
        key_tab = os.path.splitext(key)[0] + ".tab"
        file_id = existing.get(key) or existing.get(key_tab)

        if file_id and not args.replace:
            skipped += 1
            continue

        metadata = {
            "directoryLabel": folder,
            "description": "Uploaded from GitHub repository {}".format(
                os.environ.get("GITHUB_REPOSITORY", "")
            ),
        }
        if file_id:
            url = "{}/api/files/{}/replace".format(server, file_id)
            metadata["forceReplace"] = True
        else:
            url = "{}/api/datasets/:persistentId/add?persistentId={}".format(server, args.doi)

        with open(os.path.join(root, name), "rb") as fh:
            resp = requests.post(
                url,
                headers=headers,
                files={"file": (name, fh)},
                data={"jsonData": json.dumps(metadata)},
                timeout=1800,
            )

        if resp.status_code == 200:
            uploaded += 1
            print("Uploaded", key)
        else:
            failed += 1
            print("FAILED", key, resp.status_code, resp.text[:300])

        wait_for_locks(dataset_id)

print("Uploaded: {}; skipped (already there): {}; failed: {}".format(uploaded, skipped, failed))
if failed:
    sys.exit(1)
