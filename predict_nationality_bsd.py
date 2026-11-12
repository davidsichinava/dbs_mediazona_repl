#!/usr/bin/env python3
"""
Predict ethnicity for last_name/first_name pairs in processed_data/mz_lf.csv.

Outputs (written to results/):
  mz_lf_categorical.csv  -- 'ethnos' (24-class) and 'agr_ethnos' (9-class) labels
  mz_lf_probs.csv        -- per-class probabilities for both schemes
  mz_lf_combined.csv     -- all of the above in one file

Run from the repository root:
  python predict_nationality_bsd.py

Note: EthnosClassifier loads models via relative paths, so we temporarily
      chdir into mlPipeline/ before importing and using it.
"""

import os
import sys
from pathlib import Path

# Windows consoles often default to a legacy codepage (e.g. cp1252) that can't
# encode characters like "→" used in status messages below. Force UTF-8 for
# stdout/stderr so the script doesn't crash on non-ASCII output regardless of
# the system codepage.
if hasattr(sys.stdout, "reconfigure"):
    sys.stdout.reconfigure(encoding="utf-8")
    sys.stderr.reconfigure(encoding="utf-8")

HERE = Path(__file__).resolve().parent
MLPIPELINE = HERE / "ruEthnicNamesPublic" / "mlPipeline"
DATA_CSV = HERE / "processed_data" / "mz_lf.csv"
RESULTS_DIR = HERE / "results"

# EthnosClassifier resolves model paths relative to cwd, and pkl_utils is a
# sibling module in mlPipeline/ — fix both by adjusting sys.path and cwd.
sys.path.insert(0, str(MLPIPELINE))
os.chdir(str(MLPIPELINE))

import pandas as pd
from ethnos_classifier import EthnosClassifier


CAT_OUT  = RESULTS_DIR / "mz_lf_categorical.csv"
PROB_OUT = RESULTS_DIR / "mz_lf_probs.csv"
COMBINED = RESULTS_DIR / "mz_lf_combined.csv"


def main():
    RESULTS_DIR.mkdir(exist_ok=True)

    print(f"Loading models from {MLPIPELINE / 'models'} …")
    clf = EthnosClassifier()
    print("Models loaded (all_classes + aggregated, with label encoders).\n")

    size_mb = DATA_CSV.stat().st_size / 1e6
    print(f"Input: {DATA_CSV}  ({size_mb:.1f} MB)")
    row_count = sum(1 for _ in open(DATA_CSV, encoding="utf-8")) - 1  # subtract header
    print(f"       {row_count:,} name pairs\n")

    # ------------------------------------------------------------------
    # 1. Categorical predictions — one label per scheme per row
    # ------------------------------------------------------------------
    print("Running categorical predictions (both schemes) …")
    clf.predict(
        csv_path=str(DATA_CSV),
        dest_path=str(CAT_OUT),
        classification="both",
        predict_probs=False,
    )
    print(f"  → {CAT_OUT}\n")

    # ------------------------------------------------------------------
    # 2. Probability predictions — one column per class per scheme
    # ------------------------------------------------------------------
    print("Running probability predictions (both schemes) …")
    clf.predict(
        csv_path=str(DATA_CSV),
        dest_path=str(PROB_OUT),
        classification="both",
        predict_probs=True,
    )
    print(f"  → {PROB_OUT}\n")

    # ------------------------------------------------------------------
    # 3. Merge categorical labels + probabilities into one combined file
    # ------------------------------------------------------------------
    print("Merging into combined output …")
    cat_df  = pd.read_csv(CAT_OUT)
    prob_df = pd.read_csv(PROB_OUT)

    # cat_df columns:  first_name, last_name, ethnos, agr_ethnos
    # prob_df columns: first_name, last_name, <cls>_full …, <cls>_agr …
    prob_extra_cols = [c for c in prob_df.columns if c not in ("first_name", "last_name")]
    combined = cat_df.join(prob_df[prob_extra_cols])
    combined.to_csv(COMBINED, index=False)
    print(f"  → {COMBINED}\n")

    # ------------------------------------------------------------------
    # 4. Summary
    # ------------------------------------------------------------------
    print("=" * 60)
    print("SUMMARY")
    print("=" * 60)
    print(f"Total rows : {len(combined):,}")
    invalid = (combined["ethnos"] == "INVALID").sum()
    print(f"INVALID    : {invalid:,}  ({100 * invalid / len(combined):.1f}%)")

    print("\n--- Full scheme (24 classes) ---")
    print(combined["ethnos"].value_counts().to_string())

    print("\n--- Aggregated scheme (9 classes) ---")
    print(combined["agr_ethnos"].value_counts().to_string())


if __name__ == "__main__":
    main()
