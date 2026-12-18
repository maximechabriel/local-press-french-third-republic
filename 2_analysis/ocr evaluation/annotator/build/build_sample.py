"""Build the annotator sample: copy N random page images + their raw pipeline rows.

Run from anywhere (only needed to regenerate the sample, not to annotate):
    python build_sample.py [n_pages] [seed]

The annotated data is the raw LLM output: annuaire_raw.csv + annuaire_raw_failed.csv.
Half of the pages contain at least one row from annuaire_raw_failed.csv,
the other half contain none. Within each half, draws are spread evenly across
years. Page order in the manifest is random.
"""
import json
import os
import random
import shutil
import sys

import pandas as pd

HERE = os.path.dirname(os.path.abspath(__file__))
ANNOTATOR = os.path.dirname(HERE)
REPLICATION = os.path.dirname(os.path.dirname(os.path.dirname(ANNOTATOR)))  # annotator sits in Replication/2_analysis/ocr evaluation/
LLM = os.path.join(REPLICATION, "data", "0_data_collection", "Annuaires_ocr_pipeline", "output")
RAW = os.path.join(REPLICATION, "data", "1_raw_data", "annuaire_ocr_outputs")

N_PAGES = int(sys.argv[1]) if len(sys.argv) > 1 else 50
SEED = int(sys.argv[2]) if len(sys.argv) > 2 else 42

NA_VALUES = {"<NA>", "nan", "NaN", "None", "NULL", "null", "NA"}

ok = pd.read_csv(os.path.join(RAW, "annuaire_raw.csv"), dtype=str, keep_default_na=False)
failed = pd.read_csv(os.path.join(RAW, "annuaire_raw_failed.csv"), dtype=str, keep_default_na=False)
csv_cols = list(ok.columns)
assert csv_cols == list(failed.columns)
# raw_row = "<source>:<0-based data row in that CSV>": unique row id, even for duplicated rows
ok["raw_row"] = "ok:" + ok.index.astype(str)
failed["raw_row"] = "failed:" + failed.index.astype(str)
ok["_source"] = "ok"
failed["_source"] = "failed"
raw = pd.concat([ok, failed], ignore_index=True)
cols = ["raw_row"] + csv_cols   # every column of the raw CSVs is annotated
for c in csv_cols:
    raw[c] = raw[c].where(~raw[c].isin(NA_VALUES), "")
raw["stem"] = raw["file"].str[:-4]

# Display groups (all columns are always saved; the annotator only chooses what is shown).
# Raw = read off the page by the LLM; Derived = added by the processing script.
raw_vars = ["departement", "ville", "titre", "periodicite", "prix_abonnement1", "prix_abonnement2", "prix_numero",
            "orientation_pol", "specialite", "redacteur", "directeur", "gerant", "imprimeur", "agence_pub",
            "prix_ann", "prix_recl", "tirage", "fondation", "description"]
derived_vars = ["raw_row", "file_row_id", "file", "year", "Page"]
groups = [
    {"name": "Raw", "cols": raw_vars, "default": raw_vars},
    {"name": "Derived", "cols": derived_vars, "default": derived_vars},
]
assert sorted(raw_vars + derived_vars) == sorted(cols)

# Only pages that actually went through the pipeline
outputs = {f[:-4] for f in os.listdir(os.path.join(LLM, "3_llm_queries", "replies")) if f.endswith(".txt")}
images = sorted(f[:-4] for f in os.listdir(os.path.join(LLM, "2_page_images")) if f.lower().endswith(".jpg"))
images = [i for i in images if i in outputs]
failed_stems = set(failed["file"].str[:-4])

# The _True/_False suffix of image names is not reliable (0_manual_processing.py tests the string
# "yes"/"no" for truth, so every last page got _True). Overlap = mapping says "yes" and it is the
# last page of the département.
mapping = pd.read_csv(os.path.join(REPLICATION, "data", "0_data_collection", "Annuaires_ocr_pipeline", "scripts", "mapping.csv"), dtype=str)
overlap_yes = {(r.File[:4], r.Departement) for r in mapping.itertuples() if r.Overlap == "yes"}
last_page = {}
for stem in images:
    y, d, i, _ = stem.split("_")
    last_page[(y, d)] = max(last_page.get((y, d), -1), int(i))

rng = random.Random(SEED)


def sample_across_years(stems, n):
    """Spread n draws evenly across years: cycle through years in random order, one random page each."""
    by_year = {}
    for s in stems:
        by_year.setdefault(s[:4], []).append(s)
    for pool in by_year.values():
        rng.shuffle(pool)
    picked = []
    while len(picked) < n and any(by_year.values()):
        years = [y for y in by_year if by_year[y]]
        rng.shuffle(years)
        for y in years[:n - len(picked)]:
            picked.append(by_year[y].pop())
    return picked


with_failed = [i for i in images if i in failed_stems]
without_failed = [i for i in images if i not in failed_stems]
n_failed = N_PAGES // 2
sample = sample_across_years(with_failed, n_failed) + sample_across_years(without_failed, N_PAGES - n_failed)
rng.shuffle(sample)

img_dir = os.path.join(ANNOTATOR, "images")
os.makedirs(img_dir, exist_ok=True)
stale = [f for f in os.listdir(img_dir) if f[:-4] not in sample]
if stale:
    # never deleted automatically: remove them by hand (to the Recycle Bin) if the sample changed
    print(f"{len(stale)} images in {img_dir} are not in this sample:", *stale, sep="\n  ")

pages = []
for stem in sample:
    year, departement, page_idx, _ = stem.split("_")
    if not os.path.exists(os.path.join(img_dir, stem + ".jpg")):
        shutil.copy2(os.path.join(LLM, "2_page_images", stem + ".jpg"), os.path.join(img_dir, stem + ".jpg"))
    rows = raw[raw["stem"] == stem].copy()
    rows["_order"] = pd.to_numeric(rows["file_row_id"], errors="coerce")
    rows = rows.sort_values(["_order", "_source", "raw_row"])
    rows = rows[["_source"] + cols].to_dict("records")
    pages.append({
        "stem": stem,
        "image": "images/" + stem + ".jpg",
        "year": int(year),
        "departement": departement,
        "page_idx": int(page_idx),
        "overlap": (year, departement) in overlap_yes and int(page_idx) == last_page[(year, departement)],
        "has_failed": stem in failed_stems,
        "n_ok": sum(r["_source"] == "ok" for r in rows),
        "n_failed": sum(r["_source"] == "failed" for r in rows),
        "rows": rows,
    })

manifest = {"columns": cols, "groups": groups, "flags": [], "readonly": ["raw_row", "file_row_id"],
            "seed": SEED, "pages": pages}
with open(os.path.join(ANNOTATOR, "app", "manifest.js"), "w", encoding="utf-8") as f:
    f.write("window.MANIFEST = " + json.dumps(manifest, ensure_ascii=False) + ";\n")

print(f"{len(pages)} pages ({n_failed} with failed rows) -> {img_dir}")
print(f"raw rows: {sum(len(p['rows']) for p in pages)}")
