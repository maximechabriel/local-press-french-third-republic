"""Build the clean-version annotator sample: copy N random page images + their clean rows.

Run from anywhere (only needed to regenerate the sample, not to annotate):
    python build_sample.py [n_pages] [seed]

The annotated data is the cleaned dataset: data/2_temp_data/annuaire_clean.csv.
Draws are spread evenly across years; page order in the manifest is random.
For reference only (never annotated), each page also carries the raw LLM output
(annuaire_raw.csv + annuaire_raw_failed.csv), shown by the "Raw output" button.
"""
import json
import os
import random
import shutil
import sys
import unicodedata

import pandas as pd

HERE = os.path.dirname(os.path.abspath(__file__))
ANNOTATOR = os.path.dirname(HERE)
REPLICATION = os.path.dirname(os.path.dirname(os.path.dirname(ANNOTATOR)))  # sits in Replication/2_analysis/ocr evaluation/
LLM = os.path.join(REPLICATION, "data", "0_data_collection", "Annuaires_ocr_pipeline", "output")
RAW = os.path.join(REPLICATION, "data", "1_raw_data", "annuaire_ocr_outputs")
CLEAN = os.path.join(REPLICATION, "data", "2_temp_data", "annuaire_clean.csv")

N_PAGES = int(sys.argv[1]) if len(sys.argv) > 1 else 50
SEED = int(sys.argv[2]) if len(sys.argv) > 2 else 42

NA_VALUES = {"<NA>", "nan", "NaN", "None", "NULL", "null", "NA", "<na>"}


def blank_na(df):
    for c in df.columns:
        df[c] = df[c].where(~df[c].isin(NA_VALUES), "")
    return df


def fold(s):
    """Lowercase and strip accents: the clean CSV stores file names that way, the images do not."""
    return "".join(ch for ch in unicodedata.normalize("NFD", s.lower()) if unicodedata.category(ch) != "Mn")


# ---------------------------------------------------------------- clean data (annotated)
clean = pd.read_csv(CLEAN, dtype=str, keep_default_na=False)
clean_cols = list(clean.columns)
# clean_row = "clean:<0-based data row in annuaire_clean.csv>": unique row id, even for duplicated rows
clean["clean_row"] = "clean:" + clean.index.astype(str)
blank_na(clean)
clean["fold"] = clean["file"].str[:-4].map(fold)

cols = ["clean_row"] + clean_cols   # every column of the clean CSV is annotated

# Display groups (all columns are always saved; the annotator only chooses what is shown).
#
# key      - what identifies the row on the page: the town, the paper's title, and the
#            row/page ids needed to find it again. Shown by default.
# built    - written by the cleaning script: the rewritten title and town, the numeric
#            periodicity, and the TRUE/FALSE codings. Shown by default, because these are
#            what the annotation is checking.
# as read  - the other fields the LLM read off the page and the script passed through
#            untouched (prices, people, tirage, description). Hidden by default.
# ids      - the remaining ids and geography. Hidden by default.
key_vars = ["clean_row", "file_row_id", "year", "Page", "ville_annuaire", "titre"]
# the TRUE/FALSE codings: edited by clicking the cell, so the app needs them by name
# whatever display group they sit in
flag_vars = ["political", "agriculture_spe", "bonapartist_pol", "centrist_pol",
             "conservative_pol", "culture_spe", "economic_spe", "legitimist_pol",
             "monarchist_pol", "nationalist_pol", "orleanist_pol", "religious_spe",
             "republican_pol", "socialist_pol", "worker_spe"]
built_vars = ["clean_titre", "ville", "periodnum"] + flag_vars
# prix_abonnement1/2 and prix_numero are read off the page by the LLM and passed through
# by 1b, so they belong here and not with the script's own output. They were listed as
# prix_num/prix_abonn1/prix_abonn2 under "Cleaned", names an older version of the
# cleaning script used.
asread_vars = ["periodicite", "orientation_pol", "specialite", "redacteur", "directeur",
               "gerant", "imprimeur", "agence_pub", "prix_abonnement1", "prix_abonnement2",
               "prix_numero", "prix_ann", "prix_recl", "tirage", "fondation", "description"]
id_vars = ["file", "file_page_number", "year_annuaire", "dep_num", "annuaire_id_yn",
           "com", "arrondissement", "temp_id", "annuaire_id"]
groups = [
    {"name": "Key (what the row is)", "cols": key_vars, "default": key_vars},
    {"name": "Built by the script", "cols": built_vars, "default": built_vars},
    {"name": "As read off the page", "cols": asread_vars, "default": []},
    {"name": "Other ids and geography", "cols": id_vars, "default": []},
]
grouped = key_vars + built_vars + asread_vars + id_vars
missing = sorted(set(cols) - set(grouped))
extra = sorted(set(grouped) - set(cols))
assert not missing and not extra, (
    "the groups in build_sample.py no longer match annuaire_clean.csv.\n"
    f"  in the CSV but not grouped: {missing}\n"
    f"  grouped but not in the CSV: {extra}\n"
    "Add or rename them in key_vars / built_vars / asread_vars / id_vars above.")

# ---------------------------------------------------------------- raw data (reference only)
ok = pd.read_csv(os.path.join(RAW, "annuaire_raw.csv"), dtype=str, keep_default_na=False)
failed = pd.read_csv(os.path.join(RAW, "annuaire_raw_failed.csv"), dtype=str, keep_default_na=False)
assert list(ok.columns) == list(failed.columns)
raw_cols = list(ok.columns)
ok["_source"] = "ok"
failed["_source"] = "failed"
raw = blank_na(pd.concat([ok, failed], ignore_index=True))
raw["fold"] = raw["file"].str[:-4].map(fold)

# ---------------------------------------------------------------- the sample
# Only pages that went through the pipeline and have both an image and clean rows
outputs = {fold(f[:-4]) for f in os.listdir(os.path.join(LLM, "3_llm_queries", "replies")) if f.endswith(".txt")}
images = {}   # folded stem -> actual image stem (accents, capitals)
for f in sorted(os.listdir(os.path.join(LLM, "2_page_images"))):
    if f.lower().endswith(".jpg"):
        images[fold(f[:-4])] = f[:-4]
clean_by_page = {k: v for k, v in clean.groupby("fold", sort=True)}
candidates = sorted(k for k in clean_by_page if k in images and k in outputs)

# The _True/_False suffix of image names is not reliable (0_manual_processing.py tests the string
# "yes"/"no" for truth, so every last page got _True). Overlap = mapping says "yes" and it is the
# last page of the departement.
mapping = pd.read_csv(os.path.join(REPLICATION, "data", "0_data_collection", "Annuaires_ocr_pipeline",
                                   "scripts", "mapping.csv"), dtype=str)
overlap_yes = {(r.File[:4], fold(r.Departement)) for r in mapping.itertuples() if r.Overlap == "yes"}
last_page = {}
for k in images:
    y, d, i, _ = k.split("_")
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


sample = sample_across_years(candidates, N_PAGES)
rng.shuffle(sample)

img_dir = os.path.join(ANNOTATOR, "images")
os.makedirs(img_dir, exist_ok=True)
keep = {images[k] + ".jpg" for k in sample}
stale = [f for f in os.listdir(img_dir) if f.lower().endswith(".jpg") and f not in keep]
if stale:
    # never deleted automatically: remove them by hand (to the Recycle Bin) if the sample changed
    print(f"{len(stale)} images in {img_dir} are not in this sample:", *stale, sep="\n  ")

pages = []
for key in sample:
    stem = images[key]
    year, departement, page_idx, _ = stem.split("_")
    if not os.path.exists(os.path.join(img_dir, stem + ".jpg")):
        shutil.copy2(os.path.join(LLM, "2_page_images", stem + ".jpg"), os.path.join(img_dir, stem + ".jpg"))
    rows = clean_by_page[key].copy()
    rows["_order"] = pd.to_numeric(rows["file_row_id"], errors="coerce")
    rows = rows.sort_values(["_order", "clean_row"])[cols].to_dict("records")

    ref = raw[raw["fold"] == key].copy()
    ref["_order"] = pd.to_numeric(ref["file_row_id"], errors="coerce")
    ref = ref.sort_values(["_order", "_source"])[["_source"] + raw_cols].to_dict("records")

    pages.append({
        "stem": stem,
        "image": "images/" + stem + ".jpg",
        "year": int(year),
        "departement": departement,
        "page_idx": int(page_idx),
        "overlap": (year, fold(departement)) in overlap_yes and int(page_idx) == last_page[(year, fold(departement))],
        "n_rows": len(rows),
        "rows": rows,
        "raw_rows": ref,          # reference only: never annotated, shown by the "Raw output" button
    })

manifest = {
    "dataset": "annuaire_clean.csv",
    "columns": cols,
    "groups": groups,
    "flags": flag_vars,
    "readonly": ["clean_row", "file_row_id"],
    "raw_columns": raw_cols,
    "seed": SEED,
    "pages": pages,
}
with open(os.path.join(ANNOTATOR, "app", "manifest.js"), "w", encoding="utf-8") as f:
    f.write("window.MANIFEST = " + json.dumps(manifest, ensure_ascii=False) + ";\n")

print(f"{len(pages)} pages -> {img_dir}")
print(f"clean rows: {sum(len(p['rows']) for p in pages)}; raw reference rows: {sum(len(p['raw_rows']) for p in pages)}")
