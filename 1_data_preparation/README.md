# Annuaire de la presse

The local press in France, 1880–1914: a newspaper-level panel built from the
yearly *Annuaire de la presse française*, matched to the BnF *Presse locale
ancienne* (PLA) and to commune-level controls.

Authors: Maxence Castiello, Maxime Chabriel. The replication package follows the
[AEA data and code policy](https://www.aeaweb.org/journals/data/data-code-policy).

Project page: <https://maximechabriel.github.io/research.html#a-panel-database-of-newspapers-in-france-during-the-third-republic>

---

## Contents

1. [Data flow](#data-flow)
2. [Running](#running)
3. [Data collection](#data-collection): Annuaires OCR pipeline, PLA scraping
4. [Data preparation](#data-preparation): scripts, hand-made lookup tables, Stata replication
5. [Analysis](#analysis): figures and regressions, OCR annotator

---

## Data flow

The files are the nodes. The code that turns one into the next is on the arrow,
in `[ ]`, with its other inputs after `+`. Paths are in `Replication/data/`.

```
SOURCES
  Annuaire volumes (30 PDFs, Gallica)       presselocaleancienne.bnf.fr
  │ [Annuaires_ocr_pipeline/]               │ [PLA_scraping/]
  ▼                                         ▼
RAW DATA  1_raw_data/
  annuaire_ocr_outputs/                     pla_scraping/
    annuaire_raw.csv                          pla_scraping_output.csv
    annuaire_raw_failed.csv                   pla_classification.csv
  │ [1b_fnd_cleanup.R]                      │ [1a_pla_cleanup.R]
  │   + INSEE 2014, dep_map,                │   + bnf_catalogue/, pla_catalogue/,
  │     missing_communes_map(_completed),   │     INSEE 2014 and 2023, pla_manual_fix_map,
  │     geo_mots                            │     geo_mots
  ▼                                         ▼
FINAL DATA  3_final_data/
  fnd_clean.csv                             pla_clean.csv, communes_2014.csv
  (2_temp_data/: fnd_travail.csv and        │
   check files)                             │
  │                                         │
  └───────────────────┬─────────────────────┘
                      │ [2_matching_fnd_pla.R]
                      ▼
  3_final_data/crosswalk_fnd_pla.csv, pla_mun_weights.csv

CONTROLS
  1_raw_data/data_cage/ (elections, population, literacy), INSEE shapefiles
  │ [1c_controls_cleanup.R]
  │   + 3_final_data/communes_2014.csv, political_map
  ▼
  3_final_data/controls/control_dataset.csv

ANALYSIS
  pla_clean, fnd_clean, communes_2014, crosswalk, pla_mun_weights, control_dataset
  │ [4_analysis.R]
  │   + data_cage/ (literacy, foreigners, town size, income, age and sex),
  │     INSEE shapefiles
  ▼
  2_analysis/production/figures/ (PNG) and 2_analysis/production/tables/ (LaTeX)
```

Two folders are not used by the scripts: `old/data/` keeps the outputs of
the previous version of the code, and `data/non_utilisé/` the raw files that no
script reads (other Cagé–Piketty series, INSEE 1999, electoral constituencies...).

---

## Running

Run `1_data_preparation/0_main.R`, from RStudio or with
`Rscript 1_data_preparation/0_main.R`. It loads the libraries and helpers, sets
the working directory to `Replication/`, and runs the five scripts in order
(1a, 1b, 1c, 2, 4); about an hour in all. The collection pipelines are not
meant to be run again.

---

## Data collection

**`Annuaires_ocr_pipeline/`** turns the 30 Annuaire volumes into one row a
newspaper. Scripts, in order: `0_telechargement_gallica.ipynb` (download),
`1_split_and_crop.py` (one PDF a département, following the hand-made page map
`mapping.csv`, then one cropped JPG a page), `2_query_llm.py` (OpenAI
`o4-mini`, Batch API, a 19-column CSV a page),
`3_build_dataset.py`. Output: `annuaire_raw.csv` (84,493 rows) and
`annuaire_raw_failed.csv` (23,494 rows with too many or too few fields).
`<NA>` is missing; `SUPRA` means the value is on the previous page.

- 40 pages never got a reply: 1899 Cantal, Charente, Charente-Inférieure, Cher;
  1909 Ardennes, Ariège.
- The `output/` folders keep their original names (`1_departement_pdfs`,
  `2_page_images`, `3_llm_queries`), which no longer match the script numbers.
- Never rerun `2_query_llm.py`: it deletes all files and cancels all batches
  on its OpenAI account.

**`PLA_scraping/`** (run from that folder). `scripts/scraping.py` scrapes the
title notices of presselocaleancienne.bnf.fr: title, subtitle, town, period,
format, frequency, ISSNs, départements (`territoire`), bold town items with the
dates between them (`ville_bold`), notice link and digitisation links (36,691
of 36,693 notices; the link list is `output/pla_links.pkl`).
`scripts/scraping_classification.py` lists the notices in each of the site's
political orientations (12), languages (10) and themes (14).

---

## Data preparation

- **`1a_pla_cleanup.R`** builds the PLA panel, 1871–1914: one row a newspaper,
  commune and year, with title, format, frequency, the BnF's orientation,
  language and theme flags, weights, and `numerisation_liens` (links to the
  digitised issues: Gallica, departmental archives, RetroNews...). Sections:
  DATA, MANUAL FIXES (every hand-made fix), AUTOMATIC CLEANUP (applies each
  manual fix where it belongs, lines marked `MANUAL`), SAVE.
- **`1b_fnd_cleanup.R`** cleans the Annuaire rows (towns, communes, titles,
  political and thematic labels); prices (`prix_abonnement1`,
  `prix_abonnement2`, `prix_numero`), ad costs (`prix_ann`, `prix_recl`),
  `tirage` and `fondation` stay as read.
- **`1c_controls_cleanup.R`** builds the commune controls (one row a 2014
  commune and year, 1870-1914, key `com_2014`). It reads the commune table
  written by `1a_pla_cleanup.R` (`communes_2014.csv`), so it runs after
  1a.
- **`2_matching_fnd_pla.R`** links the Annuaire rows to the PLA rows
  (same département and year, close titles): `crosswalk_fnd_pla.csv`, with a
  match quality tier, and `pla_mun_weights.csv`, the PLA weights for newspapers
  listed in several communes.

Hand-made lookup tables, in `1_data_preparation/lookup_tables/`:

- `pla_manual_fix_map.csv`: the PLA hand fixes, one row a fix (town renames,
  département assignments, end years, periods without ISSN, frequency texts
  and years); `source` orders them within each group of notices;
- `dep_map.csv`: Annuaire département names to département codes;
- `missing_communes_map.csv` and `missing_communes_map_completed.csv`: towns
  matched by hand to communes. `1b` reads both (the second first) and rewrites
  the second with the towns still unmatched, to be filled and read back;
- `geo_mots.csv`: regional and provincial words used to infer a newspaper's
  geographic scope from its title;
- `political_map.csv`: each vote-share variable with its party and family.

The PLA panel was first built by 11 Stata do-files
(`box_presse_pol_iiirep/scripts/PLA_SCRIPTS`). `old/1_data_preparation/PLA_CHANGES.md` lists
where `1a` differs from them;
`old/1_data_preparation/PLA_STATA_REVIEW.md`
gives the details.
`old/pla_stata_replication/1a_pla_cleanup_stata_switches.R` is the same build
with each difference as a switch: with every switch off, it reproduces the
Stata panel.

---

## Analysis

**`4_analysis.R`** draws the series, maps and correlation figures into
`2_analysis/production/figures/`, estimates the regressions and writes the LaTeX
tables into `2_analysis/production/tables/`.

The paper (`3_draft/main/main.tex`) and the online appendix
(`3_draft/online_appendix/online_appendix.tex`) read their figures and tables directly from
these two folders: there is no copy of them next to the `.tex` files, so a new
run of the script updates both documents at the next compilation.
`production/figures_list.xlsx` and `production/tables_list.xlsx` list every
file with its status (`core` = in the paper, `online_appendix`, `other` = not
used), its caption and the script line that writes it. One figure of the
paper is not produced by any script of the package and is kept as it is:
`mistral_one_minus_cohens_kappa_by_variable.jpg`. `old/2_analysis/production/` keeps
figures of the previous version of the code.

**`temp_data_evaluation.R`** (run on its own, after `1b`) evaluates the OCR
extraction: error rate by variable against the hand annotations, newspaper counts
per volume against the directories' summary tables, and political orientations.
It reads `2_temp_data/fnd_travail.csv`, the annotator files and
`0_data_collection/Annuaires_stats/`, and writes to
`2_analysis/production/figures/`.

**`ocr evaluation/annotator/`** checks the LLM output by hand on 50 pages.
Double-click `Launch annotator.bat`, stay on the `http://localhost:...` page it
opens, enter your name (always spelled the same), and click **Validate** to save
a page. Work is saved in `annotations/<name>/`: one CSV a page (`raw_row` =
`ok:<n>` or `failed:<n>`, the row of `annuaire_raw.csv` /
`annuaire_raw_failed.csv`), plus `_progress` and `_settings` files. New sample:
`python build\build_sample.py [n_pages] [seed]`.
