Annuaire annotator - cleaned data
================================

What this is
------------
Same annotator as the "annotator" folder, but the table you correct is the
CLEANED dataset:

    data/2_temp_data/annuaire_clean.csv

(The "annotator" folder annotates the raw LLM output instead:
annuaire_raw.csv + annuaire_raw_failed.csv.)

How to use it
-------------
Double-click "Launch annotator.bat". Your browser opens the annotator.
Type your name; your annotations are saved in annotations/<your name>/.

Nothing is saved until you press Validate. The cleaned dataset itself is
never modified: validated pages are written to
annotations/<your name>/<page>.csv.

Clean / Raw switch
------------------
The "Clean | Raw" buttons in the toolbar switch the table between:

  Clean - the cleaned dataset, the one you annotate (the default).
  Raw   - what the LLM originally read off the same page, before the
          cleaning script rewrote it (annuaire_raw.csv +
          annuaire_raw_failed.csv).

The raw view is a reading aid: those rows are never annotated and never
saved, and the editing controls are greyed out while it is shown. Rows
tagged "failed" come from annuaire_raw_failed.csv, where the LLM's CSV line
could not be parsed cleanly and was repaired heuristically.
Shortcut: R switches back and forth.

Columns
-------
"Columns" groups the 49 variables. By default the table shows the first two
groups, which is what the annotation is about:

  Key                  - what identifies the row on the page: the town and
                         title as read, plus the row and page ids. SHOWN.
  Built by the script   - the cleaning script's own output: clean_titre,
                         ville, periodnum and the TRUE/FALSE codings. SHOWN.
                         Click a coding cell to change it (TRUE -> FALSE ->
                         empty).
  As read off the page  - the other fields the LLM read and the script passed
                         through untouched: prices, people, tirage,
                         description. Hidden; tick to show.
  Other ids, geography  - com, arrondissement, annuaire_id and the rest.
                         Hidden; tick to show.

All 49 variables are saved whatever is shown.

Regenerating the sample
-----------------------
Only needed if the sample should change (not to annotate):
    python build/build_sample.py [n_pages] [seed]
Default: 50 pages, seed 42, spread evenly across years. It rewrites
app/manifest.js and copies the page images into images/. Images that fall
out of the sample are listed but never deleted - remove them by hand.
