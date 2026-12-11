# Official school ratings (SPSF)

Virginia's School Performance and Support Framework is a **school-level state
accountability measure**, separate from SOL pass rates, the old Accreditation
Combined Rate, and the state's accreditation designations. The **Official
ratings** tab uses a separate school-year selector (2025 = 2024–25, 2026 =
2025–26). It shows the state's published final category and points when
reported. It does not infer a category from points, rank schools, draw a
two-year trend line, or invent a division rating.

## Source files and coverage

Both inputs are VDOE's original statewide Excel workbooks, preserved by the
Library of Virginia's Virginia State Government Website Archive. Use these
verified downloads rather than relying on the live release pages.

| School year | Archived workbook | Source schools | Unique dashboard matches | Matched schools with a rating |
|---|---|---:|---:|---:|
| 2024–25 | [VDOE workbook](https://wayback.archive-it.org/335/20261125184758id_/https://www.doe.virginia.gov/home/showpublisheddocument/75183/639148764129530000) | 1,827 | 1,814 (99.3%) | 1,806 |
| 2025–26 | [VDOE workbook, results as of Oct. 26, 2026](https://wayback.archive-it.org/335/20261126041058id_/https://www.doe.virginia.gov/home/showpublisheddocument/85426/639269010139700000) | 1,812 | 1,802 (99.4%) | 1,794 |

These are source-row match rates, not the share of all dashboard schools with
ratings. The matches include “Too Small” where VDOE reported it; that is not
a performance category. Preserve suppressed scores as missing. The published
category can differ from the score band because of federal identification.
For example, in 2025–26, Accawmacke Elementary has 83.32 points and VDOE
reports “Approaching Expectations.” Do not replace it with a category derived
from the score.

The 2024–25 workbook uses some newer names for the same schools. Its configuration
accepts both names for the dashboard's **already verified** renames. The 2025–26
workbook calls Amelia County High “Amelia County High School”; VDOE's account of
the school and its SOL exports use division/school codes 4/10 for both names.
That spelling is mapped only for 2025–26. Other unresolved rows are not
guessed. For example, Falls Church City and several newly opened or replacement
schools are not in the dashboard's current school list. Unmatched rows can be
reviewed from the staged audit.

The state [changed its growth methodology](https://www.governor.virginia.gov/newsroom/news-releases/2026/october-releases/name-1124557-en.html)
and [renamed two categories](https://www.doe.virginia.gov/Home/Components/News/News/557/227)
for 2025–26. Keep each year's labels as reported; changes are not like-for-like
growth estimates.

## Rebuild the ratings snapshot

1. Save the two original Excel files in the ignored
   `data-raw/input/manual/spsf/` directory, with the filenames recorded in
   [spsf_sources.json](../data-raw/spsf_sources.json). Do not use the
   accreditation-only file, an unadjusted score-band category, a summary PDF,
   or a division-only worksheet.
2. From the repo root, preview the import with
   `python3 data-raw/stage_official_ratings.py data-raw/spsf_sources.json`.
   Python 3.11+ is required; install `openpyxl` for XLSX inputs. No new
   deployed R package is needed.
3. Review the staged `source_audit.json`, `unmatched_schools.csv`, and rating
   output. Compare counts and categories with the workbooks. Check historical
   names and new schools. Matching uses normalized division and school names;
   ambiguous and missing matches are never guessed.
4. After review, repeat the command with `--publish`. Both releases must have
   at least 1,600 distinct source schools, at least 95% uniquely matched source
   schools, and rated rows for at least 85% of the map's schools. Commit only
   the frozen `app/data/school_official_ratings.csv` and its provenance
   `school_official_ratings_sources.json`, not the original workbooks or the
   staged rejects. The app hides the tab without a snapshot. The standard
   snapshot rebuild preserves the two SPSF files and validates the school IDs.

Run `python3 tests/check_official_ratings_import.py`,
`Rscript --vanilla tests/check_official_ratings.R`,
`Rscript --vanilla tests/check_official_ratings_app.R`, and
`Rscript --vanilla tests/check_dashboard_state.R`.
