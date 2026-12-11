# Official school ratings (SPSF)

Virginia's School Performance and Support Framework is a **school-level state
accountability measure**, separate from SOL pass rates, the old Accreditation
Combined Rate, and the state's accreditation designations. The **Official
ratings** tab uses a separate school-year selector (2025 = 2024–25, 2026 =
2025–26). It shows the state's published final category and points when
reported. It does not infer a category from points, rank schools, draw a
two-year trend line, or invent a division rating.

- [2024–25 VDOE results](https://www.doe.virginia.gov/teaching-learning-assessment/road-to-readiness-school-performance-and-support-framework-resource-hub/2024-25-spsf-accountability-data-release).
  Use the current/revised release rather than an initial copy if available.
- [2025–26 VDOE results](https://www.doe.virginia.gov/teaching-learning-assessment/road-to-readiness-school-performance-and-support-framework-resource-hub/spsf-prior-year-results/fall-2026-statewide-results).
  The state [changed its growth methodology](https://www.governor.virginia.gov/newsroom/news-releases/2026/october-releases/name-1124557-en.html)
  and [renamed two categories](https://www.doe.virginia.gov/Home/Components/News/News/557/227).
  Keep each year's labels as reported; don't interpret a difference as a
  like-for-like performance change.

## Stage and check the official releases

1. Save the original statewide **school-level** final SPSF data workbooks (or CSVs)
   under the ignored `data-raw/input/manual/spsf/` directory. Do not use the
   accreditation-only file, an unadjusted score-band category, a summary
   PDF, or a division-only worksheet. Use a workbook with both years only
   if the school-level results for each year can be selected separately.
2. Put a local `sources.json` beside the source files. It has exactly two top-level
   keys, `"2025"` and `"2026"`. For each, set:
   - `file`: filename relative to `sources.json`;
   - `source_url`: official VDOE release or file URL;
   - `sheet`: the school-only XLSX tab name (omit for CSV);
   - `header_row`: one-based header row (defaults to 1);
   - `columns`: mapping from `division`, `school`, `rating`, and
     optionally `score` to the workbook's **exact** headers. Select the
     published final performance category, including federal identification
     impacts where the release has multiple labels.
3. From the repo root, run `python3 data-raw/stage_official_ratings.py
   data-raw/input/manual/spsf/sources.json`. Python 3.11+ is required; install
   `openpyxl` in your scripting environment for XLSX inputs. CSV inputs use
   the standard library. No new deployed R package is needed.
4. Review the staged `source_audit.json`, `unmatched_schools.csv`, and rating
   output. Compare counts and labels with VDOE's release. Spot-check
   historical names, new schools, and records whose published rating does
   not follow from the points alone. Joins are exact on normalized division
   and the school name for that year; ambiguous and missing matches are not
   guessed. Use a verified school identity mapping to correct systematic
   misses before publishing.
5. After review, rerun with `--publish`. Both releases must have at least 1,600
   distinct source schools, at least 95% uniquely matched source schools, and
   rated rows for at least 85% of the map's schools. These are safeguards, not
   a claim of complete coverage. Commit the resulting frozen
   `app/data/school_official_ratings.csv` and
   `app/data/school_official_ratings_sources.json`; keep original workbooks
   and staged rejects out of the repo. The app hides the tab until the
   frozen CSV exists. The standard snapshot rebuild preserves the two
   SPSF files and validates their IDs against the rebuilt school dimension.

Run `python3 tests/check_official_ratings_import.py`,
`Rscript --vanilla tests/check_official_ratings.R`,
`Rscript --vanilla tests/check_official_ratings_app.R`, and
`Rscript --vanilla tests/check_dashboard_state.R`. Smoke-test both school
years, a school with no matching rating, a division selection, and phone-width
details after staging real data. Do not deploy until the official coverage
audit and both year labels have been reviewed.
