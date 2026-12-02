# UCLA LPPI ADU Study (South LA)

A shorter version of the full ADU report
([ADU_Permits](https://github.com/gabriellacarmona/ADU_Permits), `adu_permit_pipeline.Rmd`),
prepared for discussion with South LA partners. It shows two parts of the full report:

- **Citywide**: ADU units by year, status and property type, CPA rankings, and the two
  citywide maps.
- **South LA**: the CPA sections (land use, ADUs, community demographics) for
  **West Adams - Baldwin Hills - Leimert**, **South Los Angeles** and
  **Southeast Los Angeles**.

**Read the report:** <https://gabriellacarmona.github.io/ADU_South_LA/> *(passphrase required)*

Left out of this version: the data and methods sections, Decision points and the
Appendix; and in each CPA section, the static tract outline map and the Working-class
tracts subsection. A box of definitions, reworded for this audience, opens the page.

UCLA Latino Policy & Politics Institute

## How it stays true to the full report

Nothing in this folder computes a number on its own.

1. **Same code.** `build_discussion_rmd.R` writes `south_la_discussion.Rmd` by copying
   the full report's chunks from `adu_permit_pipeline.Rmd` and `cpa_section.Rmd`. The
   chunks that are not shown (the data and methods stages, the tract outline map, the
   working-class tables) still run, exactly as written; they are only set not to print.
   The script stops if any copied chunk differs from the original outside three planned
   edits: a pointer in one map caption, one sentence of the land use table note, and the
   line that tells the CPA loop which region to show. `checks/code_identity.csv` lists every chunk and whether it is identical.
2. **Wording edits are listed, and none touches a number.** The definitions box and two
   Citywide paragraphs were reworded or shortened for this audience. Section 3 of the
   build script holds every edit, and `checks/text_edits.csv` shows the full report's
   wording beside this version's.
3. **Same inputs.** The knit runs inside the full project folder (`adu_permit_LA`) and
   reads its geography files and saved stage results (`data/derived`). Nothing is
   copied into this folder, so there is no second set of data to drift.
4. **Same checks.** The full report's QA checks run during the knit and stop it on any
   failure. `checks/qa_log.csv` is the log from the current build.
5. **Compared after every knit.** `compare_with_full_report.R` reads the knitted full
   report and the knitted short report and compares the four sections cell by cell,
   sentence by sentence, and the data behind every chart and web map, after setting
   aside what this version leaves out on purpose. It stops with an error on any other
   difference. `checks/parity_with_full_report.csv` is the result.

Current build (full report source at commit `1803f04`, knitted November 24, 2026):

| Compared with the full report | In this page | Identical |
|---|---|---|
| Tables | 32 | 32 |
| Table cells and captions | 6,837 | 6,837 (3 carry a planned wording edit) |
| Sentences, captions, headings and control labels | 82 | 82 (6 carry a planned wording edit) |
| Charts and web maps, by the data each is drawn from | 14 | 14 |
| QA checks run | 258 | 258 in the full report's log with the same expected and observed values; 0 failed |

## What's here

| Path | What it is |
|---|---|
| `build_discussion_rmd.R` | Writes the two Rmd files below from the full report's source. The only file to edit by hand |
| `south_la_discussion.Rmd` | The short report (generated; do not edit) |
| `cpa_section_discussion.Rmd` | The CPA subsection, run once per CPA shown (generated; do not edit) |
| `render_report.R` | Knits the short report inside the full project folder |
| `compare_with_full_report.R` | Compares the knitted short report with the knitted full report |
| `checks/` | Chunk-by-chunk code comparison, list of wording edits, build manifest with checksums, QA log, comparison with the full report, R session |
| `docs/index.html` | The knitted page, **encrypted** (StatiCrypt) and served by GitHub Pages at the link above |
| `publish.sh` | Rebuild, knit, compare, encrypt and push in one command |
| `south_la_discussion.html` | The knitted page. Not committed: only the encrypted `docs/index.html` is |

## Rebuilding

The scripts expect this folder inside the full project folder
(`adu_permit_LA/south_la_discussion`). If it lives somewhere else, give each script the
path to `adu_permit_LA`.

```bash
Rscript build_discussion_rmd.R       # after any change to the full report's Rmd files
Rscript render_report.R              # about 3 minutes
Rscript compare_with_full_report.R   # needs ../adu_permit_pipeline.html, the knitted full report
```

Order matters when the full report changes: re-knit the full report first, then run
the three steps above, so both pages come from the same code and the same saved
results. If the comparison reports a difference, the two were knitted from different
states.

R packages are the full report's (`dplyr`, `tidyr`, `readr`, `stringr`, `purrr`,
`tibble`, `ggplot2`, `lubridate`, `scales`, `sf`, `knitr`, `kableExtra`, `rmarkdown`,
`leaflet`, `plotly`, `htmltools`, `htmlwidgets`, `tidycensus`, `png`, `jpeg`,
`jsonlite`, `base64enc`), plus `xml2` for the comparison.

To show another region, change the region name passed to `build_discussion_rmd.R`
(for example `"Eastside"`); the page title and the CPA sections follow.

## What the knit touches in the full project folder

- `data/derived/tract_cpa_crosswalk.csv` is rewritten by stage 1, as in every knit of
  the full report. Its content does not change.
- `tiles/` gains cached basemap tiles (already gitignored there).

With `refresh: FALSE` (the default) the permit files, the parcel shapefile and the
Assessor roll are not read; the saved stage results stand in for them. The data files
themselves stay in the full project folder and are not part of this repository.

## Publishing

`./publish.sh "message"` runs the three steps, encrypts the page with StatiCrypt and
pushes. It needs a `.report_password` file in this folder (one line; gitignored). The
comparison runs before the encryption step, so a page that differs from the full report
is never published.
