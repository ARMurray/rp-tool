# Puerto Rico Reasonable Potential (RP) Calculator

**Current version: 1.0.0** · [Changelog](CHANGELOG.md) · [User Guide](User_Guide.qmd)

An R Shiny application that helps EPA Region 2 permit writers determine whether
an NPDES-permitted discharge in Puerto Rico has reasonable potential (RP) to
cause or contribute to an exceedance of the Puerto Rico Water Quality Standards
Regulation (PRWQSR, as amended 2025). It retrieves effluent monitoring (DMR) data
from a weekly snapshot of ICIS-NPDES, matches each parameter to the applicable
criteria, applies the EPA TSD (1991) statistical projection or a direct
comparison as the criterion requires, and produces a documented PDF report.

The app is an analytical aid, not a substitute for permit writer judgment. See the
user guide (in the app, or `www/RPA_User_Guide.pdf`) for the methodology and its
limitations.

---

## What's new in 1.0.0

Version 1.0.0 (2026-10-06) is the first versioned release. Full details are in
[CHANGELOG.md](CHANGELOG.md) and in Appendix D of the user guide.

### Updates

- **Versioning.** The version (from the `VERSION` file) is shown in the app's
  title bar and landing page, and is stamped on every report, data-package
  README, and the user guide.
- **Redesigned PDF report.**
  - A title page with the EPA logo, Region 2, permit and facility, monitoring
    period, forms, date, and tool version.
  - A running header and footer with page *X of Y* on every page, and every
    section on a new page.
  - EPA colours chosen to stay readable when printed in black and white.
  - Direct-comparison parameters (pH, temperature, DO, Enterococci, color,
    turbidity, oil & grease) appear only in *Non-Concentration Based Measures*.
  - Both measure sections are ordered parameter → outfall and share one layout:
    a summary table per parameter and outfall, then a framed, titled plot that
    is never split across pages.
  - A *Check data* flag for temperatures below 0 °C.
- **User guide** rewritten from a single source (`User_Guide.qmd`) and checked
  against the app, with a version history appendix.

### Bug fixes

- A temperature criterion entered manually for Class SB/SD was run through
  the RWC multiplying factor instead of being compared directly.
- *Units Converted* showed "No" for °F temperatures that had been converted.
- Appending a CSV without the outfall column — including the app's own
  template — failed.
- Dates written as `YYYY-MM-DD` in uploaded CSVs were silently dropped.
- Reports always said *Hardness setting: Range*, and the Findings page's
  Hardness vs Limit view never appeared.
- On the Standalone page, Run RP could be blocked by Needs Attention items left
  over from an earlier NPDES fetch.
- Plots hid negative values and drew them as non-detects.
- The *Excluded Parameters* table was cut off at the right margin.

---

## Repository layout

| Path | Contents |
|---|---|
| `app.R` | The Shiny app (UI, data loading, RP calculation, downloads) |
| `R/functions.R` | Shared helpers: unit conversion, RWC, statistic tagging, manual criteria |
| `report.qmd` | Quarto template for the PDF report |
| `User_Guide.qmd` | User guide source (HTML and PDF) |
| `build_user_guide.R` | Builds the user guide into `www/` |
| `www/` | Files served by the app: logo, rendered user guide, metal limit table |
| `data/` | Crosswalk and lookup tables, and the ICIS-NPDES SQLite snapshot |
| `refresh_db.R` | Weekly job that rebuilds `data/pr_rp.sqlite` from ICIS-NPDES |
| `update_wqs.R` | Checks EPA's criteria spreadsheet for changes and rebuilds the crosswalks (run by `refresh_db.R`) |
| `update_attains.R` | Matches each outfall to its receiving water and designated uses in ATTAINS (run by `refresh_db.R`) |
| `R/attains.R` | ATTAINS lookups and the receiving-water table, shared by `update_attains.R` and the app |
| `R/location_edits.R` | Outfall locations saved by permit writers, in the sewershed submissions database |
| `testing/render_example.R` | Re-renders a report from a downloaded report package |
| `VERSION` | The current version number |
| `CHANGELOG.md` | Release notes |
| `archive/`, `docs/` | Earlier versions and session notes |

## Running locally

**Requirements**

- R 4.4 or later with these packages: shiny, bslib, shinyjs, DT, leaflet,
  plotly, dplyr, tidyr, purrr, readr, stringr, lubridate, ggplot2, ggtext,
  ggforce, ggnewscale, knitr, kableExtra, writexl, readxl, DBI, RSQLite,
  httr, jsonlite, quarto
- [Quarto](https://quarto.org) and a LaTeX installation for the PDF report
  (`quarto install tinytex`). The report uses the LaTeX packages `fancyhdr`,
  `lastpage`, `sectsty`, and `needspace`; TinyTeX installs them on first use.
- These files in `data/`. They are not all committed to the repository, so copy
  them from the deployed app or the shared drive:
  - `crosswalk_v2.csv`
  - `NPDES_Forms_Pollutants_1.csv`
  - `dmr_parameters.csv`
  - `statistic_lookup.csv`
  - `pr_rp.sqlite` (built by `refresh_db.R`)

**Run**

```r
shiny::runApp()
```

Set `PR_RP_SQLITE` to point the app at a database file outside `data/`.

## Common tasks

**Rebuild the user guide** after editing `User_Guide.qmd`:

```bash
Rscript build_user_guide.R
```

This renders the HTML and PDF with the version from `VERSION` and copies them to
`www/RPA_User_Guide.html` and `www/RPA_User_Guide.pdf`.

**Check a report change without running the app.** Download a report with
*Include Data in Download* ticked, then:

```bash
Rscript testing/render_example.R path/to/RP_Report_<permit>_<date>.zip out.pdf
```

**Refresh the ICIS-NPDES snapshot.** `refresh_db.R` runs weekly. It reads its
Oracle connection settings from environment variables (`ICIS_USER`, `ICIS_PW`,
`ICIS_DSN`, …), set in `.Renviron` or the scheduler. Do not put credentials in
the script. It pulls permits for every jurisdiction enabled in
`config/jurisdictions.yml` (by `permit_prefixes`) plus VI, so run it from the
repository root. Set `REFRESH_STATES` (e.g. `PR,VI,WA`) to pull a different
list. It runs the criteria update below first and the receiving-water match
last; set `SKIP_WQS_UPDATE=1` or `SKIP_ATTAINS_UPDATE=1` to skip either step.

**Receiving waters from ATTAINS.** When a permit is picked, the app shows each
outfall's receiving water (ATTAINS assessment unit, fresh or marine, designated
uses) under the map and sets the Water Type from it. ICIS does not link outfalls
to assessment units (its state water body code is usually an 8-digit HUC, and
the name is free text), so `update_attains.R` matches each outfall by location:
the unit that contains the point, or the nearest one within 1 km, preferring a
unit whose name agrees with ICIS's receiving water name. Beyond 1 km (up to
5 km) only a unit with an agreeing name counts. Oregon's HUC12 watershed units
are the last choice, and Washington grid units that have no geometry in ATTAINS
(Lake Washington, several bays) are placed from their IDs. Washington's
Columbia and Snake mainstem units have no geometry either; their IDs name the
HUC12 watershed the reach runs through, so they are found through USGS's
Watershed Boundary Dataset and count only when their name agrees with ICIS's
(the map draws that watershed's outline, dashed). Outfalls with no
location in ICIS use the facility location, which `refresh_db.R` takes from
the facility's geocode in ICIS (or one of its outfalls when it has none).
Results go to the `outfall_waters` table in the SQLite file; outfalls
missing from it are matched when the permit is picked. To see how the matching
went, run `Rscript other/attains_match_report.R`.

Each unit's water type, use class and designated uses come from the ATTAINS
assessments, downloaded per state from EPA's Expert Query service (about 30
seconds for all of Region 10 and Puerto Rico) and kept in the `attains_units`
table, refreshed every 90 days. Most states record their use classes as use
names ("Aquatic Life - Core summer salmonid habitat", "Cold Water Aquatic
Life"); only a few fill in ATTAINS's use class field (Puerto Rico's SB and SD,
on 22 of 358 units).

```bash
Rscript update_attains.R          # after refresh_db.R; reuses matches for unmoved outfalls
ATTAINS_FORCE=1 Rscript update_attains.R   # re-download and re-match everything
```

Set `ATTAINS_API_KEY` (or `attains_api_key`) to a free key from
https://api.data.gov/signup, in `.Renviron` for the refresh job. The app reads
the stored tables and needs no key, except as a fallback for a unit missing
from `attains_units`. Without a key the public `DEMO_KEY` is used, which runs
out after a few dozen calls; water types are then guessed from the unit names,
and the table says so. How a matched unit becomes a Water Type is set per
jurisdiction under `attains.water_type_rules` in `config/jurisdictions.yml`
(Region 10: marine, fresh with a drinking water use, fresh; Puerto Rico: the
ATTAINS use class where there is one).

**Outfall and facility locations edited by permit writers.** With *Edit
locations* (under the map) on, a writer can drag outfalls to their discharge
points, and the facility to its location; outfalls are matched again where they
land. Outfalls that ICIS has no location for are drawn at the facility and move
with it, unless someone has placed them. *Save edits* saves all the moves at
once for everyone (or for the session only), and *Cancel* puts them back. Saved
locations go to the `outfall_locations` and `facility_locations` tables of the
sewershed submissions database (PostgreSQL), created by
`db/004_outfall_locations.sql` and `db/005_facility_locations.sql` in the
sewershed_plus repo (run them with that repo's `db/run_sql.R`). Every save adds
a row with the old and new location, the writer's Posit Connect username, the
date and an optional reason; nothing is overwritten. The next user of the
permit sees the outfall or facility at its saved location with "edited by ...
on ...", and *Restore ICIS locations* puts them back (also saved, as a new
row). The code is in `R/location_edits.R`.

The app logs in with the sewershed map's account, from environment variables:
on Posit Connect the same ones the sewershed map uses (`DBNAME`, `HOST`,
`DBPORT`, `DBUSERNAME`, `DBPASSWORD`; optional `DBSCHEMA`), set as secrets in
the content's Vars; locally the `posit_swr_host`, `posit_swr_port`,
`posit_swr_dbname`, `posit_swr_user` and `posit_swr_password` lines of your
`.Renviron`. Without them, or if the database can't be reached, moves last for
the session only. The app needs the `RPostgres` package (install it before
publishing so Posit Publisher includes it).

**Update the water quality criteria.** EPA regenerates its state criteria
spreadsheet as it approves new standards. `update_wqs.R` downloads it, compares
it criterion by criterion with `other/national_wqs.csv`, and, if anything
changed:

- replaces `other/criteria-search-tool-data.xlsx` and `other/national_wqs.csv`
- rebuilds `other/national_crosswalk/` and the generated state crosswalks in
  `data/crosswalks/` (needs Python with pandas, rapidfuzz and openpyxl; set
  `PYTHON` if it isn't on the path)
- appends each change to `data/wqs_changes.csv` and a summary row to
  `data/wqs_updates.csv`

```bash
Rscript update_wqs.R                 # download from EPA
Rscript update_wqs.R downloaded.xlsx # use a file you downloaded
```

`refresh_db.R` runs it too, so it doesn't need ICIS access. Review the result
with `git diff data/crosswalks`, commit, and redeploy. For 90 days after an
update, a jurisdiction with changes shows a *Criteria updated* button on its
page; the full history is in its Settings modal. Puerto Rico's crosswalk is
maintained by hand, so changes to its criteria are logged and flagged but must
be applied to `data/crosswalk_v2.csv` by hand. The script header lists the
other settings.

**Add a state or rebuild the state crosswalks.** State crosswalks in
`data/crosswalks/` are generated from EPA's criteria database (via
`other/national_crosswalk/national_crosswalk.csv`):

```bash
python other/build_state_crosswalks.py            # AK, ID, OR, WA
python other/build_state_crosswalks.py NV AZ      # any other states
```

Then add the state under `jurisdictions` in `config/jurisdictions.yml` with
`enabled: true` and `crosswalk: data/crosswalks/<ST>.csv`. Settings it does not
list (confidence level, water types, ...) come from its EPA region's block.
The build script's header explains which criteria are left out and how
statistics are assigned; review the result against the state's rule before
relying on it.

**Find Region 10 crosswalk gaps.** `Rscript other/region10_dmr_gaps.R` pulls
Region 10 DMR data from ICIS (same credentials as `refresh_db.R`) and ranks the
reported parameters that have no criterion in the state crosswalks. Output goes
to `data/region10_gaps/`; add `--from-cache` to re-tabulate without querying
ICIS again. The script header explains the settings and columns.

**Deploy** to Posit Connect with Posit Publisher. The files to publish are listed
in `.posit/publish/PR_RP_Final-JRR9.toml`. When you add a file the app needs at
run time, add it there too.

## Releasing a new version

1. Update `VERSION`. Use *major.minor.patch*: patch for fixes, minor for new
   features, major for changes to how determinations are made.
2. Add an entry to `CHANGELOG.md`, and to Appendix D of `User_Guide.qmd` when
   users will notice the change.
3. Update the version and *What's new* section of this README.
4. Rebuild the user guide: `Rscript build_user_guide.R`.
5. Commit, tag, and push:

   ```bash
   git tag -a V1.1.0 -m "Version 1.1.0"
   git push origin main V1.1.0
   ```

6. Republish to Posit Connect.
