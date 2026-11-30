# Making the template your own

This page lists every place where the template needs your input. Most of it is
in `config/` and `R/settings.R`; you should not need to change the app's code.
For getting your data into the template, see
[USING_YOUR_OWN_DATA.md](USING_YOUR_OWN_DATA.md).

## How inputs are marked

Lines that need a decision carry a marker in a comment, followed by a short
reason:

| Marker | Meaning |
| --- | --- |
| `%USER:SET%` | Must be changed for your trial (the example values are placeholders). |
| `%USER:CHECK%` | A working default. Confirm it against your protocol, statistical analysis plan (SAP), or DSMB charter. |
| `%USER:OPTION%` | Optional. Change it if you want to. |

For example, in `R/settings.R`:

```r
MIN_CELL_SIZE <- 5   # %USER:CHECK% match your DSMB charter's small-cell rule
```

To list them all, run from the DSMB-Template folder:

```
Rscript tools/find_user_inputs.R
```

or, in RStudio, use **Edit > Find in Files** and search for `%USER`. If you add
your own markers, use the same three forms; the tool reports any marker it
cannot read.

## Suggested order

1. **Study details** (`config/study_config.yml`): the `%USER:SET%` lines under
   `study:`, `milestones:`, `enrollment:`, `followup:`,
   `visit_schedule:` and `intervention_contacts:`.
2. **The files that cannot hold markers** (below): study groups, sites, the
   three dictionaries, and the list of tabs.
3. **Your data**: one folder per data version, listed under `data_versions:` in
   `study_config.yml`. Check each one with `Rscript tools/validate_data.R`
   (or the app's Data checks tab).
4. **Trial decisions**: the `%USER:CHECK%` lines, such as the small-cell rule,
   p-values, the ordinal test, the outlier rule, and the definitions of a
   related and a severe adverse event.
5. **Report text** for each report: copy `reports/_template/` to
   `reports/<version id>/` and write the text marked `%USER:SET%`.
6. **Look and options**: the `%USER:OPTION%` lines (colours, defaults for the
   Display options panels, figure size, page breaks).
7. **Before sharing the app**: set `SHOW_PLANNED_MODULES <- FALSE` in
   `R/settings.R`, and have the confidentiality notice approved.

## Files that cannot hold markers

CSV files have no comments, so their inputs are listed here.

| File | What to fill in |
| --- | --- |
| `config/arms.csv` | One row per study group: code (`ARMCD`), name (`ARM`), the coded label used in the coded closed view (`ARMCODED`), display order, the reference group (`REFFL = Y`), and the allocation ratio. |
| `config/sites.csv` | One row per site: id, name, activation and closure dates, and enrollment target. |
| `config/dataset_dictionary.csv` | One row per data file: its label, what one row is, and whether it is required. |
| `config/data_dictionary.csv` | One row per column of each data file: type, whether required, allowed values and labels, units, role (e.g. `BASELINE` for the baseline table), and report (`CLOSED` columns never reach the open report). Labels appear in table titles: give stratification factors (`STRAT1R`, ...) their real names, e.g. "Disease severity at screening". |
| `config/endpoint_dictionary.csv` | One row per outcome: its file and code, type (`tte`, `continuous`, `binary`, `categorical`, `ordinal`), level (`PRIMARY`, `SECONDARY`, `EXPLORATORY`), visits, and, for ordinal outcomes, the categories in order. |
| `config/variable_map.csv`, `config/value_map.csv` | Only if your column names or coded values differ from the template's: see `tools/apply_mapping.R`. |
| `modules/module_list.csv` | Which tabs appear (`enabled`), in which report views (`open`, `closed`), and which are in the full Word report (`in_report`). |
| `config/info.md` | The how-to guide and disclaimers on the Info tab (Markdown). |

`Rscript tools/build_docs.R` turns the dictionaries into
[DATA_DICTIONARY.md](DATA_DICTIONARY.md), a readable view for GitHub.

## Every marked line

This list is written by `Rscript tools/find_user_inputs.R --update-docs`.
Run that again after adding or removing markers.

<!-- BEGIN USER INPUTS (generated; do not edit by hand) -->

### Must change (`%USER:SET%`, 31)

| File | Line | Item | Why |
| --- | --- | --- | --- |
| `R/settings.R` | 15 | `REPORT_DATA_VERSION` | id of the data version this report covers |
| `config/study_config.yml` | 8 | `id` | short study id (top bar and report) |
| `config/study_config.yml` | 9 | `title` | full study title |
| `config/study_config.yml` | 10 | `design` | study design |
| `config/study_config.yml` | 11 | `sponsor` | sponsor or funder |
| `config/study_config.yml` | 12 | `dsmb_chair` | DSMB chair, printed on the cover (optional) |
| `config/study_config.yml` | 13 | `protocol_version` | current protocol version |
| `config/study_config.yml` | 15 | `protocol_number` | protocol number |
| `config/study_config.yml` | 16 | `grant_number` | funder award number, if any |
| `config/study_config.yml` | 17 | `principal_investigator` | principal investigator(s) |
| `config/study_config.yml` | 18 | `enrollment_definition` | the protocol's definition of enrolled |
| `config/study_config.yml` | 19 | `intervention_duration` | intervention length and schedule |
| `config/study_config.yml` | 43 | `milestones` | planned dates for the protocol synopsis |
| `config/study_config.yml` | 56 | `target_n` | planned number randomized |
| `config/study_config.yml` | 57 | `start_date` | first randomization |
| `config/study_config.yml` | 58 | `planned_months` | planned enrollment period |
| `config/study_config.yml` | 61 | `months_per_participant` | planned follow-up per participant |
| `config/study_config.yml` | 69 | `data_versions` | one entry per report: dates, folders, report text |
| `config/study_config.yml` | 77 | `prepared_by` | your name |
| `config/study_config.yml` | 85 | `prepared_by` | your name |
| `config/study_config.yml` | 93 | `prepared_by` | your name |
| `config/study_config.yml` | 101 | `prepared_by` | your name |
| `config/study_config.yml` | 121 | `dictionaries` | fill in these files for your trial (see docs/MAKE_IT_YOURS.md) |
| `config/study_config.yml` | 133 | `visit_schedule` | planned visits and windows |
| `config/study_config.yml` | 141 | `intervention_contacts` | planned intervention contacts and windows |
| `reports/_template/closed/closed.yml` | 5 | `closed_summary` | summary of the closed-session report |
| `reports/_template/closed/closed.yml` | 6 | `safety_comments` | comments on safety results by arm |
| `reports/_template/closed/closed.yml` | 7 | `efficacy_comments` | comments on efficacy results by arm, if reviewed |
| `reports/_template/closed/closed.yml` | 8 | `notes_for_board` | anything else the DSMB should consider |
| `reports/_template/open.yml` | 9 | `milestone_comments` | explain any change since the last report |
| `reports/_template/open.yml` | 23 | `executive_summary` | written by the study team for each report |

### Check (`%USER:CHECK%`, 14)

| File | Line | Item | Why |
| --- | --- | --- | --- |
| `R/settings.R` | 22 | `MIN_CELL_SIZE` | match your DSMB charter's small-cell rule |
| `R/settings.R` | 27 | `OPEN_GROUP_BY` | column the open report is broken down by ("" for none) |
| `R/settings.R` | 42 | `SHOW_P_VALUES` | show p-values only if your charter or SAP calls for them |
| `R/settings.R` | 53 | `ORDINAL_TEST` | the test named in your SAP: "cmh" or "chisq" |
| `R/settings.R` | 85 | `OUTLIER_METHOD` | the rule in your data management plan: "modz", "tukey" or "adjbox" |
| `R/settings.R` | 91 | `OUTLIER_CUTOFF` | cutoff for each method |
| `R/settings.R` | 110 | `SHOW_PLANNED_MODULES` | set FALSE before sharing the app |
| `config/study_config.yml` | 26 | `info_file` | edit config/info.md: the how-to guide and disclaimers |
| `config/study_config.yml` | 27 | `confidentiality_notice` | have your DSMB or IRB approve this wording |
| `config/study_config.yml` | 107 | `files` | your data file names; delete lines for files you do not have |
| `config/study_config.yml` | 150 | `related_values` | AEREL values that count as related |
| `config/study_config.yml` | 151 | `severe_values` | AESEV values that count as severe |
| `config/study_config.yml` | 152 | `severe_grade` | AETOXGR at or above this counts as severe |
| `config/study_config.yml` | 155 | `censor_codes` | descriptions of your CNSR codes |

### Optional (`%USER:OPTION%`, 27)

| File | Line | Item | Why |
| --- | --- | --- | --- |
| `R/app_functions.R` | 196 | `DSMB_COLOURS` | plot colours, in order of use |
| `R/settings.R` | 33 | `OUTCOME_BY_SITE` | also show each outcome by site |
| `R/settings.R` | 34 | `OUTCOME_BY_GROUP` | closed report only: also show by study group |
| `R/settings.R` | 48 | `TTE_CURVE` | "km" or "cif" |
| `R/settings.R` | 57 | `BASELINE_BY_SITE` | also show the table by site |
| `R/settings.R` | 58 | `BASELINE_NUMERIC` | numbers: "both", "mean" (mean (SD)), or "median" (median (Q1, Q3)) |
| `R/settings.R` | 59 | `BASELINE_RANGE` | also show min to max for numbers |
| `R/settings.R` | 60 | `BASELINE_MISSING` | show a Missing row when values are missing |
| `R/settings.R` | 65 | `ENROLL_RATE_DAYS` | days of recent enrollment used to project the end date |
| `R/settings.R` | 99 | `OUTLIER_MIN_N` | smallest group that is checked |
| `R/settings.R` | 103 | `OUTLIER_VARIABLE` | "all", or one variable (e.g. "BMIBL", "SYSBP") |
| `R/settings.R` | 104 | `OUTLIER_SCALE_MODE` | "dictionary" (OUTLIER_SCALE per parameter), "linear", or "log" |
| `R/settings.R` | 113 | `REPORT_FIG_WIDTH` | figure width in the Word report (inches) |
| `R/settings.R` | 114 | `REPORT_FIG_HEIGHT` | figure height in the Word report (inches) |
| `R/settings.R` | 121 | `REPORT_PAGE_BREAKS` | "section", "item" or "none" |
| `app.R` | 54 | `version = 5, bg = "#F3F5F8", fg = "#1...` | colours; keep in step with www/app.css |
| `app.R` | 59 | `view_descriptions` | wording under each report view in the sidebar |
| `app.R` | 94 | `id = "nav", fillable = FALSE, bg = "#...` | top bar colour (bg) |
| `config/study_config.yml` | 24 | `title` | title in the top bar |
| `config/study_config.yml` | 129 | `strata` | stratification columns in adsl (optional Randomization balance tab) |
| `modules/_template.R` | 4 | `(see the comment)` | to add your own tab, copy this file and fill in each part |
| `reports/_template/open.yml` | 32 | `module_descriptions` | replace a tab's one-line description |
| `www/app.css` | 29 | `--ink` | text and top bar colour |
| `www/app.css` | 35 | `--open` | open-report accent (on the top bar and banner) |
| `www/app.css` | 37 | `--open-ink` | open-report links and icons |
| `www/app.css` | 39 | `--open-fill` | open-report buttons and tick boxes |
| `www/app.css` | 41 | `--closed` | closed-view accent (keep it distinct from the open one) |

<!-- END USER INPUTS -->
