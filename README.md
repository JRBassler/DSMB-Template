# DSMB Report Template

A **Data and Safety Monitoring Board (DSMB) report** as an R Shiny app: open and
closed (coded or unblinded) report views, a Word report built from the same
tables and figures, a data specification based on CDISC standards, tools that
check a trial's data before a report is made, and a fully simulated example
trial.

It is meant to be **adapted, not just run**. Everything specific to a trial
(arms, outcomes, visit schedule, data versions, column names) is set in plain
spreadsheets and a settings file, so most trials need no R code changes.

## Quick start

Requires R 4.1 or later (tested with 4.3.3). The app uses `shiny`, `bslib`,
`ggplot2`, `DT`, `survival`, `officer`, `flextable`, `ragg`, `markdown`, `zip`,
`jsonlite`, and `yaml`; `robustbase` is optional (it adds the adjusted-boxplot
outlier method). To open the app, from this folder:

```r
shiny::runApp()
```

The tools below need only `yaml`:

```r
Rscript tools/validate_data.R   # check every data version against the specification
Rscript tools/find_outliers.R   # list potential outliers in the latest version
Rscript tools/build_docs.R      # rebuild docs/DATA_DICTIONARY.md from the dictionaries
Rscript tools/find_user_inputs.R  # list every place that needs your input
```

## Using your own data

See **[docs/USING_YOUR_OWN_DATA.md](docs/USING_YOUR_OWN_DATA.md)**, and
**[docs/MAKE_IT_YOURS.md](docs/MAKE_IT_YOURS.md)** for every setting that needs
your input (marked `%USER:SET%`, `%USER:CHECK%` or `%USER:OPTION%` in the files).
In short:

1. Describe your trial in `config/study_config.yml`, `config/arms.csv`,
   `config/sites.csv`, and `config/endpoint_dictionary.csv`.
2. Match your column names and coded values to the template's in
   `config/variable_map.csv` and `config/value_map.csv` (no renaming by hand).
3. Run `Rscript tools/apply_mapping.R <your_folder> <output_folder> <cutoff>`.
   It writes template-ready copies of your files and tells you, in plain
   language, anything that still needs attention.
4. Add anything the template did not plan for (extra baseline characteristics,
   subgroups, outcomes, whole datasets) by adding a row to a dictionary.

**Never commit real trial data to this repository.** Keep your data versions in a
folder outside it; `study_config.yml` accepts full paths.

## What is in this repository

```
DSMB-Template/
├── README.md                    # this file
├── LICENSE                      # MIT License
├── app.R                        # the Shiny app: shiny::runApp()
├── manifest.json                # package list for deployment (rsconnect::writeManifest())
├── modules/                     # one file per tab/report section; module_list.csv turns them on/off
├── config/                      # everything trial-specific (edit these)
│   ├── study_config.yml         #   study facts, data versions, schedules, file names
│   ├── info.md                  #   how-to guide and disclaimers on the Info tab
│   ├── arms.csv                 #   arms (any number)
│   ├── endpoint_dictionary.csv  #   outcomes in the report
│   ├── sites.csv                #   sites, activation dates, enrollment targets
│   ├── dataset_dictionary.csv   #   one row per data file: label, description
│   ├── data_dictionary.csv      #   one row per column (type, allowed values, role, ...)
│   ├── variable_map.csv         #   your column names -> template names
│   └── value_map.csv            #   your coded values -> template values
├── R/
│   ├── settings.R               # report-wide settings (small cells, outlier rule, ...)
│   ├── outliers.R               # outlier functions
│   ├── app_core.R               # loads a data version and applies blinding (one place)
│   ├── app_modules.R            # module system and on-screen drawing
│   ├── app_functions.R          # functions shared by modules (counts, dates, report text)
│   ├── app_options.R            # the Display options panel (right side) for tabs that offer choices
│   ├── app_outcomes.R           # outcome summaries (primary, secondary, exploratory tabs)
│   ├── app_report.R             # Word report, session info, lockfile downloads
│   ├── app_builder.R            # the Report tab: full report or troubleshooting copy with comments
│   └── _disable_autoload.R      # stops Shiny loading R/ by itself (app.R loads it in order)
├── data/                        # the simulated example trial (sim_ = simulated)
│   ├── sim_M03/                 #   month 3 (under-enrolled)
│   ├── sim_M12/                 #   month 12 (enrollment complete)
│   ├── sim_M18/                 #   month 18 (mid follow-up)
│   └── sim_FINAL/               #   study complete
│       └── closed/              #   randomization key (closed report only)
├── tools/
│   ├── validate_data.R          # checks data versions against the specification
│   ├── apply_mapping.R          # converts your files to template-ready files
│   ├── find_outliers.R          # lists potential outliers
│   ├── build_docs.R             # writes docs/DATA_DICTIONARY.md
│   └── find_user_inputs.R       # lists every %USER% marker (your inputs)
├── reports/                     # report text per data version (open, and closed/ kept apart)
├── www/app.css                  # app styling (colours, layout)
├── www/fonts/                   # bundled fonts and their licenses
├── docs/
│   ├── DATA_DICTIONARY.md       # every dataset and column (generated)
│   ├── USING_YOUR_OWN_DATA.md   # step-by-step guide
│   └── MAKE_IT_YOURS.md         # every input the template needs from you
```

## The example trial

One simulated, two-arm, placebo-controlled trial (N = 1,000, four sites, 12-month
enrollment, 12-month follow-up), seen at four data versions. Labels are deliberately
generic (Group A/B, Score A, Biomarker B) so the example implies no disease area.

| Data version | Cutoff | State |
|---|---|---|
| M03 | 2025-04-06 | Under-enrolled: 134 of 1,000 randomized |
| M12 | 2026-01-06 | Enrollment complete; little follow-up yet |
| M18 | 2026-07-06 | Mid follow-up: 337 completed, 587 ongoing |
| FINAL | 2027-02-01 | Study complete: 883 completed, 117 discontinued |

Each data version holds the same files: screening log, subject-level data (`adsl`),
intervention delivery (`adex`), visits (`sv`), adverse events (`adae`),
time-to-event endpoints (`adtte`), questionnaires (`adqs`), laboratory results
(`adlb`), responses (`adrs`), vital signs (`advs`), protocol deviations (`addv`),
and the randomization key in `closed/`. Every column is described in
**[docs/DATA_DICTIONARY.md](docs/DATA_DICTIONARY.md)**.

The data are "clean" by design but realistic: uneven site enrollment, missed
visits, discontinuations, deaths, serious adverse events, protocol deviations,
and a small number of planted statistical outliers for the outlier check to find. The whole trial is
simulated once and then snapshotted at each data date, so later versions are always consistent
with earlier ones. The seed is fixed, so every run gives identical data.

## Standards

Dataset and column names follow the CDISC **SDTM Implementation Guide v3.4**,
**ADaM Implementation Guide v1.3**, and **ADaM OCCDS v1.1**; coded values follow
**CDISC Controlled Terminology** (NCI EVS, 2026-09-25 release). Where the guides
are silent, names follow the validated `random.cdisc.data` R package. The
dictionaries record, for every column, which standard it follows and how that was
verified (the `standard` and `verification` columns of
`config/data_dictionary.csv`, shown in `docs/DATA_DICTIONARY.md`).

## Design principles

- **Declare, don't code.** Trial-specific choices live in `config/` and
  `R/settings.R`, never inside report code.
- **One place for each change.** The guide's "I want to..." table names the
  single file to edit for each common change.
- **Explain every problem.** Each check says what is wrong and how to fix it.
- **Never change the data.** No cleaning, imputing, or removing; outliers are
  flagged for review only.
- **Never guess.** Variable types, roles, and which report a variable may appear
  in are declared by the user.
- **Protect the blind.** Arm assignments live only in `closed/`; without them
  the app produces the open report only.

## References

Methods and guidance are cited where they are used: in the notes under each
table in the app and the Word report, in `config/info.md`, and in the comments
of `R/settings.R`. CDISC documents are available from cdisc.org.

## Fonts

The app's typefaces are bundled in `www/fonts/` so it works offline: Public
Sans (The Public Sans Project Authors) and Source Serif 4, both under
the SIL Open Font License 1.1 (license texts in the same folder). Files were
taken from the Fontsource npm packages.

## License

MIT License; see [LICENSE](LICENSE).
