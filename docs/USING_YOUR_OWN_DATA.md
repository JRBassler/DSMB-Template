# Using your own data

This template is meant to be run on **your** trial's data. You should not need to
change any R code to do that. Everything trial-specific lives in plain files in
`config/` that you can edit in Excel or any text editor, and the tools in `tools/`
check your work and tell you, in plain language, what to fix.

## Contents

1. [What the template expects](#1-what-the-template-expects)
2. [Step by step](#2-step-by-step)
3. [I want to... (quick reference)](#3-i-want-to-quick-reference)
4. [Adding things the template did not plan for](#4-adding-things-the-template-did-not-plan-for)
5. [Naming rules for new columns and outcomes](#5-naming-rules-for-new-columns-and-outcomes)
6. [Messages you may see and what to do](#6-messages-you-may-see-and-what-to-do)
7. [What the template never does](#7-what-the-template-never-does)

## 1. What the template expects

- **Clean data.** The template reports on data; it does not clean them. Run your
  usual data management first.
- **One folder per data version.** Each DSMB report uses one folder holding that
  version's CSV files (see `data/sim_FINAL/` for a complete example; folders starting with `sim_` hold simulated data).
- **CSV files with one row per thing.** One row per participant (`adsl.csv`),
  per adverse event (`adae.csv`), per participant per visit per measurement
  (`adlb.csv`, `advs.csv`, ...). The [data dictionary](DATA_DICTIONARY.md)
  lists every file and column.
- **Dates as `YYYY-MM-DD`.** If yours are written another way, the mapping step
  converts them (step 4).
- **The randomization key kept apart.** Arm assignments go in
  `closed/randomization_key.csv`. Without that file only the open (pooled)
  report is produced, so the open report can never reveal assignments.
- **Only what you have.** Most files and columns are optional. If a file is
  missing, the report sections that need it are switched off and the checks say
  so. The data dictionary marks each column **Required**, **Conditional**
  (required only in a stated situation), or **Optional**.

> **Keep real trial data out of the repository.** Store your data versions outside
> this folder (paths in `study_config.yml` can be full paths, e.g.
> `C:/Trials/MyTrial/cut_2026_03`), so they can never be committed or shared by
> accident. As a safety net, the repository's `.gitignore` shares only the
> simulated example inside `data/` (folders starting with `sim_`); any other
> folder you create there is ignored by git.

## 2. Step by step

**Step 1. Describe the trial** in `config/study_config.yml`:

- study facts for the report cover: ID, title, protocol number, grant number,
  principal investigator, enrollment definition, intervention duration;
- target enrollment and dates, and the planned milestones (target enrollment
  end, last visit, database lock, primary analysis, closeout). Actual dates the
  data can show (first screening, first randomization, enrollment end, last
  visit) are calculated for you;
- the data versions: one entry per DSMB report, with its data-as-of date, data folder,
  report-text folder, report date, meeting date, and who prepared it;
- the visit schedule, the planned intervention contacts, the stratification
  columns, and the file names.

Every entry is commented, and the example values describe the simulated trial.

**Step 2. List the arms and sites.** In `config/arms.csv`: one row per arm
with a code (`ARMCD`), a name, the coded label used in the closed report
(`Group A`, `Group B`, ...), display order, which arm is the reference, and the
allocation ratio. Any number of arms works. In `config/sites.csv`: one row per
site with its code (`SITEID`), name, activation date, closure date (if closed),
and enrollment target. In `config/dataset_dictionary.csv`: one row per data
file, with the **label** the app and report use for it (e.g. "Adverse events"),
what one row represents, and a short description. Every file listed under
`files:` needs a label.

**Step 3. List the outcomes** in `config/endpoint_dictionary.csv`: one row per
outcome (see [4c](#4c-a-new-outcome)). Delete the example rows you do not need.

**Step 4. Match your column names** in `config/variable_map.csv`. It already
lists every template column. In `your_variable`, type the name of **your**
column that holds the same information; leave it blank if your column already
has the template name, or if you do not have it.

| dataset | variable | ... | your_variable | your_date_format |
|---|---|---|---|---|
| `*` | `USUBJID` | | `participant_id` | |
| adsl | `SEX` | | `gender` | |
| adsl | `RANDDT` | | `rand_date` | `%m/%d/%Y` |
| advs | `AVAL` | | `value` | |

- Use dataset `*` for a column that appears in every file under the same name
  (usually the participant ID). You can add rows like this one.
- For dates not written as `YYYY-MM-DD`, give the format in `your_date_format`:
  `%m/%d/%Y` for 03/27/2025, `%d%b%Y` for 27MAR2025, `%Y%m%d` for 20250327.

**Step 5. Match your values** in `config/value_map.csv`, only where your coded
values differ from the template's allowed values (listed in the data
dictionary). One row per value:

| dataset | variable | your_value | template_value |
|---|---|---|---|
| adsl | SEX | Female | F |
| adsl | SEX | Male | M |
| advs | PARAMCD | sbp | SYSBP |

**Step 6. Run the mapping.** From the `DSMB-Template` folder:

```
Rscript tools/apply_mapping.R  <your_folder>  <output_folder>  <data_as_of>
```

It reads your files (never changing them), writes template-ready copies to
`<output_folder>`, and prints what it renamed, converted, and recoded, anything
it could not find, the columns it kept but the app will not use, and the result
of the full data check. Example output:

```
adsl.csv
  [renamed] gender -> SEX
  [dates] RANDDT converted from %m/%d/%Y to YYYY-MM-DD
  [recoded] SEX: 1000 value(s) recoded using value_map.csv
  [extra] Kept but not used by the app (not in data_dictionary.csv): insurance.
          Add a row to the data dictionary to use one.

== Data check (cutoff 2027-02-01)
All checks passed. Point a data version in study_config.yml at <output_folder>
```

**Step 7. Fix and repeat.** Most messages are fixed in `variable_map.csv` or
`value_map.csv`; section 6 lists the common ones. Re-run until the check passes,
then point the data version's `folder:` in `study_config.yml` at the output folder.

**Step 8. Re-check any time** with `Rscript tools/validate_data.R`, which checks
every data version in `study_config.yml` and confirms each later version is consistent
with the earlier one (same participants, no events silently changed).

Your two map files are reused for every later data version, so steps 4 and 5 are
done once per trial.

**Writing the report text.** The numbers are calculated; the words are yours.
Each report's text (overview since the last meeting, stopping rules, comments
on changed milestones, actions taken on deviations, protocol changes) is in
`reports/<version>/open.yml`, with closed-report text kept separately in
`reports/<version>/closed/closed.yml`. Start the first report from
`reports/_template/`; start each later one from a copy of the previous
report's folder and edit only what changed. See `reports/README.md`.

## 3. I want to... (quick reference)

| I want to... | Edit this | See |
|---|---|---|
| Use my own column names | `config/variable_map.csv` | Step 4 |
| Use my own coded values (e.g. `Male` for `M`) | `config/value_map.csv` | Step 5 |
| Convert dates written another way | `your_date_format` in `config/variable_map.csv` | Step 4 |
| Add a characteristic to the baseline table | `adsl.csv` + one row in `config/data_dictionary.csv` (role `BASELINE`) | [4a](#4a-a-baseline-characteristic) |
| Split results by a subgroup | One row in `config/data_dictionary.csv` (role `SUBGROUP`) | [4b](#4b-a-subgroup) |
| Add an outcome | Records in a measurement file + one row in `config/endpoint_dictionary.csv` | [4c](#4c-a-new-outcome) |
| Check a skewed outcome for outliers on the log scale | `OUTLIER_SCALE = LOG` in `config/endpoint_dictionary.csv` | [4c](#4c-a-new-outcome) |
| Keep a variable out of the open report | `report = CLOSED` in `config/data_dictionary.csv` | [4d](#4d-a-variable-that-could-reveal-treatment-assignment) |
| Show labels for coded values (1 = Private, ...) | `value_labels` in `config/data_dictionary.csv` | [4e](#4e-coded-values-that-need-labels) |
| Add a whole new kind of data | `files:` in `study_config.yml` + rows in both dictionaries | [4f](#4f-a-whole-new-dataset) |
| Use a different visit schedule | `visit_schedule:` in `study_config.yml` | [4g](#4g-a-different-schedule-or-number-of-arms) |
| Have three or more arms | `config/arms.csv` | [4g](#4g-a-different-schedule-or-number-of-arms) |
| Change cover-page facts or milestone dates | `study:` and `milestones:` in `config/study_config.yml` | Step 1 |
| Add a site or change its activation date | `config/sites.csv` | Step 2 |
| Write or update a report's text | `reports/<version>/open.yml` (closed: `reports/<version>/closed/closed.yml`) | End of section 2 |
| Group the open report by something other than site | `OPEN_GROUP_BY` in `R/settings.R` | |
| Choose which data version the report uses | `REPORT_DATA_VERSION` in `R/settings.R` | |
| Change the small-cell threshold (default 5) | `MIN_CELL_SIZE` in `R/settings.R` | |
| Switch a report section (tab) off or on | `enabled` in `modules/module_list.csv` | `modules/README.md` |
| Write my own report section | Copy `modules/_template.R`, add a row to `modules/module_list.csv` | `modules/README.md` |
| Name a data file in the app and report | `label` in `config/dataset_dictionary.csv` | Step 2 |
| Change the confidentiality notice or app title | `app:` in `config/study_config.yml` | |
| Change the how-to guide and disclaimers on the Info tab | `config/info.md` (Markdown) | |
| Record a milestone once it happens (database lock, ...) | `actual_` dates under `milestones:` in `config/study_config.yml` | |
| Add comments to the protocol synopsis | `milestone_comments:` in `reports/<version>/open.yml` | |
| Write the executive summary | `executive_summary:` in `reports/<version>/open.yml` | |
| Show outcomes by site or by study group | Outcome display panel (right side of the outcome tabs); defaults `OUTCOME_BY_SITE`, `OUTCOME_BY_GROUP` in `R/settings.R` | [4c](#4c-a-new-outcome) |
| Show p-values for outcomes | Outcome display panel; default `SHOW_P_VALUES` in `R/settings.R` (off) | [4c](#4c-a-new-outcome) |
| Draw time-to-event outcomes as cumulative incidence instead of Kaplan-Meier | Outcome display panel; default `TTE_CURVE` in `R/settings.R` (`"km"`) | [4c](#4c-a-new-outcome) |
| Use Pearson chi-square instead of CMH for ordered outcomes | `ORDINAL_TEST` in `R/settings.R` | [4c](#4c-a-new-outcome) |
| Set the enrollment plan used in the Enrollment tab | `enrollment:` and `target_enrollment_end` in `config/study_config.yml`; site targets in `config/sites.csv` | |
| Change which visits count as due | `visit_schedule:` (target day and window) in `config/study_config.yml` | |
| Show randomization balance by site and stratum (closed views) | Set `enabled` to `Y` for the optional `randomization` row in `modules/module_list.csv`; the strata are `strata:` in `config/study_config.yml` | |
| Change the outlier rule or cutoff | Display options panel on the Outlier review tab; defaults `OUTLIER_METHOD`, `OUTLIER_CUTOFF` in `R/settings.R` | |
| Choose what the Outlier review tab shows first (one variable or all; log or original scale) | `OUTLIER_VARIABLE`, `OUTLIER_SCALE_MODE` in `R/settings.R` | |
| Hide the baseline table by site, or show only mean (SD) or only median (Q1, Q3) | Display options panel on the Baseline tab; defaults `BASELINE_BY_SITE`, `BASELINE_NUMERIC`, `BASELINE_RANGE`, `BASELINE_MISSING` in `R/settings.R` | |
| Give your own module display choices | `options` in the module file (`modules/_template.R`, `R/app_options.R`) | |

## 4. Adding things the template did not plan for

The template never needs to know about a variable in advance; it needs it to be
**declared**. A column in your data that is not in a dictionary is kept but
not shown, and the checks list it so you can decide. Declaring it is one row in
a spreadsheet.

### 4a. A baseline characteristic

Add the column to `adsl.csv`, then one row to `config/data_dictionary.csv`:

| dataset | file | variable | label | type | core | role | report | values | units | description |
|---|---|---|---|---|---|---|---|---|---|---|
| adsl | adsl.csv | `INSCAT` | Insurance Category | character | Optional | BASELINE | BOTH | `PRIVATE\|PUBLIC\|NONE` | | Insurance at enrollment. |

- `type` decides the summary: `numeric` gets mean (SD) and median (IQR);
  `character` gets counts and percentages. It is always declared, never guessed:
  a column coded 1/2/3 could be a category or a number.
- `values` (optional) lists the allowed values, separated by `|`, in the order
  the table should show them. Values not in the list are reported by the check.
- Leave `condition`, `value_labels`, `standard`, and `verification` blank if
  they do not apply.

### 4b. A subgroup

Give a categorical ADSL column the role `SUBGROUP` (or `BASELINE|SUBGROUP` for
both). Subgroups must be categorical: to split by a continuous variable such as
age, add your own grouped column (e.g. `AGEGR1` with values `<65|>=65`) and use
that. Derived variables are always yours to create; the template does not
derive them.

### 4c. A new outcome

1. Put the records in a measurement file with the same layout as the example
   (`adlb.csv`, `advs.csv`, `adqs.csv`, `adrs.csv`, or `adtte.csv` for
   time-to-event): one row per participant per visit, with `USUBJID`,
   `PARAMCD`, `AVISITN` (a visit number from `visit_schedule`), `ADT`, and
   `AVAL` (or `AVALC` for categories), plus `ABLFL = Y` on the baseline record.
2. Add one row to `config/endpoint_dictionary.csv`:

| SOURCE | PARAMCD | PARAM | TYPE | UNIT | SECTION | LEVEL | DIRECT | VISITS | ORDER | OUTLIER_SCALE | CATEGORIES |
|---|---|---|---|---|---|---|---|---|---|---|---|
| advs | `WEIGHT` | Weight | continuous | kg | Safety | SAFETY | | `0\|3\|6\|12` | 5 | | |
| adlb | `CRP` | C-reactive protein | continuous | mg/L | Efficacy | EXPLORATORY | lower_better | `0\|6\|12` | 4 | LOG | |
| adrs | `PAIN` | Pain level | ordinal | | Efficacy | SECONDARY | lower_better | `3\|6\|12` | 7 | | `NONE\|MILD\|MODERATE\|SEVERE` |

- `TYPE`: `tte` (time to event), `continuous`, `binary`, `categorical`
  (unordered categories), or `ordinal` (ordered categories). See "What each
  outcome type shows" below.
- `CATEGORIES`: the `AVALC` values in display order, lowest to highest for
  `ordinal` outcomes (the order the Cochran-Mantel-Haenszel test uses).
- `LEVEL`: `PRIMARY`, `SECONDARY`, `EXPLORATORY`, or `SAFETY`, as in your
  protocol. Primary, secondary and exploratory outcomes each have their own
  tab; `EXPLORATORY` outcomes get descriptive summaries only (no comparisons
  and no p-values).
- `VISITS`: when the outcome is assessed, so the report can count missing
  values. Baseline and change from baseline come from the `ABLFL = Y` record.
- `OUTLIER_SCALE = LOG` checks a right-skewed outcome (many lab values) for
  outliers on the log scale.

**What each outcome type shows** (R/app_outcomes.R). Every outcome is shown
for all participants; switch on "By site" and, in the closed report,
"By study group" in the Outcome display panel on the right of the outcome tabs
(defaults in `R/settings.R`). The panel appears only on the outcome tabs and can
be collapsed to a narrow tab; downloads use the same choices:

| TYPE | Tables and plots | Test across sites or groups (only with "Show p-values") | Closed report, by study group |
|---|---|---|---|
| tte | Summary with Kaplan-Meier median; a Kaplan-Meier or a cumulative incidence curve ("Time-to-event curve" in the Outcome display panel) with the number at risk lined up under the time axis | Log-rank | Hazard ratio (Cox), with a log-rank p-value for each group against the reference |
| continuous | n, mean, SD, median, IQR by visit; violin plots; mean with 95% CI by visit (2+ visits) | Welch t-test (2 groups) or one-way linear model F test (3+) | Difference in mean change from baseline, with the Welch t-test p-value |
| binary, categorical | Counts and percentages by visit; percentage with 95% CI by visit (2+ visits) | Pearson chi-square | Risk difference (binary) |
| ordinal | As categorical | Cochran-Mantel-Haenszel mean score (or Pearson chi-square: `ORDINAL_TEST`) | - |

P-values are off by default and are nominal (not adjusted for repeated looks
or multiple outcomes). They are added to tables that are already shown, never
as tables of their own: a p-value column in the comparison table when there
is one (closed report, by study group), otherwise a p-value column in the
summary table, on the Kaplan-Meier median row (tte), each visit's mean row
(continuous), or each visit's first row (categorical). Exploratory outcomes
are never compared between groups and never get p-values.

If your data have one column per visit (wide), reshape them to one row per visit
first. For example, with the tidyr package:

```r
library(tidyr)
long <- pivot_longer(wide, cols = c(crp_v0, crp_v6, crp_v12),
                     names_to = "AVISITN", names_prefix = "crp_v", values_to = "AVAL")
long$PARAMCD <- "CRP"
long$ABLFL   <- ifelse(long$AVISITN == "0", "Y", NA)
```

### 4d. A variable that could reveal treatment assignment

Some variables can unblind a reader, for example a laboratory value that only
the intervention changes. Set `report` to `CLOSED` for that variable in
`config/data_dictionary.csv` and it will never appear in the open report. You
decide this; the template never guesses.

### 4e. Coded values that need labels

Only if your data hold codes rather than readable values: list the codes in
`values` and their labels in `value_labels`, in the same order:

| variable | values | value_labels |
|---|---|---|
| `INSCAT` | `1\|2\|3` | `Private\|Public\|None` |

Data that already hold readable values leave `value_labels` blank.

### 4f. A whole new dataset

For example, ECGs or concomitant medications:

1. Add a line under `files:` in `study_config.yml`, e.g. `adeg: adeg.csv`.
2. Add one row per column to `config/data_dictionary.csv`, and one row
   describing the file to `config/dataset_dictionary.csv`.
3. If it holds outcomes in the measurement layout, add them to the endpoint
   dictionary (section 4c) and they are reported like any other outcome. Other
   kinds of data will need a report module; the app is being built so a new
   module can be added without changing the others.

The check tells you if a listed file has no dictionary rows, or if an outcome
points at a file that is not listed.

### 4g. A different schedule or number of arms

Visits, intervention contacts, and their windows are listed in
`study_config.yml`; nothing assumes months 3, 6, and 12. Arms are rows in
`config/arms.csv`; nothing assumes two.

## 5. Naming rules for new columns and outcomes

New names should follow the CDISC ADaM conventions the template uses (ADaMIG
v1.3, section 3.1.1), so your files stay compatible with standard tools:

- Column names and `PARAMCD` values: at most 8 characters, start with a letter,
  only `A-Z`, `0-9`, and `_` (the check enforces this for `PARAMCD`).
- Labels: at most 40 characters.
- Common endings: `FL` for Y/N flags (`SAFFL`), `BL` for baseline values
  (`BMIBL`), `GR1` for groupings (`AGEGR1`), `DT` for dates (`RANDDT`).
- Do not reuse a CDISC name for something else. A column named like a standard
  variable must keep that variable's meaning and values.

## 6. Messages you may see and what to do

| Message | What it means | What to do |
|---|---|---|
| `Missing column X` | A required column is not in the file | Map your column to `X` in `variable_map.csv`, or add it |
| `X is blank` | A required column has empty cells | Fill them in your source data |
| `X has values not in dictionary: ...` | A value is not in the allowed list | Recode it in `value_map.csv`, or add the value to `values` if it is a legitimate new one |
| `X has non-ISO dates` | Dates are not `YYYY-MM-DD` | Set `your_date_format` in `variable_map.csv` |
| `X has dates after the data date` | The data contain records dated after the version's cutoff | Check the data date in `study_config.yml`, or filter your extract |
| `VISITNUM not in visit schedule` or `AVISITN not in visit schedule` | A visit number is not in `visit_schedule` | Add the visit to `study_config.yml`, or recode the visit number |
| `No label for: ...` | A data file has no label in the dataset dictionary | Add a row with a label to `config/dataset_dictionary.csv` |
| `SITEID not in config/sites.csv` | A site in your data is not listed | Add it to `config/sites.csv` |
| `... is before the site's activation date` | A consent or randomization date precedes the site's `ACTIVDT` | Correct the activation date in `config/sites.csv`, or the record |
| `RFICDT (consent) is after ...` | Consent is dated after screening or randomization | Check the dates in your source data |
| `... cannot be read ... (check indentation and quotes)` | A report-text file has a YAML typo | Compare with `reports/_template/` |
| `PARAMCD not in endpoint dictionary for this dataset` | A measurement file holds an outcome code that is not declared | Add the outcome to `endpoint_dictionary.csv` (section 4c), or recode it in `value_map.csv` |
| `No rows in data_dictionary.csv for ...` | A file listed in `files:` is not described | Add one dictionary row per column (section 4f) |
| `SOURCE not listed under files:` | An outcome points at a file that is not listed | Add the file under `files:`, or correct `SOURCE` |
| `PARAMCD must be at most 8 characters...` | An outcome code breaks the naming rule | Shorten it (section 5) |
| `Kept but not used by the app: ...` | Your file has columns the template does not know | Nothing, or declare them (section 4) |
| `Not enough data` (outlier check) | Too few values at that visit to judge | Nothing; it is checked once more data arrive |

## 7. What the template never does

- **Change your data.** Mapping writes new copies; your files are read only.
- **Remove, impute, or "fix" values.** Outliers are flagged for review, never
  changed.
- **Guess.** Types, roles, which report a variable belongs in, and derived
  variables are always declared by you.
- **Unblind the open report.** Arm assignments are read only from
  `closed/randomization_key.csv`, and only for the closed report.
