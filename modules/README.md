# Modules

Each tab of the app (and section of the downloaded report) is one module: one
R file in this folder. `module_list.csv` decides which modules appear.

| Column | Meaning |
|---|---|
| `order` | Position in the app and report (optional modules are O1, O2, ...) |
| `id` | Short name, unique |
| `section` | Menu the tab sits under (modules with the same section are grouped) |
| `title` | Tab and report heading; edit freely |
| `file` | The module's R file in this folder: `mNN_<name>.R`, where NN is its `order` (optional modules: `oNN_<name>.R`) |
| `enabled` | `Y` to show the module, `N` to switch it off |
| `open`, `closed` | `Y` if the module belongs in the open / closed report |
| `in_report` | `Y` to tick it for a full report in the Report tab (`N` = app only, though it can still be ticked there) |

- **Switch a module off:** set `enabled` to `N`.
- **Change the order:** move the rows and renumber `order`, then rename the
  files so each number matches its `order` (and update `file`). The tests
  check that they match.
- **Turn an optional module on:** set `enabled` to `Y`.
- **Write your own:** copy `_template.R` to a new file, fill it in, and add a
  row here. Only two functions are required (`compute` and `report`); the app
  then draws your tables, plots, and text on screen and puts the same content
  in the Word report.
- A module whose data are missing switches itself off and says why; one that
  fails shows a message instead of stopping the app.
- A module can offer display choices (for example, which statistics to show)
  with an `options` entry. They appear in the Display options panel on the
  right of its tab only, reach the module as `cx$opts`, and the Word download
  uses the values on screen. See `_template.R` and `R/app_options.R`; the
  Baseline, outcome, and Outlier review tabs are examples.
- A module with `is_cover = TRUE` (the built-in cover page) becomes the first
  page of the Word report, in place of the plain title.
- Modules receive data already prepared for the chosen report view. In the
  open report there is no treatment assignment in the data at all, so a module
  cannot reveal it by mistake.
