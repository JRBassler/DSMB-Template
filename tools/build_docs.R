# =============================================================================
# build_docs.R - write docs/DATA_DICTIONARY.md from the CSV dictionaries.
#
# The CSV files in config/ are the single source of truth; this page is a
# readable view of them for GitHub. Re-run after editing any dictionary:
#
#   Rscript tools/build_docs.R
# =============================================================================
# Read the three dictionaries as text, with blanks instead of NA
cfg <- yaml::read_yaml("config/study_config.yml")
# rd(): read a dictionary CSV as text, keeping blanks
rd  <- function(p) utils::read.csv(p, colClasses = "character", na.strings = NULL, check.names = FALSE)
dd  <- rd(cfg$dictionaries$data)
ds  <- rd(if (is.null(cfg$dictionaries$datasets)) "config/dataset_dictionary.csv" else cfg$dictionaries$datasets)
ep  <- rd(cfg$dictionaries$endpoints)
for (x in c("dd", "ds", "ep")) { y <- get(x); y[is.na(y)] <- ""; assign(x, y) }

# esc(): make text safe for a Markdown table cell
esc  <- function(s) gsub("|", "\\|", gsub("\n", " ", s), fixed = TRUE)
# vals(): allowed values, with their labels, as `code` = label
vals <- function(v, l) {
  if (!nzchar(v)) return("")
  v <- strsplit(v, "|", fixed = TRUE)[[1]]
  if (nzchar(l)) { l <- strsplit(l, "|", fixed = TRUE)[[1]]; v <- paste0(v, " = ", l) }
  paste0("`", v, "`", collapse = ", ")
}
# anchor(): the GitHub link anchor for a heading
anchor <- function(s) gsub("[^a-z0-9 -]", "", tolower(s)) |> gsub(pattern = " ", replacement = "-")
# row(): one Markdown table row
row <- function(...) paste0("| ", paste(..., sep = " | "), " |")

# The page, built line by line: an introduction, the list of data
# files, the data versions in the example, one table per file, and the
# outcomes
out <- c(
  "# Data dictionary",
  "",
  "> Generated from `config/dataset_dictionary.csv`, `config/data_dictionary.csv`, and",
  "> `config/endpoint_dictionary.csv` by `tools/build_docs.R`. Edit those files, not this page.",
  "> The CSV files also record the CDISC standard each variable follows and how it was verified.",
  "",
  "Names follow the CDISC SDTM Implementation Guide v3.4, the ADaM Implementation Guide v1.3, and",
  "ADaM OCCDS v1.1; coded values follow CDISC Controlled Terminology (2026-09-25 release).",
  "**Required** columns must be present and filled in; **Conditional** columns are required only",
  "in the situation shown; **Optional** columns may be left out.",
  "",
  "## Datasets",
  "",
  row("Dataset", "File", "One row per", "Needed?", "Changes each data version?", "Standard"),
  row("---", "---", "---", "---", "---", "---"))
for (i in seq_len(nrow(ds)))
  out <- c(out, row(sprintf("[%s](#%s)", ds$label[i], anchor(ds$label[i])), paste0("`", ds$file[i], "`"),
                    ds$one_row_per[i], ds$core[i], ifelse(ds$changes_by_version[i] == "Y", "Yes", "No (in `config/`)"), ds$standard[i]))

out <- c(out, "", "## Data versions in the example", "",
         "Each data version is a folder holding that version's files. The example is one simulated trial seen at four dates.", "",
         row("Version", "Label", "Data as of", "Folder"), row("---", "---", "---", "---"))
# One row per data version listed in study_config.yml
for (ver in cfg$data_versions) out <- c(out, row(ver$id, ver$label, ver$data_as_of, paste0("`", ver$folder, "`")))

for (i in seq_len(nrow(ds))) {
  # One section per data file: its columns, with when each is needed,
  # allowed values, units, role, and report
  v <- dd[dd$dataset == ds$dataset[i], ]
  out <- c(out, "", paste("##", ds$label[i]), "",
           sprintf("`%s` | one row per %s | %s", ds$file[i], tolower(ds$one_row_per[i]), ds$standard[i]), "",
           ds$description[i], "",
           row("Variable", "Label", "Type", "Needed?", "Allowed values", "Units", "Description"),
           row("---", "---", "---", "---", "---", "---", "---"))
  for (k in seq_len(nrow(v))) {
    need <- v$core[k]; if (nzchar(v$condition[k])) need <- paste0(need, ": ", tolower(substr(v$condition[k], 1, 1)), substring(v$condition[k], 2))
    extra <- c(if (nzchar(v$role[k])) paste0("Role: ", gsub("|", ", ", v$role[k], fixed = TRUE)),
               if (v$report[k] != "BOTH" && nzchar(v$report[k])) paste0("Report: ", v$report[k], " only"))
    desc <- paste(c(v$description[k], if (length(extra)) paste0("*", paste(extra, collapse = "; "), "*")), collapse = " ")
    out <- c(out, row(paste0("`", v$variable[k], "`"), esc(v$label[k]), v$type[k], esc(need),
                      esc(vals(v$values[k], v$value_labels[k])), esc(v$units[k]), esc(desc)))
  }
}

out <- c(out, "", "## Endpoints in the example", "",
         "Rows of `config/endpoint_dictionary.csv`. Add a row to add an outcome to the report.", "",
         row("Code", "Name", "Dataset", "Type", "Unit", "Section", "Level", "Visits", "Outlier check scale"),
         row("---", "---", "---", "---", "---", "---", "---", "---", "---"))
for (k in seq_len(nrow(ep)))
  out <- c(out, row(paste0("`", ep$PARAMCD[k], "`"), ep$PARAM[k], paste0("`", ep$SOURCE[k], "`"), ep$TYPE[k], ep$UNIT[k],
                    ep$SECTION[k], ep$LEVEL[k], gsub("|", ", ", ep$VISITS[k], fixed = TRUE),
                    ifelse(nzchar(ep$OUTLIER_SCALE[k]), ep$OUTLIER_SCALE[k], "LINEAR")))

# Write the page
dir.create("docs", showWarnings = FALSE)
writeLines(out, "docs/DATA_DICTIONARY.md")
cat(sprintf("Wrote docs/DATA_DICTIONARY.md (%d datasets, %d variables, %d endpoints)\n", nrow(ds), nrow(dd), nrow(ep)))
