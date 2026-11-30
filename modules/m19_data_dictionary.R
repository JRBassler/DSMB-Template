# =============================================================================
# Module 19 - Data dictionary.
#
# The template's dictionaries, for reference while reading the report:
#   - data files (config/dataset_dictionary.csv), with the number of records
#     in this data version
#   - columns (config/data_dictionary.csv): label, type, whether required,
#     allowed values with their labels, units, the standard followed, and
#     whether the column is in this data version
#   - outcomes (config/endpoint_dictionary.csv)
# The CSV files are the single source of truth; docs/DATA_DICTIONARY.md is the
# same content for GitHub (Rscript tools/build_docs.R).
# =============================================================================

module <- list(
  description = "The data files, columns, and outcomes the report uses, from the dictionaries in config/.",
  needs = list(datasets = "adsl", columns = list(adsl = c("USUBJID"))),
  # The tab needs the data dictionary
  check = function(cx) if (is.null(cx$dd) || !nrow(cx$dd)) list(kind = "fix", text = "config/data_dictionary.csv is empty or missing.") else TRUE,

  compute = function(cx) {
    # bl(): as text, with NA as ""
    bl <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; x }
    # The three dictionaries, with blanks instead of NA
    ds <- cx$study$datasets; dd <- cx$dd; ep <- cx$endpts
    if (!is.null(ds)) ds[] <- lapply(ds, bl)
    dd[] <- lapply(dd, bl); if (!is.null(ep)) ep[] <- lapply(ep, bl)
    in_cfg <- names(cx$cfg$files)

    # Data files
    # records(): what to show for a file in "Records in this version"
    records <- function(name) {
      if (name == "randomization_key") return(if (cx$closed) "Used for the closed views" else "Not read for the open report")
      if (!name %in% in_cfg) return("Configuration (config/)")
      x <- cx$data[[name]]
      if (is.null(x)) "Not in this version" else format(nrow(x), big.mark = ",")
    }
    files <- if (!is.null(ds) && nrow(ds)) data.frame(
      `Data file` = ds$label, Name = ds$dataset, File = ds$file, `One row per` = ds$one_row_per, Needed = ds$core,
      `Records in this version` = vapply(ds$dataset, records, "", USE.NAMES = FALSE), Standard = ds$standard, check.names = FALSE, stringsAsFactors = FALSE) else NULL

    # Columns
    # Allowed values with their labels, as "code = label"
    vals <- mapply(function(v, l) {
      if (!nzchar(v)) return("")
      v <- strsplit(v, "|", fixed = TRUE)[[1]]
      if (nzchar(l)) { l <- strsplit(l, "|", fixed = TRUE)[[1]]; if (length(l) == length(v)) v <- ifelse(v == l, v, paste0(v, " = ", l)) }
      paste(v, collapse = "; ")
    }, dd$values, dd$value_labels, USE.NAMES = FALSE)
    # Is each column in this version's file?
    present <- vapply(seq_len(nrow(dd)), function(i) {
      x <- cx$data[[dd$dataset[i]]]
      if (dd$dataset[i] == "randomization_key") return(if (cx$closed) "Yes" else "Closed views")
      if (is.null(x)) "-" else if (dd$variable[i] %in% names(x)) "Yes" else "No"
    }, "")
    # Needed: Required, Optional, or Conditional with its condition
    needed <- ifelse(nzchar(dd$condition), paste0(dd$core, ": ", sub("^Required when ", "when ", dd$condition)), dd$core)
    cols <- data.frame(File = dd$dataset, Column = dd$variable, Label = dd$label, Type = dd$type, Needed = needed,
                       Role = gsub("|", ", ", dd$role, fixed = TRUE), `Allowed values` = vals, Units = dd$units,
                       `In this version` = present, Standard = dd$standard, Description = dd$description,
                       check.names = FALSE, stringsAsFactors = FALSE)

    # Outcomes
    outc <- if (!is.null(ep) && nrow(ep)) {
      # Outcomes in level order (primary first), then ORDER
      ep <- ep[order(match(toupper(ep$LEVEL), c("PRIMARY", "SECONDARY", "EXPLORATORY", "SAFETY")), suppressWarnings(as.numeric(ep$ORDER))), , drop = FALSE]
      data.frame(Outcome = ep$PARAM, Code = ep$PARAMCD, File = ep$SOURCE, Type = ep$TYPE, Unit = ep$UNIT,
                 Level = sentence_case(ep$LEVEL), Better = c(higher_better = "Higher", lower_better = "Lower")[ep$DIRECT],
                 Visits = gsub("|", ", ", ep$VISITS, fixed = TRUE),
                 Categories = gsub("|", " < ", ep$CATEGORIES, fixed = TRUE),
                 `Outlier scale` = ifelse(toupper(ep$OUTLIER_SCALE) == "LOG", "Log", ""),
                 `Data in this version` = vapply(seq_len(nrow(ep)), function(i) { x <- cx$data[[ep$SOURCE[i]]]
                   if (is.null(x) || !"PARAMCD" %in% names(x)) "No" else if (any(x$PARAMCD %in% ep$PARAMCD[i])) "Yes" else "No" }, ""),
                 check.names = FALSE, stringsAsFactors = FALSE)
    } else NULL
    if (!is.null(outc)) { outc$Better[is.na(outc$Better)] <- ""; rownames(outc) <- NULL }

    list(files = files, cols = cols, outc = outc,
         n = c(files = if (is.null(files)) 0 else sum(files$Name %in% in_cfg), cols = nrow(dd), outc = if (is.null(outc)) 0 else nrow(outc),
               req = sum(dd$core == "Required"), base = sum(grepl("BASELINE", dd$role))))
  },

  report = function(cx, result) {
    # Headline counts, then the three tables (wide ones on landscape pages)
    n <- result$n
    out <- list(block_kpis(list(
      list(value = format(n[["files"]]), label = "Data files", sub = "Listed under files: in study_config.yml"),
      list(value = format(n[["cols"]]), label = "Columns described", sub = paste0(n[["req"]], " required")),
      list(value = format(n[["base"]]), label = "Baseline characteristics", sub = "Columns with role BASELINE"),
      list(value = format(n[["outc"]]), label = "Outcomes", sub = "In the endpoint dictionary")),
      note = "From config/dataset_dictionary.csv, config/data_dictionary.csv, and config/endpoint_dictionary.csv. Edit those files to change the dictionary; docs/DATA_DICTIONARY.md shows the same content for GitHub."))
    if (!is.null(result$files)) out <- c(out, list(block_table(result$files, title = "Data files", landscape = TRUE,
      note = "Needed: Required files must be present; Optional files add sections when present. Configuration files describe the study rather than its data.")))
    out <- c(out, list(block_table(result$cols, title = "Columns", listing = TRUE, page_length = 25, landscape = TRUE,
      note = paste("Search by file, column, or label. Needed: Required columns must be present and filled in; Conditional ones only in the situation shown.",
                   "Allowed values: code = label. In this version: whether the column is in this data version's file.",
                   "Names follow CDISC SDTM IG v3.4, ADaM IG v1.3, and ADaM OCCDS v1.1 where a standard exists."))))
    if (!is.null(result$outc)) out <- c(out, list(block_table(result$outc, title = "Outcomes",
      note = "Visits: visit numbers (0 = baseline). Categories: in order, for ordinal outcomes from lowest to highest. Outlier scale: Log when right-skewed values are checked on the log scale.")))
    out
  }
)
