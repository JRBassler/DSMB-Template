# =============================================================================
# apply_mapping.R - turn a trial's own data files into template-ready files.
#
# You do not need to rename anything by hand. Fill in two spreadsheets:
#
#   config/variable_map.csv  One row per template variable. In your_variable,
#                            type the name of YOUR column that holds the same
#                            information (leave blank if your column already has
#                            the template name, or if you do not have it). For
#                            date columns not written as YYYY-MM-DD, put the
#                            format in your_date_format (e.g. %m/%d/%Y).
#                            Use dataset * for a column that appears in every
#                            file (e.g. your participant ID).
#   config/value_map.csv     Only if your values differ from the template's
#                            allowed values (e.g. your "Male" -> template "M").
#                            One row per value. Use dataset * for all files.
#
# Then run, from the DSMB-Template folder:
#
#   Rscript tools/apply_mapping.R <your_folder> <output_folder> [data_as_of]
#
#   <your_folder>    one data version of your files, named as in study_config.yml
#                    (files:), including closed/randomization_key.csv if you
#                    have it
#   <output_folder>  where the template-ready files are written (a new folder;
#                    your files are never changed)
#   [data_as_of]    the version's data date, YYYY-MM-DD (default: today)
#
# It prints, in plain language, what it renamed and recoded, anything it could
# not find, and the result of the full data check (tools/validate_data.R).
# Columns that are not in the template are kept, and listed, so you can declare
# them in config/data_dictionary.csv if you want the app to use them.
# =============================================================================
source("tools/validate_data.R")

# read_map(): read a mapping file (variable_map.csv or value_map.csv) with the
# columns `cols`, blanks as "". A missing file gives an empty mapping.
read_map <- function(path, cols) {
  if (!file.exists(path)) return(as.data.frame(setNames(replicate(length(cols), character(0), simplify = FALSE), cols)))
  m <- utils::read.csv(path, colClasses = "character", na.strings = NULL, check.names = FALSE)
  for (cc in cols) if (!cc %in% names(m)) m[[cc]] <- ""
  m[is.na(m)] <- ""
  m
}

# apply_mapping(): rename and recode the files in in_dir as set out in the two
# mapping files, write them to out_dir, and report what was done.
apply_mapping <- function(in_dir, out_dir, cfg = yaml::read_yaml("config/study_config.yml"),
                          vmap = read_map("config/variable_map.csv", c("dataset", "variable", "your_variable", "your_date_format")),
                          valmap = read_map("config/value_map.csv", c("dataset", "variable", "your_value", "template_value")),
                          dd = utils::read.csv(cfg$dictionaries$data, colClasses = "character", na.strings = NULL)) {
  # Never write over the trial's own files
  if (normalizePath(in_dir, mustWork = FALSE) == normalizePath(out_dir, mustWork = FALSE))
    stop("The output folder must be different from your folder, so your files are never overwritten.", call. = FALSE)
  msgs <- list()
  # say(): record one message for the report printed at the end
  say <- function(file, kind, text) msgs[[length(msgs) + 1]] <<- data.frame(file = file, kind = kind, message = text)

  # Each data file listed under files: in study_config.yml, read as text
  for (nm in names(cfg$files)) {
    fname <- cfg$files[[nm]]; f_in <- file.path(in_dir, fname)
    if (!file.exists(f_in)) { say(fname, "skipped", "File not found in your folder. Report sections that need it will be switched off."); next }
    x <- utils::read.csv(f_in, colClasses = "character", na.strings = "", check.names = FALSE)

    # 1. Rename your columns to template names
    m <- vmap[(vmap$dataset == nm | vmap$dataset == "*") & nzchar(vmap$your_variable), ]
    m <- m[!duplicated(m$variable), ]
    for (k in seq_len(nrow(m))) {
      yours <- m$your_variable[k]; tmpl <- m$variable[k]
      if (!yours %in% names(x)) {
        if (m$dataset[k] != "*") say(fname, "not found", sprintf("Your column '%s' (mapped to %s) is not in this file.", yours, tmpl))
        next
      }
      if (tmpl %in% names(x) && yours != tmpl) {
        say(fname, "conflict", sprintf("Both '%s' and '%s' are present; kept '%s' and left '%s' unchanged. Remove one of them.", yours, tmpl, tmpl, yours))
        next
      }
      names(x)[names(x) == yours] <- tmpl
      if (yours != tmpl) say(fname, "renamed", sprintf("%s -> %s", yours, tmpl))
    }

    # 2. Convert dates to YYYY-MM-DD
    fm <- vmap[(vmap$dataset == nm | vmap$dataset == "*") & nzchar(vmap$your_date_format), ]
    fm <- fm[!duplicated(fm$variable) & fm$variable %in% names(x), ]
    for (k in seq_len(nrow(fm))) {
      v <- fm$variable[k]; raw <- x[[v]]; has <- !is.na(raw) & nzchar(raw)
      dt <- as.Date(raw, format = fm$your_date_format[k])
      bad <- has & is.na(dt)
      x[[v]] <- ifelse(has & !bad, format(dt, "%Y-%m-%d"), raw)
      say(fname, if (any(bad)) "check" else "dates",
          sprintf("%s converted from %s to YYYY-MM-DD%s", v, fm$your_date_format[k],
                  if (any(bad)) sprintf("; %d value(s) did not match that format and were left as they were (e.g. '%s')", sum(bad), raw[bad][1]) else ""))
    }

    # 3. Recode values
    vm <- valmap[(valmap$dataset == nm | valmap$dataset == "*") & valmap$variable %in% names(x), ]
    for (v in unique(vm$variable)) {
      r <- vm[vm$variable == v, ]; r <- r[!duplicated(r$your_value), ]
      hit <- match(x[[v]], r$your_value); n <- sum(!is.na(hit))
      x[[v]][!is.na(hit)] <- r$template_value[hit[!is.na(hit)]]
      if (n) say(fname, "recoded", sprintf("%s: %d value(s) recoded using value_map.csv", v, n))
    }

    # 4. Report what is missing or extra
    spec <- dd[dd$dataset == nm, ]
    miss_req <- spec$variable[spec$core == "Required" & !spec$variable %in% names(x)]
    if (length(miss_req)) say(fname, "missing", paste0("Required template column(s) not found: ", paste(miss_req, collapse = ", "),
                                                      ". Map your column in variable_map.csv, or add the column."))
    extra <- setdiff(names(x), spec$variable)
    if (length(extra)) say(fname, "extra", paste0("Kept but not used by the app (not in data_dictionary.csv): ", paste(extra, collapse = ", "),
                                                 ". Add a row to the data dictionary to use one."))

    # 5. Write the template-ready file
    f_out <- file.path(out_dir, fname)
    dir.create(dirname(f_out), recursive = TRUE, showWarnings = FALSE)
    utils::write.csv(x, f_out, row.names = FALSE, na = "")
  }
  if (length(msgs)) do.call(rbind, msgs) else data.frame(file = character(0), kind = character(0), message = character(0))
}

# Command line: map the files, print what was done, then run the full
# data check on the result
if (sys.nframe() == 0) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) < 2) stop("Usage: Rscript tools/apply_mapping.R <your_folder> <output_folder> [cutoff YYYY-MM-DD]", call. = FALSE)
  cutoff <- if (length(args) >= 3) as.Date(args[3]) else Sys.Date()
  cfg <- yaml::read_yaml("config/study_config.yml")
  log <- apply_mapping(args[1], args[2], cfg)
  cat("\n== What was done\n")
  for (f in unique(log$file)) {
    cat("\n", f, "\n", sep = "")
    for (r in which(log$file == f)) cat(sprintf("  [%s] %s\n", log$kind[r], log$message[r]))
  }
  cat(sprintf("\n== Data check (data as of %s)\n", cutoff))
  dd     <- utils::read.csv(cfg$dictionaries$data, stringsAsFactors = FALSE, na.strings = NULL)
  arms   <- utils::read.csv(cfg$dictionaries$arms, stringsAsFactors = FALSE)
  endpts <- utils::read.csv(cfg$dictionaries$endpoints, stringsAsFactors = FALSE, na.strings = "")
  res <- validate_snapshot(read_version(args[2], cfg$files), cfg, dd, arms, endpts, cutoff)
  if (nrow(res)) { print(res, row.names = FALSE); cat("\nFix the items above (usually in variable_map.csv or value_map.csv) and run again.\n") } else
    cat("All checks passed. Point a data version in study_config.yml at", args[2], "\n")
}
