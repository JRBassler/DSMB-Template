# =============================================================================
# app_core.R - load the study and build the shared "context" every module uses
#
# load_study()     reads config/ once: study settings, dictionaries, sites,
#                  study groups, and the list of data versions
# build_context()  reads one data version for one report view and returns the
#                  context (cx) that every module receives
#
# A context (cx) is one data version seen in one report view:
#   "open"       pooled; the randomization key is never read
#   "coded"      closed report with coded group labels (Group A, Group B, ...)
#   "unblinded"  closed report with arm names (Intervention, Placebo, ...)
#
# Blinding happens here and only here. Modules receive data that are already
# right for the view, so a module (including a user-written one) cannot reveal
# treatment assignment in the open report.
# =============================================================================

# Version of this template app (shown on the Info tab and in session_info.txt).
APP_VERSION <- "0.1.0-dev"

# The three report views, with the names shown in the app and the reports.
REPORT_VIEWS <- c(open = "Open report", coded = "Closed report (coded groups)",
                  unblinded = "Closed report (unblinded)")

# Columns that identify treatment assignment. Never present in the open view,
# even if a trial put them in its own files. Variables marked report = CLOSED in
# the data dictionary are removed from the open view as well.
ARM_COLUMNS <- c("ARM", "ARMCD", "ACTARM", "ACTARMCD", "ARMNRS", "TRT01P", "TRT01A",
                 "TRT01PN", "TRT01AN", "TRTP", "TRTA", "TRTPN", "TRTAN", "RANDNO")

### Paths and reading ####
# abs_path(): `p` as given if it is already absolute (/..., C:\..., ~/...),
# otherwise relative to the template folder `root`. This lets
# study_config.yml point at data kept outside the template folder.
abs_path <- function(root, p) if (grepl("^(/|[A-Za-z]:[/\\\\]|~)", p)) path.expand(p) else file.path(root, p)

# read_char_csv(): read a CSV with every column as text and empty cells as NA.
# Types are applied afterwards from the data dictionary (type_columns()), so a
# column is never guessed wrongly from its first rows.
read_char_csv <- function(path) {
  utils::read.csv(path, colClasses = "character", na.strings = "", check.names = FALSE,
                  stringsAsFactors = FALSE, encoding = "UTF-8")
}

# Convert columns to the type declared in the data dictionary. Columns the
# dictionary does not know stay as text.
type_columns <- function(df, dataset, dd) {
  spec <- dd[dd$dataset == dataset, c("variable", "type")]
  for (k in seq_len(nrow(spec))) {
    v <- spec$variable[k]
    if (!v %in% names(df)) next
    df[[v]] <- switch(spec$type[k],
      numeric = suppressWarnings(as.numeric(df[[v]])),
      integer = suppressWarnings(as.numeric(df[[v]])),
      date    = suppressWarnings(as.Date(df[[v]], format = "%Y-%m-%d")),
      df[[v]])
  }
  df
}

### The study (everything that does not change between data versions) ####
# load_study(): read config/study_config.yml and the files it lists. Returns a
# list: root, cfg (the YAML), dd (data dictionary), arms (study groups, in
# ARMORD order), endpts (endpoint dictionary), sites, versions (the data
# versions, named by id, with data_as_of as a Date), and datasets (dataset
# dictionary).
load_study <- function(root = ".") {
  cfg <- yaml::read_yaml(file.path(root, "config/study_config.yml"))
  # rd(): read a configuration CSV if the path is given and the file exists.
  rd  <- function(p) { if (is.null(p)) return(NULL); f <- abs_path(root, p); if (file.exists(f)) read_char_csv(f) else NULL }
  dd <- rd(cfg$dictionaries$data); dd[is.na(dd)] <- ""
  arms <- rd(cfg$dictionaries$arms)
  arms$ARMORD <- as.numeric(arms$ARMORD); arms <- arms[order(arms$ARMORD), ]
  endpts <- rd(cfg$dictionaries$endpoints); endpts[is.na(endpts)] <- ""
  sites <- rd(cfg$dictionaries$sites)
  if (!is.null(sites)) sites <- type_columns(sites, "sites", dd)
  versions <- lapply(cfg$data_versions, function(z) { z$data_as_of <- as.Date(as.character(z$data_as_of)); z })
  names(versions) <- vapply(versions, `[[`, "", "id")
  list(root = root, cfg = cfg, dd = dd, arms = arms, endpts = endpts, sites = sites, versions = versions,
       datasets = rd(if (is.null(cfg$dictionaries$datasets)) "config/dataset_dictionary.csv" else cfg$dictionaries$datasets))
}

# The label the trial gave a dataset in the dataset dictionary (shown in the
# app and report). Falls back to the dataset's name if no label was given.
dataset_label <- function(study, nm) {
  ds <- study$datasets
  lab <- if (!is.null(ds) && "label" %in% names(ds)) ds$label[match(nm, ds$dataset)] else NA
  ifelse(is.na(lab) | !nzchar(lab), nm, lab)
}

# dataset_name(): a data set's name with a short description, for messages,
# e.g. "adae (adverse events)". The description is the dataset dictionary
# label without any note in brackets, starting in lower case.
dataset_name <- function(study, nm) {
  lab <- sub("[[:space:]]*\\(.*\\)[[:space:]]*$", "", dataset_label(study, nm))
  lab <- ifelse(grepl("^[A-Z][a-z]", lab), paste0(tolower(substr(lab, 1, 1)), substring(lab, 2)), lab)
  ifelse(!nzchar(lab) | lab == nm, nm, paste0(nm, " (", lab, ")"))
}

# Which views can be shown for a version: closed views need the randomization key.
available_views <- function(study, version_id) {
  ver <- study$versions[[version_id]]
  kf  <- study$cfg$files$randomization_key
  has_key <- !is.null(kf) && file.exists(file.path(abs_path(study$root, ver$folder), kf))
  if (has_key) names(REPORT_VIEWS) else "open"
}

### Reading one version ####
# Returns the version's datasets as text (raw, for the data checks). The
# randomization key is read only when with_key = TRUE.
read_version_raw <- function(study, version_id, with_key = FALSE) {
  ver <- study$versions[[version_id]]; folder <- abs_path(study$root, ver$folder)
  files <- study$cfg$files
  if (!with_key) files <- files[names(files) != "randomization_key"]
  out <- list()
  for (nm in names(files)) {
    f <- file.path(folder, files[[nm]])
    if (file.exists(f)) out[[nm]] <- read_char_csv(f)
  }
  out
}

### Blinding ####
# These two functions are the only place where treatment assignment enters
# the data. Closed views get group columns added; the open view has every
# assignment-related column removed.
# Adds TRTP (planned group, for efficacy) and TRTA (actual group, for safety)
# to ADSL and to every participant-level dataset, as ordered factors. Labels
# are coded (Group A, ...) or arm names, depending on the view.
apply_groups <- function(d, key, arms, view) {
  lab <- if (view == "coded") arms$ARMCODED else arms$ARM
  lev <- c(lab, "Not treated")
  k <- key[, intersect(c("USUBJID", "ARMCD", "ACTARMCD"), names(key)), drop = FALSE]
  k$TRTP <- factor(lab[match(k$ARMCD, arms$ARMCD)], levels = lab)
  act <- if ("ACTARMCD" %in% names(k)) k$ACTARMCD else k$ARMCD
  k$TRTA <- factor(ifelse(is.na(act), "Not treated", lab[match(act, arms$ARMCD)]), levels = lev)
  if (!any(k$TRTA == "Not treated", na.rm = TRUE)) k$TRTA <- droplevels(k$TRTA)
  for (nm in names(d)) {
    x <- d[[nm]]
    if (!"USUBJID" %in% names(x) || nm == "screening") next
    m <- match(x$USUBJID, k$USUBJID)
    x$TRTP <- k$TRTP[m]; x$TRTA <- k$TRTA[m]
    d[[nm]] <- x
  }
  d
}

# Remove anything that could reveal assignment from the open view.
blind_open <- function(d, dd) {
  # The key file's own entries are covered by ARM_COLUMNS (its USUBJID must stay).
  closed_vars <- unique(c(ARM_COLUMNS, dd$variable[dd$report == "CLOSED" & !dd$dataset %in% c("randomization_key", "arms")]))
  closed_vars <- setdiff(closed_vars, c("USUBJID", "STUDYID", "SUBJID"))
  lapply(d, function(x) x[, setdiff(names(x), closed_vars), drop = FALSE])
}

### Derived columns ####
# Study day (CDISC convention: day 1 = first day of intervention; no day 0).
study_day <- function(date, ref) {
  dd <- as.numeric(date - ref)
  ifelse(is.na(dd), NA_real_, ifelse(dd >= 0, dd + 1, dd))
}

# add_study_days(): add ADY, ASTDY, and AENDY (study days) next to ADT, ASTDT,
# and AENDT in every participant-level dataset that lacks them, counted from
# the first day of intervention (TRTSDT in adsl).
add_study_days <- function(d) {
  if (is.null(d$adsl) || !"TRTSDT" %in% names(d$adsl)) return(d)
  ref <- d$adsl[, c("USUBJID", "TRTSDT")]
  pairs <- c(ADT = "ADY", ASTDT = "ASTDY", AENDT = "AENDY")
  for (nm in setdiff(names(d), c("adsl", "screening"))) {
    x <- d[[nm]]; if (!"USUBJID" %in% names(x)) next
    r <- ref$TRTSDT[match(x$USUBJID, ref$USUBJID)]
    for (v in names(pairs)) if (v %in% names(x) && !pairs[[v]] %in% names(x)) x[[pairs[[v]]]] <- study_day(x[[v]], r)
    d[[nm]] <- x
  }
  d
}

# Mark records that are new since the previous data version. Occurrence datasets
# (one row per event, with a --SEQ key) get NEWFL = "Y" for new records;
# ADSL gets DTHNEWFL = "Y" for deaths not in the previous version.
flag_new <- function(d, prior) {
  if (is.null(prior)) return(d)
  for (nm in names(d)) {
    x <- d[[nm]]; seqv <- grep("SEQ$", names(x), value = TRUE)[1]
    if (is.na(seqv) || !"USUBJID" %in% names(x) || is.null(prior[[nm]]) || !seqv %in% names(prior[[nm]])) next
    old <- paste(prior[[nm]]$USUBJID, prior[[nm]][[seqv]])
    x$NEWFL <- ifelse(paste(x$USUBJID, x[[seqv]]) %in% old, NA, "Y")
    d[[nm]] <- x
  }
  if (!is.null(d$adsl) && "DTHFL" %in% names(d$adsl) && !is.null(prior$adsl)) {
    old_dead <- prior$adsl$USUBJID[prior$adsl$DTHFL %in% "Y"]
    d$adsl$DTHNEWFL <- ifelse(d$adsl$DTHFL %in% "Y" & !d$adsl$USUBJID %in% old_dead, "Y", NA)
  }
  d
}

### Report text ####
# The version's own text if it exists; otherwise carried forward from the most
# recent earlier report; otherwise the blank template.
read_narrative <- function(study, version_id, closed = FALSE) {
  part <- if (closed) "closed/closed.yml" else "open.yml"
  ids <- names(study$versions); i <- match(version_id, ids)
  for (j in rev(seq_len(i))) {
    nf <- study$versions[[ids[j]]]$narrative
    if (is.null(nf)) next
    f <- file.path(abs_path(study$root, nf), part)
    if (file.exists(f)) return(list(text = yaml::read_yaml(f), source = if (j == i) "this report" else
      paste0("carried forward from data version ", ids[j], " (no text written yet for this report)"), file = f))
  }
  tf <- file.path(study$root, "reports/_template", part)
  list(text = if (file.exists(tf)) yaml::read_yaml(tf) else list(), source = "blank template", file = tf)
}

### The context ####
# build_context(): one data version (version_id) in one report view. Steps:
#   1. read the version's files as text (the key only for closed views)
#   2. run the data checks on the raw files (tools/validate_data.R)
#   3. apply column types, then blind (open) or add study groups (closed)
#   4. add study days, and flag records that are new since the previous version
# Returns the context list described at the end of this function. Modules read
# cx$data (the datasets), cx$closed, cx$opts (their display options), and the
# functions in R/app_functions.R; they never read files themselves.
build_context <- function(study, version_id, view = "open", run_checks = TRUE) {
  if (!view %in% names(REPORT_VIEWS)) stop("Unknown report view: ", view)
  if (view != "open" && !view %in% available_views(study, version_id))
    stop("The closed report needs the randomization key (", study$cfg$files$randomization_key,
         ") in this data version's folder, and it was not found.", call. = FALSE)
  ids <- names(study$versions); i <- match(version_id, ids)
  ver <- study$versions[[version_id]]
  raw <- read_version_raw(study, version_id, with_key = view != "open")

  # 2. Data checks (skipped in tests, which run them separately)
  checks <- NULL
  if (run_checks && exists("validate_snapshot")) {
    ep <- study$endpts; ep[ep == ""] <- NA
    checks <- tryCatch(validate_snapshot(raw, study$cfg, study$dd, study$arms, ep, ver$data_as_of),
                       error = function(e) data.frame(dataset = "app", check = "error", n = NA, message = conditionMessage(e)))
    # The open view never reads the key, so its absence is expected there.
    if (view == "open") checks <- checks[!(checks$dataset == "randomization_key" & checks$check == "file"), , drop = FALSE]
  }

  # 3. Types, then blinding. The key itself never stays in the context.
  d <- lapply(setNames(names(raw), names(raw)), function(nm) type_columns(raw[[nm]], nm, study$dd))
  key <- d$randomization_key; d$randomization_key <- NULL
  if (view == "open") d <- blind_open(d, study$dd) else d <- apply_groups(d, key, study$arms, view)
  d <- add_study_days(d)

  # 4. The previous data version (always read blinded), used only to mark what
  #    is new since the last report.
  prior <- NULL; prior_ver <- NULL
  if (i > 1) {
    prior_ver <- study$versions[[ids[i - 1]]]
    praw <- read_version_raw(study, ids[i - 1], with_key = FALSE)
    prior <- lapply(setNames(names(praw), names(praw)), function(nm) type_columns(praw[[nm]], nm, study$dd))
    prior <- blind_open(prior, study$dd)
  }
  d <- flag_new(d, prior)

  # The context. Fields modules use most: data, closed, view_label,
  # data_as_of, version (id, label, ...), prior and prior_version, narrative
  # and narrative_closed (report text), checks, and options (display options,
  # given to each module as cx$opts by run_module()).
  list(
    study = study, cfg = study$cfg, dd = study$dd, arms = study$arms, endpts = study$endpts, sites = study$sites,
    version = ver, data_as_of = ver$data_as_of, view = view, view_label = REPORT_VIEWS[[view]],
    closed = view != "open",
    data = d, prior = prior, prior_version = prior_ver,
    # Grouping for summaries: by arm in closed views (planned for efficacy,
    # actual for safety); in the open view, overall and by OPEN_GROUP_BY.
    grp_efficacy = if (view != "open") "TRTP" else NULL,
    grp_safety   = if (view != "open") "TRTA" else NULL,
    options = list(),   # display options by set, from the app's Display options panel (R/app_options.R)
    open_by = if (view == "open" && nzchar(OPEN_GROUP_BY) && !is.null(d$adsl) && OPEN_GROUP_BY %in% names(d$adsl)) OPEN_GROUP_BY else NULL,
    narrative = read_narrative(study, ver$id, closed = FALSE),
    narrative_closed = if (view != "open") read_narrative(study, ver$id, closed = TRUE) else NULL,
    checks = checks,
    built = Sys.time()
  )
}
