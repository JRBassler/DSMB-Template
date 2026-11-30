# =============================================================================
# validate_data.R - checks a trial's data versions against the data specification
#
# Checks every snapshot listed in config/study_config.yml against
# config/data_dictionary.csv and these rules:
#   1. files present            5. keys and links between datasets
#   2. required columns present 6. dates on or before the data date and after randomization
#   3. conditional rules        7. internal consistency (disposition, deaths, SAEs, ...)
#   4. allowed values and types 8. later versions are consistent supersets of earlier versions
#   0. the dictionaries themselves (roles, report, value labels, endpoint dictionary)
#
# Run from the DSMB-Template folder:   Rscript tools/validate_data.R
# Requires: yaml.  The app runs the same checks each time it loads a data
# version, and shows them in the Data checks tab.
# =============================================================================

library(yaml)

# read_version(): read one data version: each file listed under files: in
# study_config.yml that is in `folder`, as text columns (types are checked
# later). Missing files are left out (the checks report them).
read_version <- function(folder, files) {
  out <- list()
  for (nm in names(files)) {
    f <- file.path(folder, files[[nm]])
    if (file.exists(f)) out[[nm]] <- utils::read.csv(f, stringsAsFactors = FALSE, na.strings = "",
                                                     colClasses = "character", check.names = FALSE)
  }
  out
}

# read_sites(): config/sites.csv, or NULL if the study has none.
read_sites <- function(cfg) {
  f <- cfg$dictionaries$sites
  if (is.null(f) || !file.exists(f)) return(NULL)
  utils::read.csv(f, colClasses = "character", na.strings = "")
}

# validate_snapshot(): run checks 0 to 7 on one data version.
#   d: the data (from read_version);  dd, arms, endpts: the dictionaries
#   cutoff: the version's data date;  sites: config/sites.csv
# Returns one row per problem: dataset, check, n (records affected), message.
validate_snapshot <- function(d, cfg, dd, arms, endpts, cutoff, sites = read_sites(cfg)) {
  issues <- list()
  # add(): record one problem
  add <- function(dataset, check, msg, n = 1) issues[[length(issues) + 1]] <<-
    data.frame(dataset = dataset, check = check, n = n, message = msg, stringsAsFactors = FALSE)

  ### 0: the dictionaries themselves ####
  # Roles, report (OPEN/CLOSED/BOTH), and value labels in the data
  # dictionary must be valid
  for (cc in intersect(c("role", "report", "values", "value_labels"), names(dd))) dd[[cc]] <- ifelse(is.na(dd[[cc]]), "", as.character(dd[[cc]]))
  if (!is.null(dd$role)) {
    roles <- unlist(strsplit(dd$role[nzchar(dd$role) & !is.na(dd$role)], "|", fixed = TRUE))
    bad <- setdiff(roles, c("BASELINE", "SUBGROUP"))
    if (length(bad)) add("data_dictionary", "allowed values", paste("Unknown role:", paste(bad, collapse = ", ")))
    sub_num <- grepl("SUBGROUP", dd$role) & dd$type %in% c("numeric", "integer")
    if (any(sub_num)) add("data_dictionary", "consistency",
      paste0("SUBGROUP needs a categorical variable; derive groups first (e.g., AGEGR1 from AGE): ",
             paste(dd$variable[sub_num], collapse = ", ")), sum(sub_num))
  }
  if (!is.null(dd$report)) {
    bad <- !dd$report %in% c("OPEN", "CLOSED", "BOTH")
    if (any(bad)) add("data_dictionary", "allowed values", "report must be OPEN, CLOSED, or BOTH", sum(bad))
  }
  if (!is.null(dd$value_labels)) {
    lab <- nzchar(dd$value_labels) & !is.na(dd$value_labels)
    nv <- lengths(strsplit(dd$values, "|", fixed = TRUE)); nl <- lengths(strsplit(dd$value_labels, "|", fixed = TRUE))
    mism <- lab & nv != nl
    if (any(mism)) add("data_dictionary", "consistency",
      paste("value_labels must have one label per value (same order) for:", paste(dd$variable[mism], collapse = ", ")), sum(mism))
  }
  # The configuration tables are checked like data files (against their
  # own rows in the data dictionary), so add them to `d`
  if (!is.null(endpts)) d[["endpoint_dictionary"]] <- as.data.frame(lapply(endpts, as.character), stringsAsFactors = FALSE)
  if (!is.null(sites)) d[["sites"]] <- sites
  dsd_file <- if (is.null(cfg$dictionaries$datasets)) "config/dataset_dictionary.csv" else cfg$dictionaries$datasets
  if (file.exists(dsd_file)) {
    dsd <- utils::read.csv(dsd_file, colClasses = "character", na.strings = "")
    d[["dataset_dictionary"]] <- dsd
    # Every data file needs a label: it is how the app and report name it.
    lab <- if ("label" %in% names(dsd)) dsd$label[match(names(cfg$files), dsd$dataset)] else rep(NA, length(cfg$files))
    nolab <- names(cfg$files)[is.na(lab) | !nzchar(trimws(lab))]
    if (length(nolab)) add("dataset_dictionary", "label", paste0("No label for: ", paste(nolab, collapse = ", "),
      ". Add a row with a label to ", dsd_file, " for each file listed under files: in study_config.yml."), length(nolab))
  }
  # Endpoint dictionary: every SOURCE is a configured file, and PARAMCD
  # follows the ADaM naming rules
  config_tables <- c("endpoint_dictionary", "sites", "dataset_dictionary")   # not version-specific: no cutoff check
  if (!is.null(endpts)) {
    bad_src <- setdiff(unique(endpts$SOURCE), names(cfg$files))
    if (length(bad_src)) add("endpoint_dictionary", "link", paste0("SOURCE not listed under files: in study_config.yml: ",
                             paste(bad_src, collapse = ", "), ". Add the file there, or correct the name."), length(bad_src))
    pc <- endpts$PARAMCD[!is.na(endpts$PARAMCD)]
    bad_pc <- pc[nchar(pc) > 8 | !grepl("^[A-Z][A-Z0-9_]*$", pc)]
    if (length(bad_pc)) add("endpoint_dictionary", "naming", paste0("PARAMCD must be at most 8 characters, start with a letter, and use only A-Z, 0-9, and _ (ADaMIG v1.3): ",
                            paste(bad_pc, collapse = ", ")), length(bad_pc))
  }

  ### 1-4: per-dataset checks driven by the data dictionary ####
  # For each file, each column in its dictionary rows: present when
  # required, filled in when required or when its condition applies,
  # within the allowed values, valid dates (not after the data date),
  # numbers that are numbers
  for (nm in c(names(cfg$files), intersect(config_tables, names(d)))) {
    x <- d[[nm]]
    if (is.null(x)) { add(nm, "file", paste("File not found:", cfg$files[[nm]])); next }
    spec <- dd[dd$dataset == nm, ]
    if (!nrow(spec)) { add(nm, "dictionary", paste0("No rows in data_dictionary.csv for '", nm, "'. Add one row per column so the app knows what each column is.")); next }
    for (r in seq_len(nrow(spec))) {
      v <- spec$variable[r]; core <- spec$core[r]
      if (!v %in% names(x)) { if (core == "Required") add(nm, "required column", paste("Missing column", v)); next }
      col <- x[[v]]; present <- !is.na(col)
      if (core == "Required" && any(!present)) add(nm, "required value", paste(v, "is blank"), sum(!present))
      if (core == "Conditional") {
        cond <- spec$condition[r]
        # Conditions are written as "Required when COLUMN = VALUE (or VALUE)"
        m <- regmatches(cond, regexec("^Required when (\\w+) (=|is) (.+)$", cond))[[1]]
        if (length(m) == 4 && m[2] %in% names(x) && !grepl("not supplied", m[4])) {
          vals <- trimws(strsplit(m[4], " or ", fixed = TRUE)[[1]])
          need <- !is.na(x[[m[2]]]) & x[[m[2]]] %in% vals
          if (any(need & !present)) add(nm, "conditional", paste(v, "blank where", cond), sum(need & !present))
        }
      }
      if (nzchar(spec$values[r]) && any(present)) {
        allowed <- strsplit(spec$values[r], "|", fixed = TRUE)[[1]]
        bad <- present & !col %in% allowed
        if (any(bad)) add(nm, "allowed values", paste0(v, " has values not in dictionary: ",
                                                     paste(head(unique(col[bad]), 3), collapse = ", ")), sum(bad))
      }
      if (spec$type[r] == "date" && any(present)) {
        dt <- as.Date(col[present], format = "%Y-%m-%d")
        if (anyNA(dt)) add(nm, "type", paste(v, "has non-ISO dates"), sum(is.na(dt)))
        else if (!nm %in% config_tables && any(dt > cutoff)) add(nm, "cutoff", paste(v, "has dates after the data date"), sum(dt > cutoff))
      }
      if (spec$type[r] %in% c("numeric", "integer") && any(present)) {
        num <- suppressWarnings(as.numeric(col[present]))
        if (anyNA(num)) add(nm, "type", paste(v, "has non-numeric values"), sum(is.na(num)))
      }
    }
  }

  # The remaining checks need adsl: participant IDs and randomization dates
  s <- d$adsl; if (is.null(s)) return(do.call(rbind, issues))
  ids <- s$USUBJID; rdt <- setNames(suppressWarnings(as.Date(s$RANDDT, format = "%Y-%m-%d")), ids)

  ### 5: keys and links ####
  # Sites (config/sites.csv): every site used is listed; nobody randomized or
  # consented before the site was activated or after it closed.
  if (!is.null(sites)) {
    if (anyDuplicated(sites$SITEID)) add("sites", "key", "Duplicate SITEID in sites.csv")
    for (nm in c("adsl", "screening")) if (!is.null(d[[nm]]) && "SITEID" %in% names(d[[nm]])) {
      unk <- setdiff(unique(d[[nm]]$SITEID), sites$SITEID)
      if (length(unk)) add(nm, "link", paste0("SITEID not in config/sites.csv: ", paste(unk, collapse = ", "),
                                               ". Add the site there."), length(unk))
    }
    act <- setNames(as.Date(sites$ACTIVDT), sites$SITEID); cls <- setNames(as.Date(sites$CLOSEDT), sites$SITEID)
    # chk_site_dates(): dates in file nm before the site opened or after it closed
    chk_site_dates <- function(nm, datevar) {
      x <- d[[nm]]; if (is.null(x) || !datevar %in% names(x)) return(invisible())
      dt <- suppressWarnings(as.Date(x[[datevar]], format = "%Y-%m-%d"))
      early <- !is.na(dt) & !is.na(act[x$SITEID]) & dt < act[x$SITEID]
      late  <- !is.na(dt) & !is.na(cls[x$SITEID]) & dt > cls[x$SITEID]
      if (any(early)) add(nm, "consistency", paste(datevar, "is before the site's activation date (ACTIVDT in sites.csv)"), sum(early))
      if (any(late))  add(nm, "consistency", paste(datevar, "is after the site's closure date (CLOSEDT in sites.csv)"), sum(late))
    }
    chk_site_dates("adsl", "RANDDT"); chk_site_dates("adsl", "RFICDT"); chk_site_dates("screening", "RFICDT")
  }
  # Informed consent comes first: on or before screening outcome and randomization,
  # and the same date in the screening log and ADSL.
  # dd_chk(): number of records where date a is after date b
  dd_chk <- function(x, a, b) { if (is.null(x) || !all(c(a, b) %in% names(x))) return(0)
    da <- suppressWarnings(as.Date(x[[a]], format = "%Y-%m-%d")); db <- suppressWarnings(as.Date(x[[b]], format = "%Y-%m-%d"))
    sum(!is.na(da) & !is.na(db) & da > db) }
  # Consent on or before screening and randomization, and the same date
  # in both files
  n1 <- dd_chk(d$screening, "RFICDT", "SCRNDT"); if (n1) add("screening", "consistency", "RFICDT (consent) is after SCRNDT", n1)
  n2 <- dd_chk(s, "RFICDT", "RANDDT"); if (n2) add("adsl", "consistency", "RFICDT (consent) is after RANDDT", n2)
  if (!is.null(d$screening) && all(c("RFICDT", "USUBJID") %in% names(d$screening)) && "RFICDT" %in% names(s)) {
    sc <- d$screening[!is.na(d$screening$USUBJID), ]
    m <- match(s$USUBJID, sc$USUBJID)
    diff_dt <- !is.na(m) & !is.na(s$RFICDT) & !is.na(sc$RFICDT[m]) & s$RFICDT != sc$RFICDT[m]
    if (any(diff_dt)) add("adsl", "consistency", "RFICDT differs from the screening log", sum(diff_dt))
  }
  # Keys: strata columns exist, no duplicate participants, and every
  # participant ID in other files is in adsl (and in the key, if present)
  miss_strata <- setdiff(unlist(cfg$strata), names(s))
  if (length(miss_strata)) add("adsl", "link", paste("Strata column(s) named in study_config.yml not found:", paste(miss_strata, collapse = ", ")))
  for (nm in c("adsl", "randomization_key"))
    if (!is.null(d[[nm]]) && anyDuplicated(d[[nm]]$USUBJID)) add(nm, "key", "Duplicate USUBJID")
  for (nm in setdiff(names(d), c("screening", config_tables)))
    if ("USUBJID" %in% names(d[[nm]]) && any(!d[[nm]]$USUBJID %in% ids))
      add(nm, "link", "USUBJID not in adsl", sum(!d[[nm]]$USUBJID %in% ids))
  if (!is.null(d$randomization_key)) {
    if (!setequal(d$randomization_key$USUBJID, ids)) add("randomization_key", "link", "Participants differ from adsl")
    if (any(!d$randomization_key$ARMCD %in% arms$ARMCD)) add("randomization_key", "link", "ARMCD not in arms.csv")
  }
  if (!is.null(d$screening)) {
    sr <- d$screening[d$screening$RANDFL == "Y", ]
    if (!setequal(sr$USUBJID, ids)) add("screening", "link", "Randomized screening rows do not match adsl")
  }
  # Visits and intervention contacts match the schedules in
  # study_config.yml; one sv row per participant per visit; no visits
  # after the end of study
  sched_v <- sapply(cfg$visit_schedule, `[[`, "VISITNUM"); sched_c <- sapply(cfg$intervention_contacts, `[[`, "AVISITN")
  if (!is.null(d$sv) && any(!as.numeric(d$sv$VISITNUM) %in% sched_v)) add("sv", "link", "VISITNUM not in visit schedule")
  if (!is.null(d$sv) && anyDuplicated(paste(d$sv$USUBJID, d$sv$VISITNUM)))      # SDTMIG v3.4 SV assumption 2
    add("sv", "key", "More than one row per participant per VISITNUM")
  if (!is.null(d$sv) && !is.null(d$adsl) && "SVOCCUR" %in% names(d$sv)) {      # SDTMIG v3.4 SV assumptions 3 and 16
    m   <- match(d$sv$USUBJID, d$adsl$USUBJID)
    eos <- as.Date(d$adsl$EOSDT[m])
    tgt <- as.Date(d$adsl$RANDDT[m]) + sapply(cfg$visit_schedule, `[[`, "target_day")[match(as.numeric(d$sv$VISITNUM), sched_v)]
    late_n <- d$sv$SVOCCUR %in% "N" & !is.na(eos) & !is.na(tgt) & tgt > eos
    late_y <- d$sv$SVOCCUR %in% "Y" & !is.na(eos) & as.Date(d$sv$SVSTDTC) > eos
    if (any(late_n)) add("sv", "consistency", "SVOCCUR = N for a visit planned after the participant's EOSDT", sum(late_n))
    if (any(late_y, na.rm = TRUE)) add("sv", "consistency", "Visit date after the participant's EOSDT", sum(late_y, na.rm = TRUE))
  }
  if (!is.null(d$adex) && any(!as.numeric(d$adex$AVISITN) %in% sched_c)) add("adex", "link", "AVISITN not in intervention contact schedule")
  # every parameter dataset named in the endpoint dictionary (adtte, adqs, adlb, ...)
  for (nm in intersect(unique(endpts$SOURCE), names(d))) {
    ok <- d[[nm]]$PARAMCD %in% endpts$PARAMCD[endpts$SOURCE == nm]
    if (any(!ok)) add(nm, "link", "PARAMCD not in endpoint dictionary for this dataset", sum(!ok))
    if ("AVISITN" %in% names(d[[nm]]) && any(!as.numeric(d[[nm]]$AVISITN) %in% sched_v))
      add(nm, "link", "AVISITN not in visit schedule")
  }
  # Each outcome once in the dictionary; one adtte row per participant
  # per outcome, with a time (AVAL) or start and event dates
  if (anyDuplicated(paste(endpts$SOURCE, endpts$PARAMCD))) add("endpoint_dictionary", "key", "SOURCE + PARAMCD is not unique")
  if (!is.null(d$adtte)) {
    tt <- d$adtte
    if (anyDuplicated(paste(tt$USUBJID, tt$PARAMCD))) add("adtte", "key", "More than one row per participant per endpoint")
    noval <- is.na(tt$AVAL) & (is.na(tt$STARTDT) | is.na(tt$ADT))
    if (any(noval)) add("adtte", "conditional", "Neither AVAL nor STARTDT+ADT supplied", sum(noval))
  }

  ### 6: dates on or after randomization ####
  # The main date of each file, which must not be before randomization
  date_cols <- list(adae = "ASTDT", sv = "SVSTDTC", adex = "ASTDT", addv = "ASTDT", adtte = "ADT",
                    adqs = "ADT", adlb = "ADT", adrs = "ADT", advs = "ADT")
  for (nm in names(date_cols)) if (!is.null(d[[nm]])) {
    x <- d[[nm]]; dt <- suppressWarnings(as.Date(x[[date_cols[[nm]]]], format = "%Y-%m-%d"))
    r0 <- rdt[x$USUBJID]; early <- !is.na(dt) & !is.na(r0) & dt < r0
    if (any(early)) add(nm, "dates", paste(date_cols[[nm]], "before randomization"), sum(early))
  }

  ### 7: internal consistency ####
  # End-of-study date present exactly when the study has ended; safety
  # population matches who received the intervention
  ended <- s$EOSSTT %in% c("COMPLETED", "DISCONTINUED")
  if (any(ended != !is.na(s$EOSDT))) add("adsl", "consistency", "EOSDT present iff study ended", sum(ended != !is.na(s$EOSDT)))
  if (any(s$SAFFL != s$TRTRCVFL)) add("adsl", "consistency", "SAFFL differs from TRTRCVFL", sum(s$SAFFL != s$TRTRCVFL))
  # Deaths in adsl match fatal AEs; serious AEs meet at least one
  # criterion; AESDTH agrees with AEOUT
  dead <- s$USUBJID[s$DTHFL %in% "Y"]
  if (!is.null(d$adae) && length(dead)) {
    fatal <- unique(d$adae$USUBJID[d$adae$AEOUT %in% "FATAL"])
    if (!setequal(dead, fatal)) add("adsl", "consistency", "Deaths and fatal AEs do not match")
  }
  if (!is.null(d$adae)) {
    ae <- d$adae
    ser <- ae$AESER == "Y"; crit <- intersect(c("AESDTH", "AESLIFE", "AESHOSP", "AESDISAB", "AESCONG", "AESMIE"), names(ae))
    if (length(crit)) {
      none <- ser & rowSums(ae[, crit, drop = FALSE] == "Y", na.rm = TRUE) == 0
      if (any(none)) add("adae", "consistency", "Serious AE with no seriousness criterion = Y", sum(none))
    }
    if ("AESDTH" %in% names(ae) && any((ae$AESDTH %in% "Y") != (ae$AEOUT %in% "FATAL")))
      add("adae", "consistency", "AESDTH = Y does not match AEOUT = FATAL")
  }
  # Time to first serious AE (TTSAE) matches the first serious AE, and
  # stopping the intervention for an AE has an AE marked DRUG WITHDRAWN
  if (!is.null(d$adae) && !is.null(d$adtte)) {
    ae <- d$adae; sae <- ae[ae$AESER == "Y", ]
    first <- tapply(as.Date(sae$ASTDT), sae$USUBJID, min)
    tt <- d$adtte[d$adtte$PARAMCD == "TTSAE" & d$adtte$CNSR == "0", ]
    if (nrow(tt) || length(first)) {
      ok <- setequal(tt$USUBJID, names(first)) &&
            all(as.Date(tt$ADT) == as.Date(first[tt$USUBJID], origin = "1970-01-01"))
      if (!ok) add("adtte", "consistency", "TTSAE events do not match first serious AE")
    }
    wd <- s$USUBJID[s$DCTREAS %in% "ADVERSE EVENT"]
    miss <- setdiff(wd, ae$USUBJID[ae$AEACN %in% "DRUG WITHDRAWN"])
    if (length(miss)) add("adae", "consistency", "Intervention stopped for AE without an AE marked DRUG WITHDRAWN", length(miss))
  }
  # Never received the intervention matches an undelivered first contact
  if (!is.null(d$adex)) {
    c1 <- d$adex[d$adex$PARAMCD == "DELIV" & d$adex$AVISITN == "1", ]
    nr <- s$USUBJID[s$TRTRCVFL == "N"]
    if (!setequal(nr, c1$USUBJID[c1$AVAL == "0"])) add("adex", "consistency", "TRTRCVFL = N does not match undelivered first contact")
  }
  # Key: blank actual arm only for those never treated, with a reason
  if (!is.null(d$randomization_key) && "ACTARMCD" %in% names(d$randomization_key)) {
    k <- d$randomization_key; nt <- k$USUBJID[is.na(k$ACTARMCD)]
    if (!setequal(nt, s$USUBJID[s$TRTRCVFL == "N"])) add("randomization_key", "consistency", "Blank ACTARMCD does not match TRTRCVFL = N")
    if ("ARMNRS" %in% names(k) && any(is.na(k$ACTARMCD) & is.na(k$ARMNRS)))
      add("randomization_key", "conditional", "ACTARMCD blank without ARMNRS", sum(is.na(k$ACTARMCD) & is.na(k$ARMNRS)))
  }
  for (nm in c("adlb", "advs")) if (!is.null(d[[nm]]) && all(c("ANRLO", "ANRHI", "ANRIND") %in% names(d[[nm]]))) {
    x <- d[[nm]]; a <- as.numeric(x$AVAL); lo <- as.numeric(x$ANRLO); hi <- as.numeric(x$ANRHI)
    exp_ind <- ifelse(a < lo, "LOW", ifelse(a > hi, "HIGH", "NORMAL"))
    bad <- !is.na(exp_ind) & exp_ind != x$ANRIND
    if (any(bad)) add(nm, "consistency", "ANRIND does not agree with AVAL and the normal range", sum(bad))
  }

  if (length(issues)) do.call(rbind, issues) else
    data.frame(dataset = character(0), check = character(0), n = integer(0), message = character(0))
}

### 8: later versions are consistent supersets of earlier versions ####
# Returns what changed in ways a later version should not (empty if consistent).
# a: the earlier version, b: the later one (lists of data frames).
compare_versions <- function(a, b) {
  msgs <- character(0)
  if (is.null(a$adsl) || is.null(b$adsl)) return(msgs)
  gone <- setdiff(a$adsl$USUBJID, b$adsl$USUBJID)
  if (length(gone)) msgs <- c(msgs, sprintf("participants dropped between versions (%d)", length(gone)))
  m <- match(a$adsl$USUBJID, b$adsl$USUBJID); ok <- !is.na(m)
  # ch(): number of values that changed (both present and different)
  ch <- function(x, y) sum(!is.na(x) & !is.na(y) & as.character(x) != as.character(y))
  if (ch(a$adsl$RANDDT[ok], b$adsl$RANDDT[m[ok]])) msgs <- c(msgs, sprintf("randomization dates changed (%d)", ch(a$adsl$RANDDT[ok], b$adsl$RANDDT[m[ok]])))
  if (!is.null(a$randomization_key) && !is.null(b$randomization_key)) {
    m2 <- match(a$randomization_key$USUBJID, b$randomization_key$USUBJID); ok2 <- !is.na(m2)
    if (ch(a$randomization_key$ARMCD[ok2], b$randomization_key$ARMCD[m2[ok2]])) msgs <- c(msgs, "arm assignments changed")
  }
  if (!is.null(a$adae) && !is.null(b$adae) && nrow(a$adae)) {
    ka <- paste(a$adae$USUBJID, a$adae$AESEQ, a$adae$ASTDT, a$adae$AEDECOD)
    kb <- paste(b$adae$USUBJID, b$adae$AESEQ, b$adae$ASTDT, b$adae$AEDECOD)
    if (!all(ka %in% kb)) msgs <- c(msgs, sprintf("adverse events changed or dropped (%d)", sum(!ka %in% kb)))
  }
  if ("EOSSTT" %in% names(a$adsl) && "EOSSTT" %in% names(b$adsl)) {
    done <- ok & !is.na(a$adsl$EOSSTT) & a$adsl$EOSSTT != "ONGOING"
    n <- ch(a$adsl$EOSSTT[done], b$adsl$EOSSTT[m[done]])
    if (n) msgs <- c(msgs, sprintf("final study status changed (%d)", n))
  }
  msgs
}
# print_version_comparison(): print the result of compare_versions() for the
# command line; returns TRUE when the versions are consistent.
print_version_comparison <- function(a, b, label) {
  msgs <- compare_versions(a, b)
  cat(sprintf("Version comparison %s: %s\n", label, if (length(msgs)) paste(msgs, collapse = "; ") else "consistent"))
  length(msgs) == 0
}

### run on the configured versions ####
# Checks on study_config.yml itself: milestone and report dates, version order.
validate_config <- function(cfg) {
  issues <- list()
  # add(): record one problem
  add <- function(check, msg) issues[[length(issues) + 1]] <<-
    data.frame(dataset = "study_config", check = check, n = 1, message = msg, stringsAsFactors = FALSE)
  # iso(): empty, or a YYYY-MM-DD date?
  iso <- function(x) is.null(x) || identical(x, "") || !is.na(suppressWarnings(as.Date(as.character(x), format = "%Y-%m-%d")))
  for (k in names(cfg$milestones)) if (!iso(cfg$milestones[[k]]))
    add("type", paste0("milestones: ", k, " is not a YYYY-MM-DD date (leave \"\" if not yet known)"))
  prev <- NULL
  for (ver in cfg$data_versions) {
    for (k in c("data_as_of", "report_date", "meeting_date")) if (!iso(ver[[k]]))
      add("type", paste0("data version ", ver$id, ": ", k, " is not a YYYY-MM-DD date"))
    C <- as.Date(as.character(ver$data_as_of))
    rd <- if (is.null(ver$report_date) || ver$report_date == "") NA else as.Date(as.character(ver$report_date))
    md <- if (is.null(ver$meeting_date) || ver$meeting_date == "") NA else as.Date(as.character(ver$meeting_date))
    if (!is.na(rd) && rd < C) add("consistency", paste0("data version ", ver$id, ": report_date is before the data_as_of"))
    if (!is.na(md) && !is.na(rd) && md < rd) add("consistency", paste0("data version ", ver$id, ": meeting_date is before the report_date"))
    if (!is.null(prev) && C <= prev) add("order", paste0("data version ", ver$id, ": data versions must be listed oldest first"))
    # Report text (narrative): optional; if present it must be valid and match the template's keys
    if (!is.null(ver$narrative) && nzchar(ver$narrative)) {
      tmpl <- file.path(dirname(ver$narrative), "_template")
      for (part in c("open.yml", "closed/closed.yml")) {
        f <- file.path(ver$narrative, part); tf <- file.path(tmpl, part)
        if (!file.exists(f)) next
        y <- tryCatch(yaml::read_yaml(f), error = function(e) e)
        if (inherits(y, "error")) { add("narrative", paste0(f, " cannot be read: ", conditionMessage(y), " (check indentation and quotes)")); next }
        if (file.exists(tf)) {
          ty <- yaml::read_yaml(tf)
          bad <- setdiff(names(y), names(ty))
          if (length(bad)) add("narrative", paste0(f, ": unknown section(s) ", paste(bad, collapse = ", "), "; see ", tf))
          for (sec in intersect(names(y), names(ty))) if (is.list(ty[[sec]]) && length(ty[[sec]]) && is.list(y[[sec]])) {
            badk <- setdiff(names(y[[sec]]), names(ty[[sec]]))
            if (length(badk)) add("narrative", paste0(f, ": unknown entry in ", sec, ": ", paste(badk, collapse = ", ")))
          }
        }
      }
      if (file.exists(file.path(ver$narrative, "closed.yml")))
        add("narrative", paste0(ver$narrative, "/closed.yml must be inside the closed/ folder, so closed text never reaches the open report"))
    }
    prev <- C
  }
  if (length(issues)) do.call(rbind, issues) else
    data.frame(dataset = character(0), check = character(0), n = integer(0), message = character(0))
}

### Command line ####
# Run only with Rscript (not when the file is sourced): check study_config.yml,
# every data version, and each version against the one before; print the results.
if (sys.nframe() == 0) {
  cfg    <- yaml::read_yaml("config/study_config.yml")
  cres   <- validate_config(cfg)
  cat(sprintf("\n== study_config.yml: %d issue(s)\n", nrow(cres)))
  if (nrow(cres)) print(cres, row.names = FALSE)
  dd     <- utils::read.csv(cfg$dictionaries$data, stringsAsFactors = FALSE, na.strings = NULL)
  arms   <- utils::read.csv(cfg$dictionaries$arms, stringsAsFactors = FALSE)
  endpts <- utils::read.csv(cfg$dictionaries$endpoints, stringsAsFactors = FALSE, na.strings = "")
  vers <- list(); all_ok <- TRUE
  for (ver in cfg$data_versions) {
    d <- read_version(ver$folder, cfg$files)
    res <- validate_snapshot(d, cfg, dd, arms, endpts, as.Date(ver$data_as_of))
    cat(sprintf("\n== %s (data as of %s): %d issue(s)\n", ver$id, ver$data_as_of, nrow(res)))
    if (nrow(res)) { print(res, row.names = FALSE); all_ok <- FALSE }
    vers[[ver$id]] <- d
  }
  ids <- names(vers)
  for (j in seq_along(ids)[-1]) all_ok <- print_version_comparison(vers[[ids[j - 1]]], vers[[ids[j]]], paste(ids[j - 1], "->", ids[j])) && all_ok
  all_ok <- all_ok && nrow(cres) == 0
  cat(if (all_ok) "\nAll checks passed.\n" else "\nSome checks failed.\n")
}
