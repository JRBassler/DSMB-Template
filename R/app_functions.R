# =============================================================================
# app_functions.R - functions shared by modules
#
#   formatting       fmt_date(), fmt_n_pct(), fmt_num(), sentence_case()
#   groups           group_col(), group_levels(), breakdown_cols()
#   counts           count_table(), xtab(), with the open-report small-cell rule
#   report text      ntext(), text_or_reminder(), narrative_notice()
#   labels           var_label(), value_labels(), site_name()
#   plots            DSMB_COLOURS, theme_dsmb()
#   safety           ae_rules(), ae_categories(), SAE_CRITERIA, followup_years()
#
# =============================================================================

### Formatting ####

# fmt_date(): dates as text ("05 Jan 2027" by default); NA becomes "".
fmt_date <- function(x, fmt = "%d %b %Y") ifelse(is.na(x), "", format(as.Date(x), fmt))

# fmt_n_pct(): "n (pct%)" with a thousands separator, e.g. "1,234 (56.7%)".
# Only "n" when the denominator is 0 or missing.
fmt_n_pct <- function(n, d, digits = 1) {
  nn <- format(as.integer(n), big.mark = ",", trim = TRUE)
  ifelse(is.na(d) | d == 0, nn, sprintf(paste0("%s (%.", digits, "f%%)"), nn, 100 * n / d))
  }

# sentence_case(): "NOT MEETING INCLUSION CRITERIA" -> "Not meeting inclusion criteria"
sentence_case <- function(x) { 
  x <- tolower(as.character(x)); paste0(toupper(substr(x, 1, 1)), substring(x, 2)) 
  }

# fmt_num(): a number with fixed decimals and a thousands separator; NA -> "".
fmt_num <- function(x, digits = 1) ifelse(is.na(x), "", formatC(x, format = "f", digits = digits, big.mark = ","))

# group_col(): the grouping column for a summary in this view: the arm in closed views
# ("efficacy" = planned arm, "safety" = actual arm), or NULL in the open view.
group_col <- function(cx, type = c("efficacy", "safety")) {
  type <- match.arg(type)
  if (!cx$closed) return(NULL)
  if (type == "efficacy") cx$grp_efficacy else cx$grp_safety
  }

# group_levels(): the groups present in x, in factor order (study groups) or
# sorted (anything else).
group_levels <- function(x) if (is.factor(x)) levels(droplevels(x)) else sort(unique(stats::na.omit(x)))

# count_table(): participants meeting each condition, by group and in total.
#   rows:  named list of logical vectors, one per row, over the rows of `df`
#   df:    participant-level data (one row per participant)
#   grp:   grouping column name, or NULL for a total only
#   pct:   show percentages of the participants in each column
# Returns a data frame: first column = row labels, then one column per group,
# then Total.
count_table <- function(rows, df, grp = NULL, pct = TRUE, label = "") {
  cols <- if (is.null(grp)) list() else lapply(setNames(group_levels(df[[grp]]), 
                                                        group_levels(df[[grp]])), 
                                               function(g) df[[grp]] %in% g)
  cols[["Total"]] <- rep(TRUE, nrow(df))
  out <- data.frame(x = names(rows), stringsAsFactors = FALSE, check.names = FALSE)
  names(out) <- label
  for (cn in names(cols)) {
    inc <- cols[[cn]]; d <- sum(inc)
    hdr <- paste0(cn, " (N=", d, ")")
    out[[hdr]] <- vapply(rows, function(r) if (pct) fmt_n_pct(sum(r & inc, na.rm = TRUE), d) 
                         else as.character(sum(r & inc, na.rm = TRUE)), "")
    }
  out
  }

### Report text (reports/<version>/open.yml and closed/closed.yml) ####
# ntext(): the text at a path of keys in the report text file, e.g.
# ntext(cx, "executive_summary", "overview"); "" if blank or missing.
# closed = TRUE reads the closed-report file (closed views only).
ntext <- function(cx, ..., closed = FALSE) {
  src <- if (closed) cx$narrative_closed else cx$narrative
  if (is.null(src)) return("")
  x <- src$text
  for (k in c(...)) { if (is.null(x[[k]])) return(""); x <- x[[k]] }
  x <- trimws(paste(x, collapse = "\n"))
  if (is.na(x)) "" else x
  }

# text_or_reminder(): a text block for the report, or, when nothing has been
# written yet, an on-screen reminder saying where to write it.
text_or_reminder <- function(cx, title, ..., closed = FALSE) {
  t <- ntext(cx, ..., closed = closed)
  f <- sub("^\\./", "", if (closed) cx$narrative_closed$file else cx$narrative$file)
  if (nzchar(t)) return(block_text(t, title = title))
  block_text(paste0("*No text entered yet. Add it under `", 
                    paste(c(...), collapse = ": "), "` in ", f, ".*"),
             title = title, screen_only = TRUE)
  }

# narrative_notice(): an on-screen notice when the report text was carried
# forward from an earlier report and has not been updated yet.
narrative_notice <- function(cx, closed = FALSE) {
  n <- if (closed) cx$narrative_closed else cx$narrative
  if (is.null(n) || n$source == "this report") return(NULL)
  block_text(paste0("**Report text:** ", n$source, ". Write this report's text in `",
                    file.path(cx$version$narrative, 
                              if (closed) "closed/closed.yml" else "open.yml"), "`."), 
             screen_only = TRUE)
  }

### Labels ####
# var_label(): a variable's label from the data dictionary (e.g. STRAT1R -> its label).
var_label <- function(cx, dataset, var) {
  l <- cx$dd$label[cx$dd$dataset == dataset & cx$dd$variable == var]
  if (length(l) && nzchar(l[1])) l[1] else var
  }

# var_name(): a column's label followed by its name, e.g. "Study Site
# Identifier (SITEID)"; just the name if it has no label.
var_name <- function(cx, dataset, var) {
  l <- var_label(cx, dataset, var)
  if (identical(l, var)) var else paste0(l, " (", var, ")")
  }

# value_labels(): coded values -> labels, using value_labels in the data dictionary when given.
value_labels <- function(cx, dataset, var, x) {
  r <- cx$dd[cx$dd$dataset == dataset & cx$dd$variable == var, ]
  if (!nrow(r) || !nzchar(r$value_labels[1])) return(x)
  v <- strsplit(r$values[1], "|", fixed = TRUE)[[1]]; l <- strsplit(r$value_labels[1], "|", fixed = TRUE)[[1]]
  out <- l[match(as.character(x), v)]; ifelse(is.na(out), as.character(x), out)
}

# site_name(): site codes -> site names from config/sites.csv.
site_name <- function(cx, id) {
  if (is.null(cx$sites) || !"SITENAME" %in% names(cx$sites)) return(id)
  n <- cx$sites$SITENAME[match(id, cx$sites$SITEID)]; ifelse(is.na(n) | !nzchar(n), id, n)
}

# blank_na(): blank text -> NA, so "" and missing are treated alike.
blank_na <- function(x) { 
  x <- as.character(x); x[!is.na(x) & !nzchar(trimws(x))] <- NA; x 
  }

### Small cells ####
# In the open report, counts from 1 to MIN_CELL_SIZE - 1 in breakdowns (by site
# or by reason) are shown as "<MIN_CELL_SIZE". Totals are never suppressed, and
# the closed report shows exact counts.
# is_small(): TRUE for counts the rule hides (open report, 1 to MIN_CELL_SIZE - 1).
is_small <- function(n, cx) !cx$closed & !is.na(n) & n > 0 & n < MIN_CELL_SIZE

# small_note(): the sentence explaining the rule, for table notes (open report only).
small_note <- function(cx) if (cx$closed) NULL else
  paste0("Counts of 1 to ", 
         MIN_CELL_SIZE - 1, " are shown as <", 
         MIN_CELL_SIZE, " (MIN_CELL_SIZE in R/settings.R).")

# breakdown_cols(): columns for breakdowns: study groups in closed views, sites (OPEN_GROUP_BY)
# in the open view. Returns a named list of logical vectors over df's rows.
# `by` overrides the choice; `total` adds a Total column.
breakdown_cols <- function(cx, df, type = c("efficacy", "safety"), by = NULL, total = TRUE) {
  type <- match.arg(type)
  if (is.null(by)) by <- if (cx$closed) group_col(cx, type) else cx$open_by
  out <- list()
  if (!is.null(by) && by %in% names(df)) {
    lv <- group_levels(df[[by]])
    labs <- if (by == "SITEID") site_name(cx, lv) else as.character(lv)
    for (k in seq_along(lv)) out[[labs[k]]] <- df[[by]] %in% lv[k]
    }
  if (total) out[["Total"]] <- rep(TRUE, nrow(df))
  out
  }

# xtab(): participants by category, one row per condition, one column per breakdown.
#   rows:  named list of logical vectors over df (one row per participant)
#   cols:  from breakdown_cols()
#   pct:   percentage of the column's participants
#   small: rows the open-report small-cell rule applies to in every column
#          (reasons); in the open view it also applies to every row of the
#          site columns (everything except Total) unless site_small = FALSE
#   denom: optional named list of denominators per column (default: column size)
# Returns a data frame with one column per breakdown, headed "name (N=...)".
xtab <- function(rows, cols, cx, label = "", pct = TRUE, small = NULL, denom = NULL, site_small = TRUE) {
  if (is.null(small)) small <- rep(FALSE, length(rows))
  out <- data.frame(x = names(rows), stringsAsFactors = FALSE, check.names = FALSE); names(out) <- label
  for (cn in names(cols)) {
    inc <- cols[[cn]]; d <- if (is.null(denom)) sum(inc) else denom[[cn]]
    out[[paste0(cn, " (N=", format(d, big.mark = ","), ")")]] <- vapply(seq_along(rows), function(i) {
      n <- sum(rows[[i]] & inc, na.rm = TRUE)
      if ((small[i] || (site_small && cn != "Total")) && is_small(n, cx)) 
        paste0("<", MIN_CELL_SIZE) else if (pct) fmt_n_pct(n, d) else format(n, big.mark = ",")
    }, "")
    }
  out
}

# indent(): indent a sub-row label (reasons under a category). Leading spaces mark the
# row as indented; the app and the Word report both show it indented.
indent <- function(x) paste0("    ", x)

### Plots ####
# Colours and theme shared by every plot, so screen and Word look the same.
# DSMB_COLOURS: one colour per study group or series, in order.
DSMB_COLOURS <- c("#1E5B6E", "#C08A2E", "#7A4E7E", "#4E7D5B", "#8592A1", "#B5553C", "#2E8FA3", "#5A6574")   # %USER:OPTION% plot colours, in order of use

# theme_dsmb(): a light ggplot2 theme: no minor grid lines, legend on top.
theme_dsmb <- function(base_size = 10) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(text = ggplot2::element_text(colour = "#1F2A37"),
                   axis.text = ggplot2::element_text(colour = "#5A6574"),
                   axis.title = ggplot2::element_text(colour = "#5A6574", 
                                                      size = base_size * 0.9),
                   panel.grid.minor = ggplot2::element_blank(),
                   panel.grid.major = ggplot2::element_line(colour = "#E6EAEF"),
                   strip.text = ggplot2::element_text(face = "bold", hjust = 0),
                   legend.position = "top", 
                   legend.justification = "left", 
                   legend.title = ggplot2::element_blank(),
                   plot.title.position = "plot")
  }

### Safety ####
# ae_rules(): the trial's definitions of a related and a severe AE, from
# adverse_events: in config/study_config.yml. Defaults: related when AEREL is
# "Y"; severe when AESEV is "SEVERE" or the toxicity grade (AETOXGR) is 3 or
# higher.
ae_rules <- function(cfg = NULL) {
  a <- if (is.null(cfg)) NULL else cfg$adverse_events
  rel <- as.character(unlist(a$related_values))
  sev <- as.character(unlist(a$severe_values))
  grade <- suppressWarnings(as.numeric(a$severe_grade))
  list(related = if (length(rel)) rel else "Y",
       severe = if (length(sev)) sev else "SEVERE",
       grade = if (length(grade) == 1 && !is.na(grade)) grade else 3)
  }

# ae_categories(): standard AE categories as logical vectors over the rows of
# adae. Related and severe follow ae_rules(cfg). Stopping or pausing: action
# taken with the intervention (AEACN). A category is left out when its column
# is missing.
ae_categories <- function(ae, cfg = NULL) {
  r <- ae_rules(cfg)
  has <- function(v) v %in% names(ae)   # is a column present?
  out <- list(`Any adverse event` = rep(TRUE, nrow(ae)))
  if (has("AESER")) out[["Serious adverse event"]] <- ae$AESER %in% "Y"
  if (has("AESEV") || has("AETOXGR")) out[["Severe adverse event"]] <-
    (if (has("AESEV")) ae$AESEV %in% r$severe else FALSE) | (if (has("AETOXGR")) 
      suppressWarnings(as.numeric(ae$AETOXGR)) >= r$grade & !is.na(ae$AETOXGR) else FALSE)
  if (has("AEREL")) out[["Related adverse event"]] <- ae$AEREL %in% r$related
  if (has("AEACN")) {
    out[["Led to stopping the intervention"]] <- ae$AEACN %in% "DRUG WITHDRAWN"
    out[["Led to pausing the intervention"]] <- ae$AEACN %in% "DRUG INTERRUPTED"
  }
  if (has("AESDTH") || has("AEOUT")) out[["Fatal adverse event"]] <-
    (if (has("AESDTH")) ae$AESDTH %in% "Y" else FALSE) | (if (has("AEOUT")) 
      ae$AEOUT %in% "FATAL" else FALSE)
  out
  }

# ae_rules_text(): the related and severe definitions in words, for table notes.
ae_rules_text <- function(cfg = NULL) {
  r <- ae_rules(cfg)
  paste0("Related: causality (AEREL) = ", paste(r$related, collapse = " or "),
         ". Severe: severity (AESEV) = ", paste(r$severe, collapse = " or "),
         ", or toxicity grade (AETOXGR) ", r$grade, " or higher. ",
         "Stopping or pausing: action taken with the intervention.")
  }

# SAE_CRITERIA: seriousness criteria columns in adae -> labels.
SAE_CRITERIA <- c(AESDTH = "Death", 
                  AESLIFE = "Life-threatening", 
                  AESHOSP = "Hospitalization",
                  AESDISAB = "Disability or incapacity", 
                  AESCONG = "Congenital anomaly", 
                  AESMIE = "Other medically important event")

# followup_years(): years each participant has been followed: randomization to the end of study,
# death, or the data date, whichever is first.
followup_years <- function(adsl, asof) {
  end <- rep(asof, nrow(adsl))
  if ("EOSDT" %in% names(adsl)) end <- pmin(end, adsl$EOSDT, na.rm = TRUE)
  if ("DTHDT" %in% names(adsl)) end <- pmin(end, adsl$DTHDT, na.rm = TRUE)
  pmax(0, as.numeric(end - adsl$RANDDT)) / 365.25
}
