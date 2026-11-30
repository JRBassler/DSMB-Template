# =============================================================================
# outliers.R - flag potential statistical outliers in continuous variables.
#
# Nothing is changed or removed: these functions only report which values are
# unusually far from the rest, so the DSMB can look at them. The rule and its
# cutoff are set in R/settings.R (OUTLIER_METHOD, OUTLIER_CUTOFF).
#
# References
#   Iglewicz B, Hoaglin DC. How to Detect and Handle Outliers. ASQC Basic
#     References in Quality Control: Statistical Techniques, vol. 16; 1993.
#   NIST/SEMATECH e-Handbook of Statistical Methods, section 1.3.5.17,
#     Detection of Outliers. https://www.itl.nist.gov/div898/handbook/eda/section3/eda35h.htm
#   Leys C, Ley C, Klein O, Bernard P, Licata L. Detecting outliers: do not use
#     standard deviation around the mean, use absolute deviation around the
#     median. J Exp Soc Psychol. 2013;49(4):764-766. doi:10.1016/j.jesp.2013.03.013
#   Tukey JW. Exploratory Data Analysis. Addison-Wesley; 1977.
#   Hubert M, Vandervieren E. An adjusted boxplot for skewed distributions.
#     Comput Stat Data Anal. 2008;52(12):5186-5201.
# =============================================================================

# Fences for one variable. Returns lower/upper limits in the variable's own
# units (useful as reference lines on a plot), a per-value score where the
# method has one, and a message when the check cannot be done.
outlier_fences <- function(x, 
                           method = OUTLIER_METHOD,
                           cutoff = OUTLIER_CUTOFF[[method]],
                           min_n = OUTLIER_MIN_N) {
  x <- x[!is.na(x)]
  out <- list(method = method, cutoff = cutoff, n = length(x), lower = NA_real_, upper = NA_real_,
              center = NA_real_, scale = NA_real_, message = NA_character_)
  if (length(x) < min_n) {
    out$message <- sprintf("Not enough data: %d values (at least %d needed).", length(x), min_n)
    return(out)
  }
  if (method == "modz") {
    # Modified z-score, M = 0.6745 * (x - median) / MAD, with MAD the raw median
    # absolute deviation. Equivalent to (x - median) / (1.4826 * MAD), which is
    # what stats::mad() returns by default.
    med <- stats::median(x); s <- stats::mad(x)          # s = 1.4826 * raw MAD
    if (s == 0) {
      out$message <- "Cannot compute: more than half of the values are identical (MAD = 0). Try OUTLIER_METHOD = \"tukey\"."
      return(out)
    }
    out$center <- med; out$scale <- s
    out$lower <- med - cutoff * s; out$upper <- med + cutoff * s
  } else if (method == "tukey") {
    q <- stats::quantile(x, c(0.25, 0.75), names = FALSE, type = 7); iqr <- q[2] - q[1]
    out$center <- stats::median(x); out$scale <- iqr
    out$lower <- q[1] - cutoff * iqr; out$upper <- q[2] + cutoff * iqr
  } else if (method == "adjbox") {
    if (!requireNamespace("robustbase", quietly = TRUE))
      stop("OUTLIER_METHOD = \"adjbox\" needs the 'robustbase' package: install.packages(\"robustbase\")", call. = FALSE)
    q <- stats::quantile(x, c(0.25, 0.75), names = FALSE, type = 7); iqr <- q[2] - q[1]
    mc <- robustbase::mc(x)
    a <- if (mc >= 0) c(-4, 3) else c(-3, 4)               # Hubert & Vandervieren (2008) fences
    out$center <- stats::median(x); out$scale <- iqr
    out$lower <- q[1] - cutoff * exp(a[1] * mc) * iqr; out$upper <- q[2] + cutoff * exp(a[2] * mc) * iqr
  } else {
    stop("Unknown OUTLIER_METHOD \"", method, "\". Use \"modz\", \"tukey\", or \"adjbox\" (see R/settings.R).", call. = FALSE)
  }
  out
}

# Flag outliers in a long dataset (one row per value), within groups.
#   data:     data frame, e.g. adlb, advs, or adsl
#   value:    name of the numeric column to check (AVAL for BDS data)
#   group_by: columns defining the groups (default: each parameter at each visit);
#             columns not present in the data are ignored, so adsl works too
#   scale:    "LINEAR" (default) or "LOG". With "LOG" the rule is applied to
#             log(value), which suits right-skewed variables such as many lab
#             values; the fences are converted back to the original units.
#             Set per parameter in the endpoint dictionary (OUTLIER_SCALE).
#             Values <= 0 cannot be logged and are reported, not checked.
# Returns one row per value with the group's fences (original units), the
# modified z-score (method "modz" only; on the log scale when scale = "LOG"),
# and OUTLIER = "Y" or blank. Arms are pooled.
flag_outliers <- function(data, 
                          value = "AVAL", 
                          group_by = OUTLIER_GROUP_BY,
                          method = OUTLIER_METHOD, 
                          cutoff = OUTLIER_CUTOFF[[method]],
                          min_n = OUTLIER_MIN_N, 
                          scale = "LINEAR") {
  scale <- toupper(if (is.null(scale) || is.na(scale) || !nzchar(scale)) "LINEAR" else scale)
  if (!scale %in% c("LINEAR", "LOG")) stop("scale must be \"LINEAR\" or \"LOG\".", call. = FALSE)
  group_by <- intersect(group_by, names(data))
  key <- if (length(group_by)) interaction(data[group_by], drop = TRUE, lex.order = TRUE) else factor(rep("all", nrow(data)))
  x <- suppressWarnings(as.numeric(data[[value]]))
  res <- data.frame(data, SCALE = scale, LOWER = NA_real_, UPPER = NA_real_, SCORE = NA_real_,
                    OUTLIER = NA_character_, CHECK_NOTE = NA_character_, stringsAsFactors = FALSE)
  nonpos <- scale == "LOG" & !is.na(x) & x <= 0
  res$CHECK_NOTE[nonpos] <- "Not checked: value is zero or negative, so it cannot be put on the log scale."
  tx <- if (scale == "LOG") ifelse(nonpos, NA, log(pmax(x, .Machine$double.xmin))) else x
  back <- if (scale == "LOG") exp else identity
  for (g in levels(key)) {
    i <- which(key == g)
    f <- outlier_fences(tx[i], method, cutoff, min_n)
    if (!is.na(f$message)) { res$CHECK_NOTE[i] <- ifelse(nonpos[i], res$CHECK_NOTE[i], f$message); next }
    res$LOWER[i] <- back(f$lower); res$UPPER[i] <- back(f$upper)
    if (method == "modz") res$SCORE[i] <- (tx[i] - f$center) / f$scale
    res$OUTLIER[i] <- ifelse(!is.na(tx[i]) & (tx[i] < f$lower | tx[i] > f$upper), "Y", NA)
  }
  res
}

# One-line description of the rule in force, for table footnotes and the tab.
outlier_rule_text <- function(method = OUTLIER_METHOD, cutoff = OUTLIER_CUTOFF[[method]], scale = "LINEAR") {
  txt <- switch(method,
    modz   = sprintf("Potential outlier: modified z-score |M| > %s, where M = 0.6745 x (value - median) / MAD (Iglewicz & Hoaglin, 1993). Computed within each parameter and visit, arms pooled.", cutoff),
    tukey  = sprintf("Potential outlier: below Q1 - %s x IQR or above Q3 + %s x IQR (Tukey's fences, 1977). Computed within each parameter and visit, arms pooled.", cutoff, cutoff),
    adjbox = sprintf("Potential outlier: outside the adjusted boxplot fences with k = %s (Hubert & Vandervieren, 2008). Computed within each parameter and visit, arms pooled.", cutoff),
    method)
  if (identical(toupper(scale), "LOG")) txt <- paste(txt, "Applied to log-transformed values; limits shown in original units.")
  txt
}

### For the Outlier review tab ####
# The continuous variables a data version offers, found from the dictionaries:
# numeric adsl columns in config/data_dictionary.csv, and continuous outcomes
# in config/endpoint_dictionary.csv (with their OUTLIER_SCALE).
outlier_variables <- function(cx) {
  out <- list()
  adsl <- cx$data$adsl; dd <- cx$dd
  if (!is.null(adsl) && !is.null(dd)) {
    num <- dd[dd$dataset == "adsl" & dd$type %in% c("numeric", "integer") & dd$variable %in% names(adsl), , drop = FALSE]
    for (i in seq_len(nrow(num))) if (is.numeric(adsl[[num$variable[i]]]))
      out[[length(out) + 1]] <- data.frame(key = num$variable[i], label = num$label[i], unit = if (is.na(num$units[i])) "" else num$units[i],
                                           source = "adsl", scale = "LINEAR", stringsAsFactors = FALSE)
  }
  ep <- cx$endpts
  if (!is.null(ep) && nrow(ep)) {
    ep[is.na(ep)] <- ""
    for (j in which(tolower(ep$TYPE) == "continuous" & ep$SOURCE %in% names(cx$data))) {
      ds <- cx$data[[ep$SOURCE[j]]]
      if (!"PARAMCD" %in% names(ds) || !any(ds$PARAMCD %in% ep$PARAMCD[j])) next
      out[[length(out) + 1]] <- data.frame(key = ep$PARAMCD[j], label = ep$PARAM[j], unit = ep$UNIT[j], source = ep$SOURCE[j],
        scale = if ("OUTLIER_SCALE" %in% names(ep) && toupper(ep$OUTLIER_SCALE[j]) == "LOG") "LOG" else "LINEAR", stringsAsFactors = FALSE)
    }
  }
  if (!length(out)) return(data.frame(key = character(0), label = character(0), unit = character(0), source = character(0), scale = character(0)))
  v <- do.call(rbind, out); v[!duplicated(v$key), , drop = FALSE]
}
# outlier_variable_label(): "Label (unit)" for each variable
outlier_variable_label <- function(v) paste0(v$label, ifelse(nzchar(v$unit), paste0(" (", v$unit, ")"), ""))
# outlier_variable_choices(): the variables the Outlier review tab offers, as
# named choices for its Display options panel ("All continuous variables" first)
outlier_variable_choices <- function(cx) {
  v <- outlier_variables(cx)
  c(`All continuous variables` = "all", stats::setNames(v$key, outlier_variable_label(v)))
}

# Every value of every variable (randomized participants), flagged with the
# chosen rule. scale_mode: "dictionary" (each variable's OUTLIER_SCALE),
# "linear", or "log". One row per value.
outlier_scan <- function(cx, vars = outlier_variables(cx), method = OUTLIER_METHOD,
                         cutoff = OUTLIER_CUTOFF[[method]], scale_mode = "dictionary") {
  adsl <- cx$data$adsl; adsl <- adsl[!is.na(adsl$RANDDT), , drop = FALSE]
  res <- lapply(seq_len(nrow(vars)), function(i) {
    v <- vars[i, ]
    sc <- switch(scale_mode, linear = "LINEAR", log = "LOG", v$scale)
    if (v$source == "adsl") {
      f <- flag_outliers(adsl[, c("USUBJID", v$key)], value = v$key, group_by = character(0),
                         method = method, cutoff = cutoff, scale = sc)
      f$AVISITN <- NA_real_; f$VALUE <- f[[v$key]]
    } else {
      ds <- cx$data[[v$source]]; ds <- ds[ds$PARAMCD %in% v$key & ds$USUBJID %in% adsl$USUBJID & !is.na(ds$AVAL), , drop = FALSE]
      f <- flag_outliers(ds, method = method, cutoff = cutoff, scale = sc); f$VALUE <- f$AVAL
    }
    data.frame(key = v$key, USUBJID = f$USUBJID, AVISITN = f$AVISITN, VALUE = suppressWarnings(as.numeric(f$VALUE)),
               SCALE = f$SCALE, LOWER = f$LOWER, UPPER = f$UPPER, SCORE = f$SCORE, OUTLIER = f$OUTLIER,
               CHECK_NOTE = f$CHECK_NOTE, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, res)
  if (is.null(out)) out <- data.frame(key = character(0), USUBJID = character(0), AVISITN = numeric(0), VALUE = numeric(0),
                                      SCALE = character(0), LOWER = numeric(0), UPPER = numeric(0), SCORE = numeric(0),
                                      OUTLIER = character(0), CHECK_NOTE = character(0))
  out[!is.na(out$VALUE), , drop = FALSE]
}
