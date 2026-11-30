# =============================================================================
# find_outliers.R - list potential outliers in every continuous variable of a
# data version, using the rule set in R/settings.R. A preview of what the outlier
# tab will show; nothing in the data is changed.
#
#   Rscript tools/find_outliers.R            # latest data version
#   Rscript tools/find_outliers.R M03        # a named version
#
# Continuous variables are found from the dictionaries, not hard-coded:
#   - numeric ADSL columns in config/data_dictionary.csv (e.g., AGE, BMIBL)
#   - continuous parameters in config/endpoint_dictionary.csv (TYPE = continuous),
#     checked on the log scale when OUTLIER_SCALE = LOG
# =============================================================================
source("R/settings.R"); source("R/outliers.R"); source("tools/validate_data.R")

# find_outliers(): check every continuous value in one data version (the
# latest if version_id is NULL). Returns one row per value checked, with the
# limits, score, OUTLIER = "Y" for flagged values, and CHECK_NOTE when a group
# was too small to check; the version id is kept as attribute "version".
find_outliers <- function(version_id = NULL, cfg = yaml::read_yaml("config/study_config.yml")) {
  ver <- if (is.null(version_id)) cfg$data_versions[[length(cfg$data_versions)]] else Filter(function(z) z$id == version_id, cfg$data_versions)[[1]]
  d <- read_version(ver$folder, cfg$files)
  dd <- utils::read.csv(cfg$dictionaries$data, stringsAsFactors = FALSE, na.strings = NULL)
  ep <- utils::read.csv(cfg$dictionaries$endpoints, stringsAsFactors = FALSE, na.strings = "")
  out <- list()
  # Subject-level numeric variables: one value per participant, no visit grouping
  num_adsl <- dd$variable[dd$dataset == "adsl" & dd$type %in% c("numeric", "integer") & dd$variable %in% names(d$adsl)]
  for (v in num_adsl) {
    f <- flag_outliers(d$adsl[, c("USUBJID", v)], value = v, group_by = character(0))
    out[[v]] <- data.frame(DATASET = "adsl", VARIABLE = v, SCALE = f$SCALE, AVISITN = NA, USUBJID = f$USUBJID, VALUE = f[[v]],
                           LOWER = f$LOWER, UPPER = f$UPPER, SCORE = f$SCORE, OUTLIER = f$OUTLIER, CHECK_NOTE = f$CHECK_NOTE)
  }
  # Continuous endpoint parameters: within each parameter and visit
  for (k in which(ep$TYPE == "continuous" & ep$SOURCE %in% names(d))) {
    ds <- d[[ep$SOURCE[k]]]; ds <- ds[ds$PARAMCD == ep$PARAMCD[k], ]
    if (!nrow(ds)) next
    sc <- if ("OUTLIER_SCALE" %in% names(ep)) ep$OUTLIER_SCALE[k] else NA
    f <- flag_outliers(ds, scale = sc)
    out[[ep$PARAMCD[k]]] <- data.frame(DATASET = ep$SOURCE[k], VARIABLE = ep$PARAMCD[k], SCALE = f$SCALE, AVISITN = f$AVISITN,
                                       USUBJID = f$USUBJID, VALUE = f$AVAL, LOWER = f$LOWER, UPPER = f$UPPER,
                                       SCORE = f$SCORE, OUTLIER = f$OUTLIER, CHECK_NOTE = f$CHECK_NOTE)
  }
  res <- do.call(rbind, out); rownames(res) <- NULL
  attr(res, "version") <- ver$id
  res
}

# Command line: print the rule, counts checked and flagged per variable,
# groups not checked, and every flagged value.
if (sys.nframe() == 0) {
  args <- commandArgs(trailingOnly = TRUE)
  res <- find_outliers(if (length(args)) args[1] else NULL)
  cat(outlier_rule_text(), "\n\n")
  cat("Data version:", attr(res, "version"), "\n\n")
  agg <- aggregate(cbind(checked = !is.na(res$VALUE) & is.na(res$CHECK_NOTE), flagged = res$OUTLIER %in% "Y") ~ VARIABLE + SCALE,
                   data = res, FUN = sum)
  print(agg, row.names = FALSE)
  notes <- unique(res[!is.na(res$CHECK_NOTE), c("VARIABLE", "AVISITN", "CHECK_NOTE")])
  if (nrow(notes)) { cat("\nNot checked:\n"); print(notes, row.names = FALSE) }
  fl <- res[res$OUTLIER %in% "Y", c("VARIABLE", "AVISITN", "USUBJID", "VALUE", "LOWER", "UPPER", "SCORE")]
  cat("\nFlagged values:\n"); print(transform(fl, LOWER = round(LOWER, 1), UPPER = round(UPPER, 1), SCORE = round(SCORE, 1)), row.names = FALSE)
}
