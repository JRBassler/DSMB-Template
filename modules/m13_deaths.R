# =============================================================================
# Module 13 - Deaths.
#
# Deaths by cause category (DTHCAT), new since the last report (DTHNEWFL), by
# the group received (closed) or by site (open); and a listing with the date,
# study day, cause (DTHCAUS), and the fatal adverse event, if one is recorded.
# =============================================================================

module <- list(
  description = "Deaths by cause category, new since the last report, and a listing with date and cause of death.",
  needs = list(datasets = "adsl", columns = list(adsl = c("USUBJID", "RANDDT", "DTHFL"))),
  # A message instead of the tab when nobody has died
  check = function(cx) if (!any(cx$data$adsl$DTHFL %in% "Y")) list(kind = "info", text = "No deaths have been reported in this data version.") else TRUE,

  compute = function(cx) {
    adsl <- cx$data$adsl[!is.na(cx$data$adsl$RANDDT), ]
    # Deaths (DTHFL = Y) among randomized participants
    dead <- adsl$DTHFL %in% "Y"
    # has(): is column v in adsl?
    has <- function(v) v %in% names(adsl)
    cols <- breakdown_cols(cx, adsl, "safety")
    has_new <- has("DTHNEWFL") && !is.null(cx$prior)
    # Rows: deaths, then each cause category (DTHCAT), then new since the
    # last report
    rows <- list(Deaths = dead)
    if (has("DTHCAT")) {
      cat_ <- blank_na(adsl$DTHCAT); cat_[dead & is.na(cat_)] <- "Not recorded"
      for (k in names(sort(table(cat_[dead]), decreasing = TRUE))) rows[[indent(sentence_case(k))]] <- dead & cat_ %in% k
    }
    if (has_new) rows[["New since the last report"]] <- adsl$DTHNEWFL %in% "Y"
    small <- c(FALSE, rep(TRUE, length(rows) - 1)); if (has_new) small[length(small)] <- FALSE   # categories are breakdowns; "new" is a total
    tab <- xtab(rows, cols, cx, label = " ", small = small)

    # Listing: one row per death, with the fatal AE (AESDTH = Y or
    # AEOUT = FATAL) where recorded, in date order
    d <- adsl[dead, , drop = FALSE]
    g <- group_col(cx, "safety")
    lst <- data.frame(Participant = d$USUBJID, check.names = FALSE, stringsAsFactors = FALSE)
    if (has("SITEID")) lst$Site <- site_name(cx, d$SITEID)
    if (!is.null(g)) lst$Group <- as.character(d[[g]])
    if (has("DTHDT")) { lst$`Date of death` <- fmt_date(d$DTHDT, "%Y-%m-%d")
                        lst$`Study day` <- as.numeric(d$DTHDT - d$RANDDT) }
    if (has("DTHCAT")) lst$`Cause category` <- sentence_case(blank_na(d$DTHCAT))
    if (has("DTHCAUS")) lst$Cause <- d$DTHCAUS
    ae <- cx$data$adae
    if (!is.null(ae) && "AEDECOD" %in% names(ae)) {
      fatal <- ae[(if ("AESDTH" %in% names(ae)) ae$AESDTH %in% "Y" else FALSE) | (if ("AEOUT" %in% names(ae)) ae$AEOUT %in% "FATAL" else FALSE), ]
      lst$`Fatal adverse event` <- vapply(d$USUBJID, function(u) paste(unique(fatal$AEDECOD[fatal$USUBJID == u]), collapse = "; "), "")
    }
    if (has("TRTEDT")) lst$`Last intervention` <- fmt_date(d$TRTEDT, "%Y-%m-%d")
    if (has_new) lst$New <- ifelse(d$DTHNEWFL %in% "Y", "New", "")
    if (has("DTHDT")) lst <- lst[order(d$DTHDT), , drop = FALSE]
    rownames(lst) <- NULL
    lst[] <- lapply(lst, function(x) { x <- as.character(x); x[is.na(x) | x == "NA"] <- ""; x })
    list(tab = tab, listing = lst, n = sum(dead), n_new = if (has_new) sum(adsl$DTHNEWFL %in% "Y") else NA)
  },

  report = function(cx, result) {
    by <- if (cx$closed) "Columns show the group participants actually received." else "Columns show sites."
    list(
      block_kpis(Filter(Negate(is.null), list(
        list(value = as.character(result$n), label = "Deaths", sub = sprintf("Data as of %s", fmt_date(cx$data_as_of, "%d %B %Y"))),
        if (!is.na(result$n_new)) list(value = as.character(result$n_new), label = "New since the last report", sub = "Not in the previous data version")))),
      block_table(result$tab, title = "Deaths by cause category", note = paste("n (% of the column).", by, small_note(cx))),
      block_table(result$listing, title = "Listing of deaths", landscape = ncol(result$listing) > 8,
        note = "Ordered by date of death. Study day: days from randomization (day 0). Fatal adverse event: the AE recorded as resulting in death."))
  }
)
