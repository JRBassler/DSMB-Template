# =============================================================================
# Module 12 - Serious adverse event listing.
#
# Participants with each seriousness criterion (death, life-threatening,
# hospitalization, disability, congenital anomaly, other medically important
# event), then every serious AE (AESER = Y) with its criteria, severity,
# relatedness, action taken, and outcome. Closed views: by the group received
# (TRTA). Open report: total and by site. Landscape pages in Word.
# =============================================================================

module <- list(
  description = "Serious adverse events: participants by seriousness criterion, and a listing of every serious event.",
  needs = list(datasets = c("adsl", "adae"), columns = list(adae = c("USUBJID", "AESER"))),
  # A message instead of the tab when there are no serious AEs
  check = function(cx) if (!any(cx$data$adae$AESER %in% "Y")) list(kind = "info", text = "No serious adverse events have been reported in this data version.") else TRUE,

  compute = function(cx) {
    # Serious AEs (AESER = Y) of randomized participants, and the
    # seriousness criteria columns present (SAE_CRITERIA)
    adsl <- cx$data$adsl[!is.na(cx$data$adsl$RANDDT), ]
    ae <- cx$data$adae[cx$data$adae$AESER %in% "Y" & cx$data$adae$USUBJID %in% adsl$USUBJID, ]
    crit <- SAE_CRITERIA[names(SAE_CRITERIA) %in% names(ae)]
    cols <- breakdown_cols(cx, adsl, "safety")
    # Rows: any SAE, then each criterion. Cells: participants n (%)
    # [events]; breakdowns masked when small in the open report.
    sets <- c(list(`Any serious adverse event` = rep(TRUE, nrow(ae))),
              setNames(lapply(names(crit), function(v) ae[[v]] %in% "Y"), indent(unname(crit))))
    has_new <- "NEWFL" %in% names(ae) && !is.null(cx$prior)
    by_crit <- data.frame(Criterion = names(sets), stringsAsFactors = FALSE)
    for (cn in names(cols)) {
      ids <- adsl$USUBJID[cols[[cn]]]; N <- length(ids)
      by_crit[[paste0(cn, " (N=", format(N, big.mark = ","), ")")]] <- vapply(seq_along(sets), function(k) {
        s <- sets[[k]] & ae$USUBJID %in% ids; n <- length(unique(ae$USUBJID[s]))
        if ((cn != "Total" || k > 1) && is_small(n, cx)) paste0("<", MIN_CELL_SIZE) else paste0(fmt_n_pct(n, N), " [", sum(s), "]")
      }, "")
    }
    if (has_new) by_crit$`New since last report` <- vapply(sets, function(sel) { s <- sel & ae$NEWFL %in% "Y"
      paste0(length(unique(ae$USUBJID[s])), " [", sum(s), "]") }, "")

    ### Listing ####
    g <- group_col(cx, "safety"); m <- match(ae$USUBJID, adsl$USUBJID)
    # has(): is column v in adae?
    has <- function(v) v %in% names(ae)
    # yn(): Y/N codes as Yes/No; other codes (e.g. PROBABLE) as recorded
    yn <- function(x) ifelse(x %in% "Y", "Yes", ifelse(x %in% "N", "No", ifelse(is.na(x), "", as.character(x))))
    # One row per SAE; the criteria it meets are listed together
    lst <- data.frame(Participant = ae$USUBJID, check.names = FALSE, stringsAsFactors = FALSE)
    if ("SITEID" %in% names(adsl)) lst$Site <- site_name(cx, adsl$SITEID[m])
    if (!is.null(g)) lst$Group <- as.character(adsl[[g]][m])
    if (has("ASTDY")) lst$`Study day` <- ae$ASTDY
    if (has("ASTDT")) lst$Onset <- fmt_date(ae$ASTDT, "%Y-%m-%d")
    if (has("AENDT")) lst$Resolved <- fmt_date(ae$AENDT, "%Y-%m-%d")
    if (has("AEDECOD")) lst$`Preferred term` <- ae$AEDECOD
    if (has("AEBODSYS")) lst$`Body system` <- ae$AEBODSYS
    lst$`Seriousness criteria` <- vapply(seq_len(nrow(ae)), function(i)
      paste(unname(crit)[vapply(names(crit), function(v) ae[[v]][i] %in% "Y", TRUE)], collapse = "; "), "")
    if (has("AESEV")) lst$Severity <- sentence_case(ae$AESEV)
    if (has("AEREL")) lst$Related <- yn(ae$AEREL)
    if (has("AEACN")) lst$`Action taken` <- sentence_case(ae$AEACN)
    if (has("AEOUT")) lst$Outcome <- sentence_case(ae$AEOUT)
    if (has("AEDESC")) lst$Description <- ae$AEDESC
    if (has_new) lst$New <- ifelse(ae$NEWFL %in% "Y", "New", "")
    lst <- lst[order(ae$USUBJID, if (has("ASTDT")) ae$ASTDT else seq_len(nrow(ae))), , drop = FALSE]; rownames(lst) <- NULL
    lst[] <- lapply(lst, function(x) { x <- as.character(x); x[is.na(x) | x == "NA"] <- ""; x })

    # Related: AEREL among related_values in study_config.yml (ae_rules())
    rel <- if (has("AEREL")) ae$AEREL %in% ae_rules(cx$cfg)$related else logical(0)
    kpis <- list(list(value = format(nrow(ae), big.mark = ","), label = "Serious adverse events",
                      sub = paste0("In ", length(unique(ae$USUBJID)), " participants")),
                 if (has_new) list(value = format(sum(ae$NEWFL %in% "Y"), big.mark = ","), label = "New since the last report",
                                   sub = paste0("In ", length(unique(ae$USUBJID[ae$NEWFL %in% "Y"])), " participants")),
                 if (has("AEREL")) list(value = format(sum(rel), big.mark = ","), label = "Judged related",
                                        sub = sprintf("%.0f%% of serious events", 100 * mean(rel))),
                 if ("AESHOSP" %in% names(ae)) list(value = format(sum(ae$AESHOSP %in% "Y"), big.mark = ","), label = "Led to hospitalization",
                                                    sub = "Required or prolonged hospitalization"))
    list(kpis = Filter(Negate(is.null), kpis), by_crit = by_crit, listing = lst)
  },

  report = function(cx, result) {
    by <- if (cx$closed) "Columns show the group participants actually received." else "Columns show sites."
    list(
      block_kpis(result$kpis),
      block_table(result$by_crit, title = "Participants with serious adverse events, by seriousness criterion",
        note = paste("n (%) = participants with at least one; [ ] = number of events. An event can meet more than one criterion.", by, small_note(cx))),
      block_table(result$listing, title = "Listing of serious adverse events", listing = TRUE, page_length = 15, landscape = TRUE,
        note = "Ordered by participant and onset date. Study day: days from randomization (day 0)."))
  }
)
