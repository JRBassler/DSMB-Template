# =============================================================================
# Module 5 - CONSORT flow diagram.
#
# Flow from screening through randomization, intervention, follow-up, and
# analysis, with numbers and reasons at each step, following the stages of the
# CONSORT 2025 flow diagram (Hopewell et al., 2025).
# Open report: all participants pooled. Closed views: one column per group.
#
# Uses: screening log (top boxes; optional), adsl (TRTRCVFL, TRTNRRS, EOTSTT,
# DCTREAS, EOSSTT, DCSREAS, ITTFL; each optional).
# =============================================================================

module <- list(
  description = "Flow of participants from screening through randomization, intervention, follow-up, and analysis.",
  needs = list(datasets = "adsl", columns = list(adsl = c("USUBJID", "RANDDT"))),

  compute = function(cx) {
    # Randomized participants only
    adsl <- cx$data$adsl[!is.na(cx$data$adsl$RANDDT), ]
    # has(): is column v in adsl?
    has <- function(v) v %in% names(adsl)
    # big(): a number with thousands separators
    big <- function(n) format(n, big.mark = ",")
    # cnt(): "(n=..)" text for a box, with the small-cell rule applied
    cnt <- function(n) if (is_small(n, cx)) paste0("<", MIN_CELL_SIZE) else paste0("=", big(n))
    reasons <- function(x, sel) {   # "- reason (n=..)" lines, most common first
      r <- blank_na(x[sel]); r[is.na(r)] <- "Reason not recorded"
      t <- sort(table(r), decreasing = TRUE)
      if (!length(t)) return(character(0))
      paste0("- ", sentence_case(names(t)), " (n", vapply(as.integer(t), cnt, ""), ")")
    }

    ### Enrollment (pooled in every view: allocation happens after this) ####
    # Top of the diagram (from the screening log, if there is one):
    # assessed for eligibility, and excluded with the reasons (EXCLCAT)
    top <- NULL
    s <- cx$data$screening
    if (!is.null(s) && nrow(s)) {
      rand <- if ("RANDFL" %in% names(s)) s$RANDFL %in% "Y" else !is.na(blank_na(s$USUBJID))
      cat_ <- if ("EXCLCAT" %in% names(s)) blank_na(s$EXCLCAT) else rep(NA, nrow(s))
      cat_[!rand & is.na(cat_)] <- "Reason not recorded"
      t <- sort(table(cat_[!rand]), decreasing = TRUE)
      top <- list(assessed = paste0("Assessed for eligibility (n=", big(nrow(s)), ")"),
                  excluded = c(paste0("Excluded (n=", big(sum(!rand)), ")"),
                               if (length(t)) paste0("- ", sentence_case(names(t)), " (n", vapply(as.integer(t), cnt, ""), ")")))
    }

    ### One column per group (closed) or one pooled column (open) ####
    # Planned group in closed views; NULL (one pooled column) in the open
    # report
    g <- group_col(cx, "efficacy")
    groups <- if (is.null(g)) list(All = rep(TRUE, nrow(adsl))) else
      setNames(lapply(group_levels(adsl[[g]]), function(l) adsl[[g]] %in% l), group_levels(adsl[[g]]))
    # For each column, the lines of its three boxes:
    #   alloc  allocated; received the intervention or not (with reasons)
    #   fu     stopped the intervention early, discontinued the study
    #          (with reasons), completed, still in follow-up
    #   ana    included in the intention-to-treat population (ITTFL), or not
    cols <- lapply(names(groups), function(gn) {
      sel <- groups[[gn]]; n <- sum(sel)
      alloc <- if (is.null(g)) c(paste0("All randomized participants (n=", big(n), ")")) else paste0("Allocated to ", gn, " (n=", big(n), ")")
      if (has("TRTRCVFL")) {
        rcv <- sel & adsl$TRTRCVFL %in% "Y"; nrcv <- sel & !adsl$TRTRCVFL %in% "Y"
        alloc <- c(alloc, paste0("Received the intervention (n=", big(sum(rcv)), ")"),
                   paste0("Did not receive the intervention (n=", big(sum(nrcv)), ")"),
                   if (has("TRTNRRS") && sum(nrcv)) paste0("  ", reasons(adsl$TRTNRRS, nrcv)))
      }
      fu <- character(0)
      if (has("EOTSTT")) {
        st <- sel & adsl$EOTSTT %in% "DISCONTINUED" & (if (has("TRTRCVFL")) adsl$TRTRCVFL %in% "Y" else TRUE)
        fu <- c(fu, paste0("Stopped the intervention early (n=", big(sum(st)), ")"),
                if (has("DCTREAS") && sum(st)) paste0("  ", reasons(adsl$DCTREAS, st)))
      }
      if (has("EOSSTT")) {
        dc <- sel & adsl$EOSSTT %in% "DISCONTINUED"
        fu <- c(fu, paste0("Discontinued the study (n=", big(sum(dc)), ")"),
                if (has("DCSREAS") && sum(dc)) paste0("  ", reasons(adsl$DCSREAS, dc)))
        on <- sum(sel & adsl$EOSSTT %in% "ONGOING"); cm <- sum(sel & adsl$EOSSTT %in% "COMPLETED")
        fu <- c(fu, paste0("Completed the study (n=", big(cm), ")"), if (on) paste0("Still in follow-up (n=", big(on), ")"))
      }
      an <- if (has("ITTFL")) sel & adsl$ITTFL %in% "Y" else sel
      ana <- c(paste0("Included in the intention-to-treat population (n=", big(sum(an)), ")"),
               if (sum(sel & !an)) paste0("Not included (n=", big(sum(sel & !an)), ")"))
      list(alloc = alloc, fu = if (length(fu)) fu else "No follow-up status recorded", ana = ana)
    })
    names(cols) <- names(groups)
    list(top = top, randomized = paste0("Randomized (n=", big(nrow(adsl)), ")"), cols = cols)
  },

  report = function(cx, result) {
    ### Layout: boxes in plot units; one text line = 1 unit ####
    # Horizontal layout (x from 0 to 100): the enrollment boxes in the
    # middle-left, the excluded box on the right, and one column per group
    # below randomization
    k <- length(result$cols)
    main_x <- 38; main_w <- 44
    col_x <- if (k == 1) main_x else 100 * (seq_len(k) - 0.5) / k
    col_w <- if (k == 1) main_w else min(44, 100 / k - 5)
    wrap <- function(lines, w) {   # wrap to the box width, keeping "- " indents
      chars <- max(18, floor(w * 0.98) - 3)
      unlist(lapply(lines, function(l) {
        m <- regmatches(l, regexpr("^ *(- )?", l)); txt <- substring(l, nchar(m) + 1)
        strwrap(txt, width = chars - nchar(m), initial = m, prefix = strrep(" ", nchar(m)))
      }))
    }
    boxes <- list(); arrows <- list()
    # add_box(): add one box (x, top, width w, lines of text; the first line
    # is the heading) to the diagram; returns its height
    add_box <- function(x, top, w, lines, fill = "white") {
      hd <- wrap(lines[1], w); bd <- if (length(lines) > 1) wrap(lines[-1], w) else character(0)
      h <- length(hd) + length(bd) + 1.2
      boxes[[length(boxes) + 1]] <<- list(x = x, top = top, w = w, h = h, head = hd, body = bd, fill = fill)
      h
    }
    # Enrollment stage: assessed, excluded (to the side), randomized.
    # y goes down from 0; `gap` is the space between rows of boxes.
    y <- 0; gap <- 2.4; stages <- list()
    if (!is.null(result$top)) {
      stages$Enrollment <- y
      hA <- add_box(main_x, y, main_w, result$top$assessed)
      ex_top <- y - hA - gap * 0.6
      hE <- add_box(81, ex_top, 36, result$top$excluded, fill = "#F3F5F8")
      r_top <- ex_top - hE - gap * 0.6
      arrows[[length(arrows) + 1]] <- c(main_x, y - hA, main_x, r_top)
      arrows[[length(arrows) + 1]] <- c(main_x, ex_top - hE / 2, 81 - 18, ex_top - hE / 2)
      y <- r_top
    } else stages$Enrollment <- y
    hR <- add_box(main_x, y, main_w, result$randomized)
    y_r_bottom <- y - hR
    y <- y_r_bottom - gap
    # Allocation, follow-up, analysis rows: each row as tall as its tallest box
    prev_bottom <- rep(y_r_bottom, k); first <- TRUE
    for (stage in c("alloc", "fu", "ana")) {
      stages[[c(alloc = "Allocation", fu = "Follow-up", ana = "Analysis")[[stage]]]] <- y
      hs <- vapply(seq_len(k), function(i) add_box(col_x[i], y, col_w, result$cols[[i]][[stage]]), 1)
      for (i in seq_len(k)) {
        if (first && k > 1) {   # split from the randomized box to each group
          mid <- y_r_bottom - gap / 2
          if (i == 1) { arrows[[length(arrows) + 1]] <- c(main_x, y_r_bottom, main_x, mid, FALSE)
                        arrows[[length(arrows) + 1]] <- c(min(col_x), mid, max(col_x), mid, FALSE) }
          arrows[[length(arrows) + 1]] <- c(col_x[i], mid, col_x[i], y)
        } else arrows[[length(arrows) + 1]] <- c(col_x[i], prev_bottom[i], col_x[i], y)
      }
      prev_bottom <- y - hs; first <- FALSE
      y <- y - max(hs) - gap
    }
    total_h <- -y

    # Boxes, heading text, body text, arrows, and stage labels as data
    # frames for ggplot
    rect <- do.call(rbind, lapply(boxes, function(b) data.frame(xmin = b$x - b$w / 2, xmax = b$x + b$w / 2, ymin = b$top - b$h, ymax = b$top, fill = b$fill)))
    head <- do.call(rbind, lapply(boxes, function(b) data.frame(x = b$x - b$w / 2 + 1.2, y = b$top - 0.6, label = paste(b$head, collapse = "\n"))))
    body <- do.call(rbind, lapply(boxes, function(b) if (length(b$body)) data.frame(x = b$x - b$w / 2 + 1.2, y = b$top - 0.6 - length(b$head), label = paste(b$body, collapse = "\n"))))
    arr <- do.call(rbind, lapply(arrows, function(a) data.frame(x = a[1], y = a[2], xend = a[3], yend = a[4], head = if (length(a) > 4) a[5] == 1 else TRUE)))
    lab <- data.frame(y = unlist(stages), label = names(stages))
    # One text line is about 0.127 in at this font size; shrink the font if the
    # diagram would be taller than a page.
    height <- total_h * 0.127 + 0.15
    f <- if (height > 9) 9 / height else 1
    height <- min(height, 9)
    # Draw the diagram: arrows, boxes, text, and the stage labels on the left
    p <- ggplot() +
      geom_segment(data = arr[arr$head, ], aes(x, y, xend = xend, yend = yend), colour = "#5A6574", linewidth = 0.35,
                   arrow = arrow(length = unit(1.6, "mm"), type = "closed")) +
      geom_segment(data = arr[!arr$head, ], aes(x, y, xend = xend, yend = yend), colour = "#5A6574", linewidth = 0.35) +
      geom_rect(data = rect, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax), fill = rect$fill, colour = "#1F2A37", linewidth = 0.35) +
      geom_text(data = head, aes(x, y, label = label), hjust = 0, vjust = 1, size = 2.9 * f, fontface = "bold", colour = "#1F2A37", lineheight = 0.95) +
      geom_text(data = body, aes(x, y, label = label), hjust = 0, vjust = 1, size = 2.8 * f, colour = "#1F2A37", lineheight = 0.95) +
      geom_text(data = lab, aes(x = -2, y = y - 0.5, label = label), hjust = 1, vjust = 1, size = 2.9 * f, fontface = "bold", colour = "#1E5B6E") +
      scale_x_continuous(limits = c(-17, 100), expand = c(0, 0)) + scale_y_continuous(limits = c(y + gap - 0.5, 0.5), expand = c(0, 0)) +
      theme_void()
    list(block_plot(p, title = if (cx$closed) "Participant flow by study group" else "Participant flow (all groups pooled)", height = height,
                    note = paste0("Stages follow the CONSORT 2025 flow diagram (Hopewell et al., 2025). Data as of ", fmt_date(cx$data_as_of, "%d %B %Y"), ". ",
                                  "Reasons are as recorded; a participant can appear under both stopping the intervention and discontinuing the study. ",
                                  if (!cx$closed) small_note(cx) else "")))
  }
)
