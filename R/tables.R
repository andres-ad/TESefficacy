# Report tables. Each table is list(id, title, data, group, footnote) where
# `data` has a `row` column plus one column per arm (formatted strings) and
# `group` (optional) gives the row group of each row.

.f <- function(x, d = 1) ifelse(is.na(x), "\u2013", formatC(round(x, d), format = "f", digits = d, big.mark = ","))
.fi <- function(x) ifelse(is.na(x), "\u2013", formatC(round(x), format = "d", big.mark = ","))
.pct_ci <- function(est, lo, hi, d = 1) {
  ifelse(is.na(est), "\u2013", paste0(.f(100 * est, d), "% (", .f(100 * lo, d), "\u2013", .f(100 * hi, d), ")"))
}
.np <- function(x, n) ifelse(n > 0, paste0(.fi(x), " (", .f(100 * x / n, 0), "%)"), "\u2013")

#' Arms in display order (site, then drug in drug-table order)
#' @export
arm_order <- function(who, drugs = default_drugs()) {
  a <- unique(who[, c("arm", "site", "drug")])
  a <- a[order(a$site, match(a$drug, drugs$drug), a$drug), ]
  a$label <- paste0(a$site, "\n", a$drug)
  a
}

.wide <- function(long, arms, value = "value") {
  # long: row, arm, value (+ group)
  rows <- unique(long[, intersect(c("group", "row"), names(long)), drop = FALSE])
  out <- rows
  for (a in arms$arm) {
    v <- long[long$arm == a, ]
    key_out <- do.call(paste, c(rows, sep = "\r")); key_v <- do.call(paste, c(v[names(rows)], sep = "\r"))
    out[[a]] <- v[[value]][match(key_out, key_v)]
    out[[a]][is.na(out[[a]])] <- "\u2013"
  }
  out
}

.tab <- function(id, title, data, footnote = NULL) list(id = id, title = title, data = data, footnote = footnote)

.month_year <- function(d, lang = "en") {
  ab <- if (identical(lang, "pt")) c("jan", "fev", "mar", "abr", "mai", "jun", "jul", "ago", "set", "out", "nov", "dez") else month.abb
  paste(ab[as.integer(format(d, "%m"))], format(d, "%Y"))
}

# ---- Table 1: participant flow ------------------------------------------------
.t1 <- function(prep, arms) {
  w <- prep$who; c0 <- prep$clin; st <- prep$settings
  codes <- c("LFU", "WTH", "VIO", "SPP")
  names_x <- c(LFU = "Lost to follow-up", WTH = "Withdrawal of consent", VIO = "Protocol violation", SPP = "Non-falciparum species")
  show <- intersect(codes, if (is.null(st$t1_rows)) codes else st$t1_rows)
  grp <- intersect(codes, if (is.null(st$t1_group)) character() else st$t1_group)
  # combined row: "Withdrawn" (WTH, VIO, SPP; WHO 2009) or including lost to follow-up
  grp_lab <- if (length(grp)) paste0(if ("LFU" %in% grp) "Withdrawn or lost to follow-up" else "Withdrawn",
                                     " (", paste(grp, collapse = ", "), ")") else NULL
  rows <- c("Enrolled", "Reached a WHO outcome (ACPR, ETF, LCF, LPF)")
  long <- do.call(rbind, lapply(arms$arm, function(a) {
    x <- w[w$arm == a, ]; n <- nrow(x)
    dts <- c0$enrol_date[c0$id %in% x$id]
    per <- if (all(is.na(dts))) "\u2013" else paste0(.month_year(min(dts, na.rm = TRUE), st$output_lang), "\u2013",
                                                .month_year(max(dts, na.rm = TRUE), st$output_lang))
    r <- c(rows); v <- c(.fi(n), .np(sum(x$who_class %in% c("ACPR", "ETF", "LCF", "LPF")), n))
    if (length(grp)) {
      r <- c(r, grp_lab); v <- c(v, .np(sum(x$who_class %in% grp), n))
      for (k in intersect(show, grp)) { r <- c(r, paste0("\u2003", names_x[[k]])); v <- c(v, .np(sum(x$who_class == k), n)) }
    }
    for (k in setdiff(show, grp)) { r <- c(r, names_x[[k]]); v <- c(v, .np(sum(x$who_class == k), n)) }
    data.frame(arm = a, row = c(r, "Enrolment period"), value = c(v, per), stringsAsFactors = FALSE)
  }))
  fn <- if (length(grp)) paste(paste0(grp, ": ", tolower(tr(names_x[grp], st$output_lang))), collapse = "; ") else NULL
  .tab("t1", "Table 1. Participants by site and drug", .wide(long, arms), if (!is.null(fn)) paste0(fn, ".") else NULL)
}

# ---- Table 2: baseline -----------------------------------------------------------
.t2 <- function(prep, arms) {
  w <- prep$who; b <- prep$base
  b$arm <- w$arm[match(b$id, w$id)]
  to <- if (identical(prep$settings$output_lang, "pt")) " a " else " to "
  rng <- function(lo, hi, d) paste0(.f(lo, d), if (isTRUE(lo < 0 || hi < 0)) to else "\u2013", .f(hi, d))
  mmr <- function(x, d = 1) { x <- x[!is.na(x)]; if (!length(x)) "\u2013" else
    paste0(.f(mean(x), d), "\n(", rng(min(x), max(x), d), ")") }
  miq <- function(x, d = 1) { x <- x[!is.na(x)]; if (!length(x)) "\u2013" else
    paste0(.f(stats::median(x), d), "\n(", rng(stats::quantile(x, .25), stats::quantile(x, .75), d), ")") }
  gmr <- function(x) { x <- x[!is.na(x) & x > 0]; if (!length(x)) "\u2013" else
    paste0(.fi(exp(mean(log(x)))), "\n(", .fi(min(x)), "\u2013", .fi(max(x)), ")") }
  long <- do.call(rbind, lapply(arms$arm, function(a) {
    x <- b[b$arm == a, ]
    nf <- sum(x$sex == "F", na.rm = TRUE); ns <- sum(!is.na(x$sex))
    rbind(
      data.frame(group = "Summary", row = c("N", "Female, n/N (%)", "WAZ available, n"),
                 value = c(.fi(nrow(x)), paste0(nf, "/", ns, " (", .f(100 * nf / max(ns, 1), 0), "%)"),
                           .fi(sum(!is.na(x$waz_clean))))),
      data.frame(group = "Mean (min\u2013max)",
                 row = c("Age (years)", "Weight (kg)", "Weight-for-age z-score",
                         "Artemisinin dose (mg/kg/day)", "Parasitaemia, geometric mean (parasites/\u00b5L)", "Haemoglobin (g/dL)"),
                 value = c(mmr(x$age_years), mmr(x$weight_clean), mmr(x$waz_clean, 2), mmr(x$art_mgkg_day, 2),
                           gmr(x$parasitemia_d0), mmr(x$hb_clean))),
      data.frame(group = "Median (IQR)",
                 row = c("Age (years)", "Weight (kg)", "Weight-for-age z-score",
                         "Artemisinin dose (mg/kg/day)", "Parasitaemia (parasites/\u00b5L)", "Haemoglobin (g/dL)"),
                 value = c(miq(x$age_years), miq(x$weight_clean), miq(x$waz_clean, 2), miq(x$art_mgkg_day, 2),
                           miq(x$parasitemia_d0, 0), miq(x$hb_clean)))
    ) |> transform(arm = a)
  }))
  lim <- prep$settings$limits
  fn <- c(
    paste0("WAZ: WHO Child Growth Standards (< 5 years) and WHO 2007 reference (5\u201310 years); not available above 10 years. ",
           "Weight values with WAZ < ", lim$waz_min, " or > ", lim$waz_max, ", or outside ", lim$weight_min_over10, "\u2013",
           lim$weight_max_over10, " kg above 10 years, were considered implausible and excluded (n = ",
           sum(b$weight_flag), ")."),
    paste0("Haemoglobin values outside ", lim$hb_min, "\u2013", lim$hb_max, " g/dL were excluded (n = ", sum(b$hb_flag), ")."),
    "Artemisinin dose: mg of the artemisinin component per kg per day, estimated from day 0 weight and the protocol weight bands (assumes protocol dosing).")
  .tab("t2", "Table 2. Baseline characteristics by site and drug", .wide(long, arms), fn)
}

# ---- Table 3: slide negativity day 2/3 --------------------------------------------
.t3 <- function(prep, arms) {
  c0 <- prep$clin; w <- prep$who
  days <- sort(as.numeric(if (is.null(prep$settings$t3_days)) c(2, 3) else prep$settings$t3_days))
  days <- days[paste0("parasitemia_d", days) %in% names(c0)]
  if (!length(days)) return(NULL)
  long <- do.call(rbind, lapply(arms$arm, function(a) {
    ids <- w$id[w$arm == a]; x <- c0[c0$id %in% ids, ]
    do.call(rbind, lapply(days, function(d) {
      p <- x[[paste0("parasitemia_d", d)]]
      ps <- x[[paste0("positive_d", d)]]; if (is.null(ps)) ps <- !is.na(p) & p > 0
      known <- (!is.na(p) & p == 0) | ps
      n <- sum(known); k <- sum(!is.na(p) & p == 0)
      ci <- cp_interval(k, n)
      data.frame(arm = a, row = paste("Day", d),
                 value = if (n) paste0(k, "/", n, "\n", .pct_ci(ci[["est"]], ci[["lower"]], ci[["upper"]], 0)) else "\u2013")
    }))
  }))
  dl <- if (length(days) == 1) paste("day", days) else paste("days", paste(utils::head(days, -1), collapse = ", "), "and", utils::tail(days, 1))
  .tab("t3", paste("Table 3. Proportion of negative slides on", dl), .wide(long, arms),
       "Negative n/N, % (95% CI, Clopper-Pearson). Denominator: patients with a slide read on that day.")
}

# ---- Table 4: outcomes -------------------------------------------------------------
.primary_calls <- function(prep) {
  rt <- prep$recurrences; pm <- prep$settings$primary_method; thr <- prep$settings$prob_threshold
  if (is.null(rt) || !nrow(rt)) return(setNames(character(), character()))
  v <- if (pm %in% c("who_2of3", "who_3of3") && pm %in% names(rt)) rt[[pm]] else
    if (pm == "malrebay" && "malrebay_p" %in% names(rt)) ifelse(is.na(rt$malrebay_p), "IND", ifelse(rt$malrebay_p >= thr, "R", "NI")) else
    if (pm == "aster" && "aster_p" %in% names(rt)) ifelse(is.na(rt$aster_p), "IND", ifelse(rt$aster_p >= thr, "R", "NI")) else
    rt$who_2of3
  if (is.null(v)) v <- rep("IND", nrow(rt))   # no genotyping data
  v[is.na(v)] <- "IND"
  setNames(v, rt$id)
}

.t4 <- function(prep, arms) {
  w <- prep$who; calls <- .primary_calls(prep)
  wo <- w[w$who_class %in% c("ACPR", "ETF", "LCF", "LPF"), ]
  long1 <- do.call(rbind, lapply(arms$arm, function(a) {
    x <- wo[wo$arm == a, ]; n <- nrow(x)
    data.frame(arm = a, group = "Summary", row = c("N", "ACPR", "ETF", "LTF"),
               value = c(.fi(n), .np(sum(x$who_class == "ACPR"), n), .np(sum(x$who_class == "ETF"), n),
                         .np(sum(x$who_class %in% c("LCF", "LPF")), n)))
  }))
  days <- sort(unique(c(7, 14, 21, 28, if (any(w$end_day == 42)) c(35, 42), w$failure_day[w$who_class %in% c("LCF", "LPF")])))
  by_day <- function(lbl, code) do.call(rbind, lapply(arms$arm, function(a) {
    x <- wo[wo$arm == a & wo$who_class %in% c("LCF", "LPF"), ]
    cl <- calls[x$id]; cl[is.na(cl)] <- "IND"
    early <- x$failure_day < prep$settings$early_day
    ed <- unique(w$end_day[w$arm == a])
    data.frame(arm = a, group = lbl, row = paste("Day", days),
               value = ifelse(days > ed, "\u2013", vapply(days, function(d)
                 .fi(sum(x$failure_day == d & !early & cl == code)), character(1))))
  }))
  genotyped <- length(prep$methods) > 0
  if (genotyped) {
    ind_block <- by_day("Indeterminate by day", "IND")
    if (all(ind_block$value %in% c("0", "\u2013"))) ind_block <- NULL
    long <- rbind(long1, by_day("Recrudescences by day", "R"), by_day("New infections by day", "NI"), ind_block)
  } else {
    long <- rbind(long1, by_day("Late treatment failures by day (not genotyped)", "IND"))
  }
  lbl <- method_labels(prep)[[prep$settings$primary_method]]
  if (!genotyped) return(.tab("t4", "Table 4. Participant outcomes by site and drug", .wide(long, arms),
       "LTF: late treatment failure (LCF + LPF). No genotyping data: recurrences are not classified. Breakdown by LCF and LPF in Table 4b."))
  .tab("t4", "Table 4. Participant outcomes by site and drug", .wide(long, arms),
       c(paste0("Recurrences classified with: ", lbl,
                if (prep$settings$primary_method %in% c("malrebay", "aster"))
                  paste0(" (posterior probability >= ", prep$settings$prob_threshold, " shown as recrudescence)") else "", "."),
         "LTF: late treatment failure (LCF + LPF). Breakdown by LCF and LPF in Table 4b."))
}

.t4b <- function(prep, arms) {
  w <- prep$who; calls <- .primary_calls(prep)
  long <- do.call(rbind, lapply(arms$arm, function(a) {
    x <- w[w$arm == a & w$who_class %in% c("LCF", "LPF"), ]
    cl <- calls[x$id]; cl[is.na(cl)] <- "IND"
    cl[x$failure_day < prep$settings$early_day] <- "early"
    n <- nrow(x)
    rows <- list()
    for (k in c("LCF", "LPF")) {
      y <- cl[x$who_class == k]
      rows[[k]] <- data.frame(arm = a, group = k,
                              row = c("Total", "Recrudescence", "New infection", "Indeterminate",
                                      paste0("Before day ", prep$settings$early_day, " (not genotyped)")),
                              value = c(.np(length(y), n), .fi(sum(y == "R")), .fi(sum(y == "NI")),
                                        .fi(sum(y == "IND")), .fi(sum(y == "early"))))
    }
    do.call(rbind, rows)
  }))
  .tab("t4b", "Table 4b. Late treatment failures: LCF and LPF", .wide(long, arms),
       paste0("Percentages of all late treatment failures in the arm. Recurrences classified with: ",
              method_labels(prep)[[prep$settings$primary_method]], "."))
}

# ---- Tables 5-7: efficacy -----------------------------------------------------------
.eff_tab <- function(eff, analysis, arms, labels) {
  e <- eff[eff$analysis == analysis, ]
  e$group <- ifelse(e$method == "uncorrected", "Uncorrected", paste0("PCR-corrected: ", e$method_label))
  lvls <- unique(e$group)
  long <- do.call(rbind, lapply(seq_len(nrow(e)), function(i) {
    r <- e[i, ]
    nfmt <- if (r$type == "probabilistic") function(x) .f(x, 1) else .fi
    if (analysis == "PP") {
      data.frame(arm = r$arm, group = r$group, row = c("N", "Failures", "Efficacy % (95% CI)"),
                 value = c(nfmt(r$n), nfmt(r$failures), .pct_ci(r$est, r$lower, r$upper)))
    } else {
      rows <- c("N", "ACPR", "Failures", "Censored: new infection",
                if (any(e$cens_lpf > 0)) "Censored: LPF",
                if (any(e$cens_ind > 0)) "Censored: indeterminate",
                "Censored: lost to follow-up or excluded", "KM efficacy % (95% CI)")
      vals <- c(N = nfmt(r$n), ACPR = .fi(r$acpr), Failures = nfmt(r$failures),
                "Censored: new infection" = nfmt(r$cens_new), "Censored: LPF" = nfmt(r$cens_lpf),
                "Censored: indeterminate" = nfmt(r$cens_ind),
                "Censored: lost to follow-up or excluded" = nfmt(r$cens_other),
                "KM efficacy % (95% CI)" = .pct_ci(r$est, r$lower, r$upper))
      data.frame(arm = r$arm, group = r$group, row = rows, value = unname(vals[rows]))
    }
  }))
  long$group <- factor(long$group, levels = lvls)
  long <- long[order(long$group), ]; long$group <- as.character(long$group)
  .wide(long, arms)
}

.eff_footnote <- function(prep) {
  s <- prep$settings
  c(paste0("Failures before day ", s$early_day, " are counted as failures without PCR correction. ",
           "New infections are excluded from the per-protocol analysis and censored on the day of recurrence in the Kaplan-Meier analysis; ",
           "indeterminate recurrences are excluded from the per-protocol analysis and ",
           if (s$ind == "exclude") "excluded from" else "censored on the day of recurrence in", " the Kaplan-Meier analysis."),
    "Deterministic methods: Clopper-Pearson (per protocol) and log-log (Kaplan-Meier) 95% CI. When no failures occurred, the Kaplan-Meier lower bound is the exact one-sided bound for the number at risk at the end of follow-up.",
    paste0("Probabilistic methods (MalReBay, ASTER): expected values over ", s$n_draws,
           " draws of the recurrence classification; 95% intervals combine classification and sampling uncertainty (Jeffreys beta for the sampling component, so they can be slightly narrower than Clopper-Pearson; non-integer N and failures are expected values)."))
}

.t5 <- function(prep, arms) .tab("t5", "Table 5. Per-protocol efficacy by site and drug",
                                 .eff_tab(prep$efficacy$primary, "PP", arms), .eff_footnote(prep))
.t6 <- function(prep, arms) .tab("t6", "Table 6. Kaplan-Meier efficacy by site and drug",
                                 .eff_tab(prep$efficacy$primary, "KM", arms), .eff_footnote(prep))
.t7 <- function(prep, arms) {
  e <- prep$efficacy$secondary
  pp <- .eff_tab(e, "PP", arms); km <- .eff_tab(e, "KM", arms)
  pp$group <- paste0("Per protocol: ", pp$group); km$group <- paste0("Kaplan-Meier: ", km$group)
  .tab("t7", "Table 7. Secondary outcome: efficacy against clinical failure (ETF and LCF)", rbind(pp, km),
       c("Secondary outcome: only ETF and LCF are failures. LPF patients are excluded from the per-protocol analysis and censored on the day of recurrence in the Kaplan-Meier analysis.",
         .eff_footnote(prep)[1]))
}

# ---- Table 8: per-patient recurrence classification ----------------------------------
.t8 <- function(prep) {
  rt <- prep$recurrences
  if (is.null(rt) || !nrow(rt)) return(NULL)
  loci <- if (!is.null(prep$match)) attr(prep$match, "loci") else character()
  many <- identical(attr(prep$match, "rule"), "percent")
  labs <- method_labels(prep)
  if (many) rt$loci_matching <- ifelse(is.na(rt$n_scored), NA, paste0(rt$n_match, "/", rt$n_scored))
  cols <- c("id", "arm", "who_class", "failure_day", "status", if (many) "loci_matching" else loci, "who_2of3", "who_3of3",
            "malrebay_p", "aster_p")
  cols <- cols[cols %in% names(rt)]
  d <- rt[, cols]
  for (k in c("malrebay_p", "aster_p")) if (k %in% names(d)) d[[k]] <- .f(d[[k]], 3)
  d[] <- lapply(d, function(x) { x <- as.character(x); x[is.na(x)] <- "\u2013"; x })
  nm <- c(id = "Patient", arm = "Arm", who_class = "WHO class", failure_day = "Day", status = "Genotyping",
          who_2of3 = labs[["who_2of3"]], who_3of3 = labs[["who_3of3"]],
          malrebay_p = "MalReBay P(R)", aster_p = "ASTER P(R)", loci_matching = "Loci matching")
  names(d) <- ifelse(names(d) %in% names(nm), nm[names(d)], names(d))
  list(id = "t8", title = "Table 8. Classification of late treatment failures by method", data = d,
       footnote = c(if (many) "Loci typed in both samples that share an allele: matching / typed." else
                      "Per-locus calls: R, allele shared between day 0 and recurrence; NI, no shared allele; IND, locus not typed in one of the samples.",
                    "P(R): posterior probability of recrudescence."),
       plain = TRUE)
}

# ---- Table 9: concordance ------------------------------------------------------------
.t9 <- function(prep) {
  rt <- prep$recurrences
  if (is.null(rt) || !nrow(rt)) return(NULL)
  thr <- prep$settings$prob_threshold
  calls <- list()
  labs <- method_labels(prep)
  for (k in c("who_2of3", "who_3of3")) if (k %in% names(rt) && any(!is.na(rt[[k]]))) calls[[labs[[k]]]] <- rt[[k]]
  if ("malrebay_p" %in% names(rt)) calls[[labs[["malrebay"]]]] <- ifelse(is.na(rt$malrebay_p), NA, ifelse(rt$malrebay_p >= thr, "R", "NI"))
  if ("aster_p" %in% names(rt)) calls[[labs[["aster"]]]] <- ifelse(is.na(rt$aster_p), NA, ifelse(rt$aster_p >= thr, "R", "NI"))
  if (length(calls) < 2) return(NULL)
  pr <- utils::combn(names(calls), 2)
  d <- do.call(rbind, lapply(seq_len(ncol(pr)), function(j) {
    a <- calls[[pr[1, j]]]; b <- calls[[pr[2, j]]]
    ok <- !is.na(a) & !is.na(b) & a != "IND" & b != "IND"
    data.frame(`Method A` = pr[1, j], `Method B` = pr[2, j], `Compared` = sum(ok),
               `Agree` = sum(a[ok] == b[ok]),
               `R by A only` = sum(a[ok] == "R" & b[ok] == "NI"),
               `R by B only` = sum(a[ok] == "NI" & b[ok] == "R"),
               `Agreement` = if (sum(ok)) paste0(.f(100 * mean(a[ok] == b[ok]), 0), "%") else "\u2013",
               check.names = FALSE)
  }))
  list(id = "t9", title = "Table 9. Concordance between recurrence classification methods", data = d,
       footnote = paste0("Recurrences classified by both methods (indeterminate excluded). Probabilistic methods dichotomised at P(R) >= ", thr, "."),
       plain = TRUE)
}

#' Build all report tables
#' @export
build_tables <- function(prep) {
  arms <- arm_order(prep$who, prep$drugs)
  tabs <- list(t1 = .t1(prep, arms), t2 = .t2(prep, arms), t3 = .t3(prep, arms), t4 = .t4(prep, arms),
               t4b = .t4b(prep, arms), t5 = .t5(prep, arms), t6 = .t6(prep, arms), t7 = .t7(prep, arms),
               t8 = .t8(prep), t9 = .t9(prep))
  if (!is.null(prep$conc) && nrow(prep$conc)) tabs <- c(tabs, concentration_tables(prep))
  tabs <- tabs[!vapply(tabs, is.null, logical(1))]
  lapply(tabs, .tr_table, lang = prep$settings$output_lang)
}

#' Convert a table to a flextable
#' @export
tes_flextable <- function(tab, arms = NULL, width = NULL) {
  d <- tab$data
  if (isTRUE(tab$plain) || !"row" %in% names(d)) {
    ft <- flextable::flextable(d)
  } else {
    has_group <- "group" %in% names(d)
    if (has_group) {
      g <- flextable::as_grouped_data(d, groups = "group")
      ft <- flextable::as_flextable(g, hide_grouplabel = TRUE)
      ft <- flextable::bold(ft, i = ~ !is.na(group), bold = TRUE)
      ft <- flextable::bg(ft, i = ~ !is.na(group), bg = "#E6E6E6")
    } else {
      ft <- flextable::flextable(d)
    }
    arm_cols <- setdiff(names(d), c("group", "row"))
    lab <- if (!is.null(arms)) arms$label[match(arm_cols, arms$arm)] else sub(" - ", "\n", arm_cols)
    ft <- flextable::set_header_labels(ft, values = setNames(as.list(c("", lab)), c("row", arm_cols)))
    ft <- flextable::align(ft, j = arm_cols, align = "center", part = "all")
    ft <- flextable::bold(ft, j = "row", part = "body")
  }
  ft <- flextable::bg(ft, bg = "#1a1a1a", part = "header")
  ft <- flextable::color(ft, color = "white", part = "header")
  ft <- flextable::bold(ft, part = "header")
  ft <- flextable::fontsize(ft, size = 9, part = "all")
  ft <- flextable::font(ft, fontname = "Arial", part = "all")
  ft <- flextable::set_caption(ft, tab$title)
  if (length(tab$footnote)) ft <- flextable::add_footer_lines(ft, tab$footnote)
  ft <- flextable::fontsize(ft, size = 8, part = "footer")
  ft <- flextable::padding(ft, padding.top = 2, padding.bottom = 2, padding.left = 3, padding.right = 3, part = "all")
  ft <- flextable::autofit(ft)
  if (!is.null(width)) ft <- flextable::fit_to_width(ft, max_width = width)
  ft
}
