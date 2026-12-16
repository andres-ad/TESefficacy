# Report tables. Each table is list(id, title, data, group, footnote) where
# `data` has a `row` column plus one column per arm (formatted strings) and
# `group` (optional) gives the row group of each row.

.f <- function(x, d = 1) ifelse(is.na(x), "\u2013", formatC(round(x, d), format = "f", digits = d, big.mark = ","))
.fi <- function(x) ifelse(is.na(x), "\u2013", formatC(round(x), format = "d", big.mark = ","))
.pct_ci <- function(est, lo, hi, d = 1, pct = TRUE) {
  # non-breaking space: the estimate and its interval are not split across lines
  ifelse(is.na(est), "\u2013", paste0(.f(100 * est, d), if (pct) "%", "\u00a0(", .f(100 * lo, d), "\u2013", .f(100 * hi, d), ")"))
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

# Header labels of the columns of a wide table: arm labels, other columns (e.g. p-values) by name
.col_labels <- function(cols, arms) {
  lab <- arms$label[match(cols, arms$arm)]
  ifelse(is.na(lab), sub("^p, (arms|sites|bra\u00e7os|locais): ", "p, \\1\n", cols), lab)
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
  w <- prep$who; b <- prep$base; st <- prep$settings
  b$arm <- w$arm[match(b$id, w$id)]
  b$site <- w$site[match(b$id, w$id)]
  to <- if (identical(st$output_lang, "pt")) " a " else " to "
  rng <- function(lo, hi, d) paste0(.f(lo, d), if (isTRUE(lo < 0 || hi < 0)) to else "\u2013", .f(hi, d))
  mmr <- function(x, d = 1) { x <- x[!is.na(x)]; if (!length(x)) "\u2013" else
    paste0(.f(mean(x), d), "\n(", rng(min(x), max(x), d), ")") }
  miq <- function(x, d = 1) { x <- x[!is.na(x)]; if (!length(x)) "\u2013" else
    paste0(.f(stats::median(x), d), "\n(", rng(stats::quantile(x, .25), stats::quantile(x, .75), d), ")") }
  gmr <- function(x) { x <- x[!is.na(x) & x > 0]; if (!length(x)) "\u2013" else
    paste0(.fi(exp(mean(log(x)))), "\n(", .fi(min(x)), "\u2013", .fi(max(x)), ")") }
  vars <- c("Age (years)" = "age_years", "Weight (kg)" = "weight_clean", "Weight-for-age z-score" = "waz_clean",
            "Artemisinin dose (mg/kg/day)" = "art_mgkg_day", "Parasitaemia (parasites/\u00b5L)" = "parasitemia_d0",
            "Haemoglobin (g/dL)" = "hb_clean")
  si <- .site_info_rows(st$site_info)
  long <- do.call(rbind, lapply(arms$arm, function(a) {
    x <- b[b$arm == a, ]
    nf <- sum(x$sex == "F", na.rm = TRUE); ns <- sum(!is.na(x$sex))
    rbind(
      if (!is.null(si)) { sa <- arms$site[arms$arm == a]
        data.frame(group = "Site", row = names(si), value = vapply(si, function(v) { y <- v[sa]; if (is.null(y) || is.na(y)) "\u2013" else y }, ""),
                   stringsAsFactors = FALSE) },
      data.frame(group = "Summary", row = c("N", "Female, n/N (%)", "WAZ available, n"),
                 value = c(.fi(nrow(x)), paste0(nf, "/", ns, " (", .f(100 * nf / max(ns, 1), 0), "%)"),
                           .fi(sum(!is.na(x$waz_clean))))),
      data.frame(group = "Mean (min\u2013max)",
                 row = c("Age (years)", "Weight (kg)", "Weight-for-age z-score",
                         "Artemisinin dose (mg/kg/day)", "Parasitaemia, geometric mean (parasites/\u00b5L)", "Haemoglobin (g/dL)"),
                 value = c(mmr(x$age_years), mmr(x$weight_clean), mmr(x$waz_clean, 2), mmr(x$art_mgkg_day, 2),
                           gmr(x$parasitemia_d0), mmr(x$hb_clean))),
      data.frame(group = "Median (IQR)",
                 row = names(vars),
                 value = c(miq(x$age_years), miq(x$weight_clean), miq(x$waz_clean, 2), miq(x$art_mgkg_day, 2),
                           miq(x$parasitemia_d0, 0), miq(x$hb_clean)))
    ) |> transform(arm = a)
  }))
  out <- .wide(long, arms)
  lim <- st$limits
  fn <- c(
    paste0("WAZ: WHO Child Growth Standards (< 5 years) and WHO 2007 reference (5\u201310 years); not available above 10 years. ",
           "Weight values with WAZ < ", lim$waz_min, " or > ", lim$waz_max, ", or outside ", lim$weight_min_over10, "\u2013",
           lim$weight_max_over10, " kg above 10 years, were considered implausible and excluded (n = ",
           sum(b$weight_flag), ")."),
    paste0("Haemoglobin values outside ", lim$hb_min, "\u2013", lim$hb_max, " g/dL were excluded (n = ", sum(b$hb_flag), ")."),
    "Artemisinin dose: mg of the artemisinin component per kg per day, estimated from day 0 weight and the protocol weight bands (assumes protocol dosing).")
  mode <- if (is.null(st$t2_tests)) "columns" else st$t2_tests
  if (mode != "none") {
    cmp <- if (is.null(st$t2_compare)) c("sites", "arms") else st$t2_compare
    adj <- if (is.null(st$p_adjust)) "none" else st$p_adjust
    sdrug <- if (is.null(st$t2_site_drug)) "AL" else st$t2_site_drug
    pt <- if (length(cmp)) baseline_tests(prep, vars, compare = cmp, adjust = adj, site_drug = sdrug) else NULL
    if (!is.null(pt)) {
      key <- function(g, r) paste(g, r, sep = "\r")
      cols <- setdiff(names(pt), c("group", "row"))
      # differences between sites expected from the design: p < 0.05 marked with "*"
      exp_rows <- st$t2_site_expected
      n_mark <- 0
      if (length(exp_rows)) {
        pm <- attr(pt, "p")
        for (k in intersect(cols, grep("^p, sites", cols, value = TRUE))) {
          hit <- pt$row %in% exp_rows & !is.na(pm[, k]) & pm[, k] < 0.05
          pt[[k]][hit] <- paste0(pt[[k]][hit], "*"); n_mark <- n_mark + sum(hit)
        }
      }
      if (mode == "columns") {
        for (k in cols) { v <- pt[[k]][match(key(out$group, out$row), key(pt$group, pt$row))]; out[[k]] <- ifelse(is.na(v), "", v) }
      } else {
        fn <- c(fn, vapply(seq_len(nrow(pt)), function(i) { v <- unlist(pt[i, cols]); v <- v[nzchar(v)]
          paste0(pt$row[i], ": ", paste(paste0(names(v), " ", v), collapse = "; ")) }, ""))
      }
      fn <- c(fn, .t2_test_note(cols, sdrug, st$output_lang), .p_adjust_note(adj, attr(pt, "n_tests")))
      if (n_mark > 0) {
        nt <- st$t2_site_expected_note
        if (length(nt) > 1 && !is.null(names(nt))) nt <- if (identical(st$output_lang, "pt") && "pt" %in% names(nt)) nt[["pt"]] else nt[[1]]
        if (is.null(nt) || !nzchar(nt)) nt <- if (identical(st$output_lang, "pt")) "Diferença esperada pelo desenho do estudo." else "Difference expected from the study design."
        fn <- c(fn, paste0("* ", nt))
      }
    }
  }
  if (!is.null(si)) fn <- c(fn, attr(si, "footnote"))
  .tab("t2", "Table 2. Baseline characteristics by site and drug", out, fn)
}

#' Tests of baseline characteristics between sites and between arms within each site
#'
#' Continuous variables: Kruskal-Wallis (more than two groups) or Wilcoxon
#' rank-sum (two groups); sex: Fisher's exact test (exact for every table
#' size). The artemisinin dose is tested only when all the groups compared
#' received the same drug (each drug has its own weight bands and target dose).
#' @param compare comparisons: "sites" (all arms of a site together),
#'   "sites_drug" (between sites, arms of `site_drug` only) and/or "arms"
#'   (between the arms of each site)
#' @param adjust multiple-testing correction across all the tests returned:
#'   "none", "holm", "BH" (Benjamini-Hochberg) or "bonferroni" (`stats::p.adjust`)
#' @param site_drug drug code for `compare = "sites_drug"` (e.g. "AL")
#' @return data frame: group, row (as in Table 2), then one column of
#'   formatted (adjusted) p-values per comparison ("p, sites"; "p, sites:
#'   <drug>"; "p, arms: <site>"); attributes `raw` (unadjusted p-values),
#'   `p` (numeric matrix of the p-values shown) and `n_tests`
#' @export
baseline_tests <- function(prep, vars = NULL, compare = c("sites", "arms"), adjust = c("none", "holm", "BH", "bonferroni"),
                           site_drug = "AL") {
  adjust <- match.arg(adjust)
  w <- prep$who; b <- prep$base
  if (is.null(vars)) vars <- c("Age (years)" = "age_years", "Weight (kg)" = "weight_clean", "Weight-for-age z-score" = "waz_clean",
                               "Artemisinin dose (mg/kg/day)" = "art_mgkg_day", "Parasitaemia (parasites/\u00b5L)" = "parasitemia_d0",
                               "Haemoglobin (g/dL)" = "hb_clean")
  b$arm <- w$arm[match(b$id, w$id)]; b$site <- w$site[match(b$id, w$id)]; b$drug <- w$drug[match(b$id, w$id)]
  test_cont <- function(x, g) {
    ok <- !is.na(x) & !is.na(g); x <- x[ok]; g <- factor(g[ok])
    if (nlevels(g) < 2 || any(table(g) == 0)) return(NA_real_)
    tryCatch(if (nlevels(g) == 2) suppressWarnings(stats::wilcox.test(x ~ g, exact = FALSE)$p.value) else stats::kruskal.test(x, g)$p.value,
             error = function(e) NA_real_)
  }
  test_sex <- function(x, g) {
    ok <- !is.na(x) & !is.na(g); tb <- table(factor(g[ok]), factor(x[ok]))
    if (nrow(tb) < 2 || ncol(tb) < 2) return(NA_real_)
    # exact p-value; larger tables can need more workspace for the network algorithm
    for (ws in c(2e5, 2e7, 2e8)) {
      p <- tryCatch(stats::fisher.test(tb, workspace = ws)$p.value, error = function(e) NA_real_)
      if (!is.na(p)) return(p)
    }
    NA_real_
  }
  comps <- list()
  if ("sites" %in% compare && length(unique(b$site)) > 1) comps[["p, sites"]] <- b$site
  if ("sites_drug" %in% compare && length(unique(b$site[b$drug %in% site_drug])) > 1)
    comps[[paste0("p, sites: ", site_drug)]] <- ifelse(b$drug %in% site_drug, b$site, NA)
  if ("arms" %in% compare) for (si in sort(unique(b$site))) {
    if (length(unique(b$arm[b$site %in% si])) > 1) comps[[paste0("p, arms: ", si)]] <- ifelse(b$site %in% si, b$arm, NA)
  }
  if (!length(comps)) return(NULL)
  rows <- rbind(data.frame(group = "Summary", row = "Female, n/N (%)", var = "sex", stringsAsFactors = FALSE),
                data.frame(group = "Median (IQR)", row = names(vars), var = unname(vars), stringsAsFactors = FALSE))
  raw <- rows[, c("group", "row")]
  for (k in names(comps)) {
    g <- comps[[k]]
    one_drug <- length(unique(b$drug[!is.na(g)])) == 1
    raw[[k]] <- vapply(rows$var, function(v) {
      if (v == "art_mgkg_day" && !one_drug) return(NA_real_)   # doses of different drugs are not comparable
      if (v == "sex") test_sex(b$sex, g) else if (v %in% names(b)) test_cont(b[[v]], g) else NA_real_
    }, numeric(1))
  }
  # correction over every test of the table
  m <- as.matrix(raw[, names(comps), drop = FALSE])
  ok <- !is.na(m)
  adj_m <- m; adj_m[ok] <- stats::p.adjust(m[ok], adjust)
  out <- raw[, c("group", "row")]
  for (k in names(comps)) out[[k]] <- ifelse(is.na(adj_m[, k]), "", vapply(adj_m[, k], .fp, ""))
  attr(out, "raw") <- raw; attr(out, "p") <- adj_m; attr(out, "n_tests") <- sum(ok); attr(out, "adjust") <- adjust
  out
}

# Footnote sentence describing the Table 2 tests (built in the output language)
.t2_test_note <- function(cols, drug, lang = "en") {
  pt <- identical(lang, "pt")
  what <- c(
    if ("p, sites" %in% cols) if (pt) "entre locais (todos os bra\u00e7os de um local juntos)" else "between sites (all arms of a site together)",
    if (any(startsWith(cols, "p, sites: "))) if (pt) paste0("entre locais, apenas nos bra\u00e7os ", drug) else paste0("between sites, ", drug, " arms only"),
    if (any(startsWith(cols, "p, arms: "))) if (pt) "entre os bra\u00e7os de cada local" else "between the arms of each site")
  if (pt) paste0("Valores de p: ", paste(what, collapse = "; "),
                 ". Testes de Kruskal-Wallis (mais de dois grupos) ou de Wilcoxon (dois grupos) para as vari\u00e1veis cont\u00ednuas e teste exacto de Fisher para o sexo. ",
                 "A dose de artemisinina s\u00f3 foi comparada entre bra\u00e7os do mesmo f\u00e1rmaco.")
  else paste0("p-values: ", paste(what, collapse = "; "),
              ". Kruskal-Wallis (more than two groups) or Wilcoxon rank-sum (two groups) tests for continuous variables and Fisher's exact test for sex. ",
              "Artemisinin dose was compared only between arms of the same drug.")
}

# Footnote sentence on the multiple-testing correction
.p_adjust_note <- function(adjust, n = NULL, family = "of this table") {
  if (is.null(adjust) || adjust == "none") return("p-values are not adjusted for multiple testing.")
  m <- c(holm = "Holm", BH = "Benjamini-Hochberg", bonferroni = "Bonferroni")[[adjust]]
  paste0("p-values adjusted for multiple testing with the ", m, " method across the ", if (!is.null(n)) paste0(n, " "), "tests ", family, ".")
}

# Optional rows of Table 2 from the site information (one named list element per row)
.site_info_rows <- function(si) {
  if (is.null(si) || !nrow(si)) return(NULL)
  names(si) <- tolower(names(si))
  out <- list()
  if ("transmission_stratum" %in% names(si)) {
    v <- si$transmission_stratum
    if ("incidence_per_1000" %in% names(si)) v <- ifelse(is.na(si$incidence_per_1000), v, paste0(v, " (", si$incidence_per_1000, ")"))
    out[[if ("incidence_per_1000" %in% names(si)) "Transmission setting (incidence per 1,000)" else "Transmission setting"]] <- stats::setNames(v, si$site)
  }
  if ("age_eligibility" %in% names(si)) out[["Age eligibility"]] <- stats::setNames(as.character(si$age_eligibility), si$site)
  if (!length(out)) return(NULL)
  attr(out, "footnote") <- if ("incidence_note" %in% names(si) && any(!is.na(si$incidence_note))) si$incidence_note[!is.na(si$incidence_note)][1] else NULL
  out
}

#' Read the optional site information sheet
#'
#' Sheet "Sites" (or "Locais") of the clinical workbook, or a separate file,
#' with columns `site`, `transmission_stratum`, `incidence_per_1000`,
#' `age_eligibility` and optionally `incidence_note` (a footnote, e.g. the
#' source and year of the incidence). Used for optional rows of Table 2
#' (`settings$site_info`).
#' @return data frame or NULL
#' @export
read_site_info <- function(path, sheet = NULL) {
  if (!tolower(tools::file_ext(path)) %in% c("xlsx", "xls")) return(as.data.frame(utils::read.csv(path, stringsAsFactors = FALSE)))
  sh <- readxl::excel_sheets(path)
  if (is.null(sheet)) sheet <- sh[tolower(sh) %in% c("sites", "locais", "site_info")][1]
  if (is.na(sheet)) return(NULL)
  d <- as.data.frame(readxl::read_excel(path, sheet = sheet, col_types = "text"))
  names(d) <- tolower(trimws(names(d)))
  names(d)[names(d) %in% c("local", "provincia")] <- "site"
  if (!"site" %in% names(d)) return(NULL)
  d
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
                 value = if (n) paste0(k, "/", n, ", ", .pct_ci(ci[["est"]], ci[["lower"]], ci[["upper"]], 0)) else "\u2013")
    }))
  }))
  dl <- if (length(days) == 1) paste("day", days) else paste("days", paste(utils::head(days, -1), collapse = ", "), "and", utils::tail(days, 1))
  .tab("t3", paste("Table 3. Proportion of negative slides on", dl), .wide(long, arms),
       "Negative slides n/N, % (95% CI). CI: confidence interval (Clopper-Pearson). Denominator: participants with a slide read on that day.")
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
    # total over all days first, then by day of recurrence
    data.frame(arm = a, group = lbl, row = c("Total", paste("Day", days)),
               value = c(.fi(sum(!early & cl == code)),
                         ifelse(days > ed, "\u2013", vapply(days, function(d)
                           .fi(sum(x$failure_day == d & !early & cl == code)), character(1)))))
  }))
  genotyped <- length(prep$methods) > 0
  if (genotyped) {
    # indeterminate recurrences: one total per arm (all days), shown only when there are any
    ind_block <- do.call(rbind, lapply(arms$arm, function(a) {
      x <- wo[wo$arm == a & wo$who_class %in% c("LCF", "LPF"), ]
      cl <- calls[x$id]; cl[is.na(cl)] <- "IND"
      data.frame(arm = a, group = "Indeterminate recurrences", row = "Total",
                 value = .fi(sum(cl == "IND" & x$failure_day >= prep$settings$early_day)))
    }))
    if (all(ind_block$value %in% c("0", "\u2013"))) ind_block <- NULL
    if (!is.null(ind_block) && isTRUE(prep$settings$t4_ind_reasons)) {
      rs <- indeterminate_reasons(prep)
      lv <- c("Recurrence sample negative or failed", "Day 0 sample missing, negative or failed",
              "Recurrence not genotyped", "Marker needed for the call not typed")
      ind_block <- rbind(ind_block, do.call(rbind, lapply(arms$arm, function(a) {
        x <- rs[rs$arm == a, ]
        data.frame(arm = a, group = "Indeterminate recurrences", row = paste0("\u2003", lv),
                   value = vapply(lv, function(l) .fi(sum(x$reason == l)), ""), stringsAsFactors = FALSE)
      })))
    }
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
                 value = c(nfmt(r$n), nfmt(r$failures), .pct_ci(r$est, r$lower, r$upper, pct = FALSE)))
    } else {
      unc <- r$method == "uncorrected"
      rows <- c("N", "ACPR", "Failures", if (!unc) "Censored: new infection",
                if (any(e$cens_lpf > 0)) "Censored: LPF",
                if (!unc && any(e$cens_ind > 0)) "Censored: indeterminate",
                "Censored: withdrawn or lost to follow-up", "KM efficacy % (95% CI)")
      vals <- c(N = nfmt(r$n), ACPR = .fi(r$acpr), Failures = nfmt(r$failures),
                "Censored: new infection" = nfmt(r$cens_new), "Censored: LPF" = nfmt(r$cens_lpf),
                "Censored: indeterminate" = nfmt(r$cens_ind),
                "Censored: withdrawn or lost to follow-up" = nfmt(r$cens_other),
                "KM efficacy % (95% CI)" = .pct_ci(r$est, r$lower, r$upper, pct = FALSE))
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
    "Deterministic methods: Clopper-Pearson (per protocol) and log-log (Kaplan-Meier) 95% CI. When no failures occurred, the Kaplan-Meier lower bound is the exact 95% Clopper-Pearson bound for the number at risk at the end of follow-up.",
    paste0("Probabilistic methods (MalReBay, ASTER): expected values over ", s$n_draws,
           " draws of the recurrence classification; 95% intervals combine classification and sampling uncertainty (Jeffreys beta for the sampling component, so they can be slightly narrower than Clopper-Pearson; non-integer N and failures are expected values)."))
}

.t5 <- function(prep, arms) .tab("t5", "Table 5. Per-protocol efficacy by site and drug",
                                 .eff_tab(prep$efficacy$primary, "PP", arms), .eff_footnote(prep))
.t6 <- function(prep, arms) .tab("t6", "Table 6. Kaplan-Meier efficacy by site and drug",
                                 .eff_tab(prep$efficacy$primary, "KM", arms), .eff_footnote(prep))
.t7 <- function(prep, arms) {
  e <- prep$efficacy$secondary
  if (is.null(e) || !nrow(e)) return(NULL)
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
  if (!is.null(prep$geno)) tabs$t12 <- tryCatch(.diversity_table(prep), error = function(e) NULL)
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
    lab <- if (!is.null(arms)) .col_labels(arm_cols, arms) else sub(" - ", "\n", arm_cols)
    ft <- flextable::set_header_labels(ft, values = setNames(as.list(c("", lab)), c("row", arm_cols)))
    ft <- flextable::align(ft, j = arm_cols, align = "center", part = "all")
    ft <- flextable::bold(ft, j = "row", part = "body")
  }
  if (length(tab$footnote)) ft <- flextable::add_footer_lines(ft, tab$footnote)
  # gene names and n, N, p in italics (before the text styles, which the new chunks inherit)
  ft <- .italicize_ft(ft)
  ft <- flextable::bg(ft, bg = "#1a1a1a", part = "header")
  ft <- flextable::color(ft, color = "white", part = "header")
  ft <- flextable::bold(ft, part = "header")
  ft <- flextable::fontsize(ft, size = 9, part = "all")
  ft <- flextable::set_caption(ft, tab$title)
  ft <- flextable::font(ft, fontname = "Arial", part = "all")
  ft <- flextable::fontsize(ft, size = 8, part = "footer")
  ft <- flextable::padding(ft, padding.top = 2, padding.bottom = 2, padding.left = 3, padding.right = 3, part = "all")
  ft <- flextable::padding(ft, padding.top = 0.5, padding.bottom = 0.5, part = "footer")
  ft <- flextable::line_spacing(ft, space = 1, part = "all")
  # long tables: light separators between rows
  if (isTRUE(tab$separators)) ft <- flextable::border_inner_h(ft, border = officer::fp_border(color = "#C8C8C8", width = 0.4), part = "body")
  ft <- flextable::autofit(ft)
  if (!is.null(width)) ft <- flextable::fit_to_width(ft, max_width = width)
  ft
}

#' Flextable of a report table laid out at an exact width (for images)
#'
#' Columns are stretched or narrowed (text wraps within cells) so that the table
#' is exactly `width` inches wide; the font is reduced only when the columns
#' would otherwise become too narrow. Images pasted into a document are scaled
#' to the text width, so a table drawn at the text width keeps its font size
#' (6.5 in: Letter or A4 portrait with default margins, e.g. Google Docs or Word).
#' @param width table width in inches
#' @param size body and header font size (points); footnotes are 1.5 points smaller
#' @param title add the title as the first header line (captions are not drawn in images)
#' @param layout font size and column widths to reuse (attribute "tes_layout" of
#'   a previous result), e.g. for the pieces of a table split across pages
#' @export
table_flextable_fixed <- function(tab, arms = NULL, width = 6.5, size = 10, title = TRUE, layout = NULL) {
  ft <- NULL
  d <- tab$data
  grouped <- "row" %in% names(d) && !isTRUE(tab$plain)
  cols <- if (grouped) setdiff(names(d), "group") else names(d)
  hdr <- if (grouped && !is.null(arms)) c("", .col_labels(cols[-1], arms)) else cols
  sizes <- if (is.null(layout)) seq(size, 7, by = -0.5) else layout$size
  for (sz in sizes) {
    ft <- tes_flextable(tab, arms)
    ft <- flextable::fontsize(ft, size = sz, part = "header")
    ft <- flextable::fontsize(ft, size = sz, part = "body")
    ft <- flextable::fontsize(ft, size = sz - 1.5, part = "footer")
    if (!is.null(layout)) { w <- layout$widths; break }
    ft <- flextable::autofit(ft)
    w <- flextable::dim_pretty(ft, part = "all")$widths
    if (length(w) != length(cols)) break
    if (sum(w) <= width) { w <- w * width / sum(w); break }
    # narrowest width of each column: its longest unbreakable word (text wraps at spaces)
    minw <- vapply(seq_along(cols), function(j)
      max(.word_width(d[[cols[j]]], sz, bold = grouped && j == 1), .word_width(hdr[j], sz, bold = TRUE)), numeric(1)) + 0.12
    minw <- pmin(minw, w)
    # wrap only when it leaves some room to spare; otherwise try a smaller font
    if (sum(minw) <= 0.85 * width || sz <= 7) {
      w <- if (sum(minw) <= width) .share_width(minw, w, width) else minw * width / sum(minw)
      break
    }
  }
  ft <- flextable::width(ft, width = w)
  if (title) {
    ft <- flextable::add_header_lines(ft, tab$title)
    sp <- .split_ital(tab$title)
    if (any(sp$ital)) ft <- flextable::compose(ft, i = 1, j = 1, part = "header",
      value = do.call(flextable::as_paragraph, lapply(seq_len(nrow(sp)), function(k) if (sp$ital[k]) flextable::as_i(sp$txt[k]) else flextable::as_chunk(sp$txt[k]))))
    ft <- flextable::bg(ft, i = 1, bg = "white", part = "header")
    ft <- flextable::color(ft, i = 1, color = "black", part = "header")
    ft <- flextable::align(ft, i = 1, align = "left", part = "header")
    ft <- flextable::font(ft, i = 1, fontname = "Arial", part = "header")
    ft <- flextable::fontsize(ft, i = 1, size = size + 1, part = "header")
    ft <- flextable::border_remove(ft)
    ft <- flextable::hline(ft, i = 1, border = officer::fp_border(color = "#1a1a1a", width = 1.5), part = "header")
    ft <- flextable::hline_bottom(ft, border = officer::fp_border(color = "#1a1a1a", width = 1.5), part = "body")
    if (isTRUE(tab$separators)) ft <- flextable::border_inner_h(ft, border = officer::fp_border(color = "#C8C8C8", width = 0.4), part = "body")
  }
  attr(ft, "tes_layout") <- list(size = sz, widths = w)
  ft
}

# Column widths between the narrowest (`minw`) and natural (`natw`) widths, adding
# up to `width`: columns that need little extra room (and columns like them) are
# given their natural width first, so that wrapping is left to the long texts
.share_width <- function(minw, natw, width) {
  gap <- natw - minw; extra <- width - sum(minw); w <- minw
  grp <- round(gap / 0.05)
  for (g in sort(unique(grp))) {
    j <- which(grp == g)
    if (sum(gap[j]) > extra) break
    w[j] <- natw[j]; extra <- extra - sum(gap[j]); gap[j] <- 0
  }
  if (sum(gap) > 0) w <- w + gap * extra / sum(gap) else w <- w * width / sum(w)
  w
}

# Width (inches) of the longest word of each string, Arial/Helvetica metrics
.word_width <- function(x, size, bold = FALSE) {
  # text wraps at spaces and line breaks only (not at non-breaking spaces)
  x <- unique(unlist(strsplit(as.character(x[!is.na(x)]), "[ \t\n]+")))
  x <- x[nzchar(x)]
  if (!length(x)) return(0)
  old <- grDevices::dev.cur()
  if (requireNamespace("ragg", quietly = TRUE)) {
    ragg::agg_png(tempfile(fileext = ".png")); fam <- "Arial"
  } else {
    grDevices::pdf(NULL, encoding = "CP1252"); fam <- "Helvetica"
  }
  on.exit({ grDevices::dev.off(); if (old > 1) grDevices::dev.set(old) })
  gp <- grid::gpar(fontsize = size, fontface = if (bold) "bold" else "plain", fontfamily = fam)
  suppressWarnings(max(vapply(x, function(z) grid::convertWidth(grid::grobWidth(grid::textGrob(z, gp = gp)), "in", valueOnly = TRUE), numeric(1))))
}

# PDF output for tables and the Supplementary File. Pages are drawn with
# svglite (text measured with the same font metrics as the flextable layout) and
# converted to PDF with rsvg, which embeds the fonts; pages are joined with qpdf.
# cairo_pdf() is avoided: it measures text slightly wider than the flextable
# layout, which shifts left-aligned text out of its cells. Without svglite/rsvg
# the standard pdf() device is used (Helvetica, which has the metrics of Arial).
.pdf_svg_ok <- function(multi = TRUE)
  all(vapply(c("svglite", "rsvg", if (multi) "qpdf"), requireNamespace, logical(1), quietly = TRUE))

.pdf_device <- function(path, width, height, onefile = TRUE) {
  if (is.null(grDevices::pdfFonts("Arial")[[1]])) grDevices::pdfFonts(Arial = grDevices::pdfFonts("Helvetica")[[1]])
  grDevices::pdf(path, width = width, height = height, onefile = onefile, encoding = "WinAnsi", useDingbats = FALSE)
}

# Page writer: w$new_page() starts a page (the first call starts page 1),
# w$close() finishes the file
.pdf_writer <- function(path, width, height, multi = TRUE) {
  svg <- .pdf_svg_ok(multi)
  dir <- tempfile("pdfpages_"); dir.create(dir)
  n <- 0; open <- FALSE
  if (!svg) { .pdf_device(path, width, height); open <- TRUE }
  list(
    svg = svg,
    new_page = function(w = width, h = height) {
      n <<- n + 1
      if (svg) {
        if (open) grDevices::dev.off()
        svglite::svglite(file.path(dir, sprintf("p%04d.svg", n)), width = w, height = h, bg = "white")
        open <<- TRUE
      } else grid::grid.newpage()
    },
    close = function() {
      if (open) grDevices::dev.off()
      open <<- FALSE
      if (svg) {
        svgs <- sort(list.files(dir, "\\.svg$", full.names = TRUE))
        pdfs <- sub("\\.svg$", ".pdf", svgs)
        for (k in seq_along(svgs)) rsvg::rsvg_pdf(svgs[k], pdfs[k])
        if (length(pdfs) == 1) file.copy(pdfs, path, overwrite = TRUE) else qpdf::pdf_combine(pdfs, path)
      }
      unlink(dir, recursive = TRUE)
      invisible(path)
    })
}

# Characters outside CP1252 replaced for the PDF device (indents use an em space)
.pdf_safe_tab <- function(tab) {
  f <- function(x) if (is.character(x)) gsub("\u03b1", "alpha", gsub("\u2003", "\u00a0\u00a0\u00a0", x, fixed = TRUE), fixed = TRUE) else x
  tab$data[] <- lapply(tab$data, f); tab$title <- f(tab$title); tab$footnote <- f(tab$footnote)
  tab
}

# Draw a flextable laid out at a fixed width into a PNG or PDF of that width
.save_table_image <- function(ft, path, width) {
  gr <- flextable::gen_grob(ft, fit = "fixed", just = "center")
  d <- dim(gr)
  w <- max(width, d$width) + 0.06; h <- d$height + 0.06
  if (tolower(tools::file_ext(path)) == "pdf") {
    pw <- .pdf_writer(path, w, h, multi = FALSE)
    pw$new_page(); plot(gr); pw$close()
    return(invisible(path))
  } else if (requireNamespace("ragg", quietly = TRUE)) {
    ragg::agg_png(path, width = w, height = h, units = "in", res = 300, background = "white")
  } else {
    grDevices::png(path, width = w, height = h, units = "in", res = 300, bg = "white", type = if (isTRUE(capabilities("cairo"))) "cairo" else NULL)
  }
  on.exit(grDevices::dev.off())
  plot(gr)
  invisible(path)
}

#' Reasons for indeterminate recurrences (primary classification)
#'
#' Late failures on or after the early day that the primary method leaves
#' indeterminate: recurrence sample negative or failed; day 0 sample missing,
#' negative or failed; recurrence not genotyped; or both samples genotyped but
#' a marker needed for the call not typed in one of them.
#' @return data frame: id, arm, site, status, reason
#' @export
indeterminate_reasons <- function(prep) {
  w <- prep$who; calls <- .primary_calls(prep)
  x <- w[w$who_class %in% c("LCF", "LPF") & w$failure_day >= prep$settings$early_day, , drop = FALSE]
  cl <- unname(calls[x$id]); cl[is.na(cl)] <- "IND"
  x <- x[cl == "IND", , drop = FALSE]
  if (!nrow(x)) return(data.frame(id = character(), arm = character(), site = character(), status = character(), reason = character()))
  st <- prep$pairs$status[match(x$id, prep$pairs$id)]
  st[is.na(st)] <- "not genotyped"
  reason <- dplyr::case_when(
    st == "recurrence negative / failed" ~ "Recurrence sample negative or failed",
    st %in% c("day 0 negative / failed", "no day 0 sample") ~ "Day 0 sample missing, negative or failed",
    st %in% c("not genotyped", "no recurrence sample") ~ "Recurrence not genotyped",
    TRUE ~ "Marker needed for the call not typed")
  data.frame(id = x$id, arm = x$arm, site = x$site, status = st, reason = reason, stringsAsFactors = FALSE)
}
