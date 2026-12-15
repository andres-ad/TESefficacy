# Day 7 partner-drug concentration sub-analysis (default: lumefantrine in AL arms).

#' Concentration analysis data
#'
#' Day 7 concentrations of the arms in `settings$conc_drug` with a WHO
#' outcome, merged with baseline covariates and the outcome by the primary
#' recurrence classification.
#'
#' Values below the limit of quantification (BLQ) are the values flagged as
#' BLQ in the lab file, concentrations of zero or below, and (when the LLOQ is
#' known) values below the LLOQ. Handling (`blq`, default
#' `settings$conc_blq`):
#' * `"auto"`: `"impute"` when the LLOQ is set, otherwise `"none"`;
#' * `"none"`: values are kept as reported (rank-based summaries and tests
#'   include them; log-scale models exclude concentrations of zero);
#' * `"impute"`: every BLQ value is set to LLOQ/2. Values the lab already set
#'   to LLOQ/2 are unchanged (the value is set, not halved), so nothing is
#'   imputed twice;
#' * `"upper"`: every BLQ value is set to the LLOQ (upper bound; sensitivity
#'   analysis);
#' * `"lower"`: every BLQ value is set to `settings$conc_blq_lower` times the
#'   LLOQ (default 0.1, a near-zero lower bound; sensitivity analysis);
#' * `"exclude"`: BLQ values are dropped (sensitivity analysis; this removes
#'   the lowest concentrations, which are informative, so it is biased).
#' @param lloq LLOQ in `settings$conc_unit` (default `settings$conc_lloq`)
#' @return data frame with `d7_conc` (after BLQ handling), `d7_conc_raw` and `blq_any`
#' @export
conc_data <- function(prep, blq = NULL, lloq = NULL) {
  if (is.null(prep$conc) || !nrow(prep$conc)) return(NULL)
  s <- prep$settings; w <- prep$who
  if (is.null(lloq)) lloq <- if (is.null(s$conc_lloq)) NA_real_ else s$conc_lloq
  if (is.null(blq)) blq <- if (is.null(s$conc_blq)) "auto" else s$conc_blq
  blq <- match.arg(blq, c("auto", "none", "impute", "upper", "lower", "exclude"))
  if (blq == "auto") blq <- if (is.na(lloq)) "none" else "impute"
  if (blq %in% c("impute", "upper", "lower") && is.na(lloq)) stop("BLQ imputation needs the LLOQ (settings$conc_lloq).")
  lower_frac <- if (is.null(s$conc_blq_lower)) 0.1 else s$conc_blq_lower
  d <- merge(prep$conc, w[, c("id", "site", "drug", "arm", "who_class")], by = "id")
  d <- d[d$drug %in% s$conc_drug & d$who_class %in% c("ACPR", "ETF", "LCF", "LPF"), ]
  if (!nrow(d)) return(NULL)
  d$d7_conc_raw <- d$d7_conc
  d$blq_any <- .is_blq(d, lloq)
  if (blq == "impute") d$d7_conc[d$blq_any] <- lloq / 2
  if (blq == "upper") d$d7_conc[d$blq_any] <- lloq
  if (blq == "lower") d$d7_conc[d$blq_any] <- lloq * lower_frac
  if (blq == "exclude") d <- d[!d$blq_any, ]
  if (!nrow(d)) return(NULL)
  b <- prep$base
  bcols <- intersect(c("id", "age_years", "sex", "waz_clean", "art_mgkg_day", "parasitemia_d0"), names(b))
  d <- merge(d, b[, bcols], by = "id", all.x = TRUE)
  d$outcome <- factor(ifelse(d$who_class == "ACPR", "ACPR", "Treatment failure"),
                      levels = c("ACPR", "Treatment failure"))
  calls <- .primary_calls(prep)
  cl <- if (length(calls)) unname(calls[d$id]) else rep(NA_character_, nrow(d))
  early <- d$id %in% prep$who$id[!is.na(prep$who$failure_day) & prep$who$failure_day < s$early_day]
  d$outcome_geno <- factor(dplyr::case_when(
    d$who_class == "ACPR" ~ "ACPR",
    d$who_class == "ETF" ~ "ETF",
    early ~ "Indeterminate",
    cl %in% "R" ~ "Recrudescence", cl %in% "NI" ~ "New infection", TRUE ~ "Indeterminate"),
    levels = c("ACPR", "ETF", "Recrudescence", "New infection", "Indeterminate"))
  attr(d, "blq") <- blq; attr(d, "lloq") <- lloq
  d
}

# BLQ: flagged by the lab, zero or below, or below the LLOQ when known
.is_blq <- function(d, lloq) {
  b <- (!is.na(d$blq) & d$blq) | (!is.na(d$d7_conc) & d$d7_conc <= 0)
  if (!is.na(lloq)) b <- b | (!is.na(d$d7_conc) & d$d7_conc < lloq - 1e-12)
  b
}

#' Data checks of day 7 concentrations below the limit of quantification
#'
#' Reports the minimum, ties at the minimum, zeros, values flagged BLQ, values
#' below the LLOQ and values close to LLOQ/2 (which suggest that the lab
#' already imputed them), overall and by site.
#' @param lloq LLOQ in `settings$conc_unit` (e.g. 0.0391 \u00b5g/mL); default `settings$conc_lloq`
#' @param tol values within `tol` of LLOQ/2 are reported as "close to LLOQ/2"
#' @return list(summary = data frame by site and overall, values = participants with low values)
#' @export
conc_blq_checks <- function(prep, lloq = NULL, tol = 0.001) {
  d <- conc_data(prep, blq = "none", lloq = NA)
  if (is.null(d)) return(NULL)
  if (is.null(lloq)) lloq <- prep$settings$conc_lloq
  if (is.null(lloq)) lloq <- NA_real_
  one <- function(x, lab) {
    v <- x$d7_conc_raw; mn <- suppressWarnings(min(v, na.rm = TRUE))
    data.frame(site = lab, n = length(v), min = mn, n_at_min = sum(abs(v - mn) < 1e-12),
               n_zero_or_below = sum(v <= 0), n_flagged_blq = sum(x$blq %in% TRUE),
               n_below_lloq = if (is.na(lloq)) NA_integer_ else sum(v < lloq - 1e-12),
               n_close_to_half_lloq = if (is.na(lloq)) NA_integer_ else sum(abs(v - lloq / 2) <= tol),
               n_blq_any = sum(.is_blq(x, lloq)), stringsAsFactors = FALSE)
  }
  sm <- rbind(do.call(rbind, lapply(sort(unique(d$site)), function(si) one(d[d$site == si, ], si))), one(d, "All"))
  low <- d[.is_blq(d, lloq) | (!is.na(lloq) & abs(d$d7_conc_raw - lloq / 2) <= tol) | abs(d$d7_conc_raw - min(d$d7_conc_raw)) < 1e-12, ]
  low <- low[order(low$d7_conc_raw), c("id", "site", "arm", "who_class", "outcome_geno", "d7_conc_raw", "blq")]
  names(low)[names(low) == "d7_conc_raw"] <- "d7_conc"
  rownames(low) <- NULL
  list(summary = sm, values = low, lloq = lloq)
}

# "Benjamini-Hochberg adjusted", "unadjusted", ...
.p_adjust_label <- function(adjust) switch(adjust, none = "unadjusted", holm = "Holm-adjusted", BH = "Benjamini-Hochberg adjusted",
                                           bonferroni = "Bonferroni-adjusted", "adjusted")

# Footnote on the handling of values below the LLOQ
.blq_note <- function(d) {
  h <- attr(d, "blq"); lloq <- attr(d, "lloq")
  if (identical(h, "impute")) return(paste0("Values below the limit of quantification (LLOQ ", lloq, "), flagged by the laboratory or zero, were set to LLOQ/2 (", signif(lloq / 2, 3), "); values already at LLOQ/2 were not imputed again."))
  if (identical(h, "upper")) return(paste0("Values below the limit of quantification (LLOQ ", lloq, ") were set to the LLOQ (upper bound)."))
  if (identical(h, "lower")) return(paste0("Values below the limit of quantification (LLOQ ", lloq, ") were set to a near-zero lower bound."))
  if (identical(h, "exclude")) return("Values below the limit of quantification were excluded.")
  "Concentrations are as reported by the laboratory; concentrations of zero are excluded from log-scale models."
}

.fp <- function(p) ifelse(is.na(p), "\u2013", ifelse(p < 0.001, "< 0.001", formatC(p, format = "f", digits = 3)))

.conc_label <- function(s) {
  nm <- s$conc_name; paste0(toupper(substr(nm, 1, 1)), substr(nm, 2, nchar(nm)))
}

#' Concentration tables (by outcome, threshold, logistic regression, ACPR by site, multivariable regression)
#' @export
concentration_tables <- function(prep) {
  d <- conc_data(prep)
  if (is.null(d)) return(list())
  prep$settings$conc_name <- tr(prep$settings$conc_name, prep$settings$output_lang)
  s <- prep$settings; thr <- s$conc_threshold; u <- s$conc_unit; nm <- s$conc_name
  arms_txt <- paste(s$conc_drug, collapse = ", ")
  med_iqr <- function(x) c(.f(stats::median(x), 3),
                           paste0(.f(stats::quantile(x, .25), 3), "\u2013", .f(stats::quantile(x, .75), 3)))
  by_out <- do.call(rbind, lapply(levels(d$outcome), function(o) {
    x <- d$d7_conc[d$outcome == o]
    if (!length(x)) return(NULL)
    stats::setNames(data.frame(o, length(x), med_iqr(x)[1], med_iqr(x)[2]),
                    c("Group", "N", paste0("Median (", u, ")"), "IQR"))
  }))
  pw <- tryCatch(stats::wilcox.test(d7_conc ~ outcome, data = d)$p.value, error = function(e) NA)
  out <- list(t10a = list(id = "t10a", title = paste0("Table 10a. Day 7 ", nm, " by outcome (", arms_txt, ")"),
                          data = by_out, footnote = paste0("Wilcoxon test: p = ", .fp(pw), "."), plain = TRUE))
  if (!is.na(thr)) {
    lv <- c(paste0("< ", thr, " ", u), paste0(">= ", thr, " ", u))
    d$below <- factor(ifelse(d$d7_conc < thr, lv[1], lv[2]), levels = lv)
    th <- do.call(rbind, lapply(lv, function(g) {
      x <- d[d$below == g, ]
      data.frame(Group = g, `Total N` = nrow(x), `N failures` = sum(x$outcome != "ACPR"),
                 `% failure` = if (nrow(x)) paste0(.f(100 * mean(x$outcome != "ACPR"), 1), "%") else "\u2013",
                 check.names = FALSE)
    }))
    pf <- tryCatch(stats::fisher.test(table(d$below, d$outcome))$p.value, error = function(e) NA)
    out$t10b <- list(id = "t10b", title = paste0("Table 10b. Treatment failure by ", nm, " threshold (", thr, " ", u, ")"),
                     data = th, footnote = paste0("Fisher exact test: p = ", .fp(pf), "."), plain = TRUE)
  }
  dr <- d[d$d7_conc > 0, ]
  n_zero <- sum(d$d7_conc <= 0)
  lr <- tryCatch({
    fit <- stats::glm(I(outcome != "ACPR") ~ log(d7_conc), data = dr, family = stats::binomial())
    co <- summary(fit)$coefficients
    ci <- suppressMessages(suppressWarnings(stats::confint(fit)))
    data.frame(Variable = paste0("Day 7 ", nm, ", log (", u, ")"), OR = .f(exp(co[2, 1]), 2),
               `95% CI` = paste0(.f(exp(ci[2, 1]), 2), "\u2013", .f(exp(ci[2, 2]), 2)), p = .fp(co[2, 4]),
               check.names = FALSE)
  }, error = function(e) NULL)
  if (!is.null(lr)) out$t10c <- list(
    id = "t10c", title = paste0("Table 10c. Logistic regression: ", nm, " and uncorrected treatment failure"),
    data = lr, plain = TRUE,
    footnote = paste0("Model fitted on n = ", nrow(dr), " participants",
                      if (n_zero) paste0(" (", n_zero, " excluded for a concentration of zero)") else "",
                      ". 95% CI by profile likelihood."))
  da <- d[d$outcome == "ACPR", ]
  bs <- do.call(rbind, lapply(sort(unique(da$site)), function(si) {
    x <- da$d7_conc[da$site == si]
    stats::setNames(data.frame(si, length(x), med_iqr(x)[1], med_iqr(x)[2]),
                    c("Site", "N", paste0("Median (", u, ")"), "IQR"))
  }))
  if (length(unique(da$site)) > 1) {
    pk <- tryCatch(stats::kruskal.test(d7_conc ~ factor(site), data = da)$p.value, error = function(e) NA)
    out$t10d <- list(id = "t10d", title = paste0("Table 10d. Day 7 ", nm, " among participants with ACPR, by site"),
                     data = bs, footnote = paste0("Kruskal-Wallis: p = ", .fp(pk), "."), plain = TRUE)
  }
  mvr <- .conc_mvr(d, prep)
  if (!is.null(mvr)) out$t10e <- mvr
  fm <- conc_failure_models(prep, d)
  if (!is.null(fm)) out$t10f <- .conc_failure_table(fm, prep)
  if (length(prep$methods)) {
    ct <- tryCatch(conc_outcome_tests(prep, d), error = function(e) NULL)
    if (!is.null(ct)) out$t10g <- .conc_outcome_table(ct, prep)
  }
  dm <- tryCatch(day3_dose_models(prep), error = function(e) NULL)
  if (!is.null(dm)) out$t11 <- .day3_table(dm, prep)
  out[intersect(c("t10a", "t10b", "t10c", "t10d", "t10e", "t10f", "t10g", "t11"), names(out))]
}

#' Failure as a function of day 7 concentration: crude and adjusted models
#'
#' Firth's penalised logistic regression (suited to few events) of three
#' outcomes against log2 concentration: uncorrected failure (ETF, LCF, LPF),
#' PCR-corrected failure (ETF, failures before the early day, recrudescences;
#' new infections and indeterminate excluded) and new infection (vs ACPR).
#' Odds ratios are per halving of the concentration.
#'
#' Adjustment (`settings$conc_adjust`, one entry per outcome):
#' * `"full"`: one model with site (or arm, a categorical term) and all the
#'   covariates of the concentration settings (dose, WAZ, age as continuous
#'   linear terms; optionally sex);
#' * `"single"`: one model per covariate (site, dose, WAZ, age), each
#'   adjusting for that covariate only; the range of these odds ratios is
#'   reported. Used when there are too few events for a full model.
#' Default: full adjustment for uncorrected failure only, one covariate at a
#' time for PCR-corrected failure and new infection. All models of an outcome
#' are fitted on the same participants (complete data for every covariate).
#' @param strategy named character vector (`unc`, `cor`, `new`) of "full",
#'   "single" or "none"; default `settings$conc_adjust`
#' @return data frame, one row per outcome and model; attribute `flow` counts
#'   the participants excluded (concentration of zero, missing covariates)
#' @export
conc_failure_models <- function(prep, d = conc_data(prep), strategy = NULL) {
  if (is.null(d)) return(NULL)
  s <- prep$settings
  if (is.null(strategy)) strategy <- if (is.null(s$conc_adjust)) c(unc = "full", cor = "single", new = "single") else s$conc_adjust
  strategy <- c(unc = "full", cor = "single", new = "single")[c("unc", "cor", "new")] |>
    (\(x) { x[names(strategy)] <- strategy; x })()
  n_all <- nrow(d)
  n_nonpos <- sum(d$d7_conc <= 0)
  d <- d[d$d7_conc > 0, ]
  if (nrow(d) < 10) return(NULL)
  d$lc <- -log2(d$d7_conc)           # coefficient = log OR per halving
  calls <- .primary_calls(prep)
  cl <- if (length(calls)) unname(calls[d$id]) else rep(NA_character_, nrow(d))
  early <- d$who_class %in% c("LCF", "LPF") & d$id %in% prep$who$id[prep$who$failure_day < s$early_day]
  d$y_unc <- as.integer(d$who_class != "ACPR")
  d$y_cor <- ifelse(d$who_class == "ACPR", 0L,
                    ifelse(d$who_class == "ETF" | early | (cl %in% "R"), 1L, NA_integer_))
  d$y_new <- ifelse(d$who_class == "ACPR", 0L, ifelse(!early & cl %in% "NI", 1L, NA_integer_))
  multi_drug <- length(unique(d$drug)) > 1
  d$grp <- factor(if (multi_drug) d$arm else d$site)
  grp_name <- if (multi_drug) "arm" else "site"
  covs_all <- c(dose = "art_mgkg_day", waz = "waz_clean", age = "age_years", sex = "sex")
  covs <- covs_all[intersect(s$conc_covariates, names(covs_all))]
  covs <- covs[vapply(covs, function(v) sum(!is.na(d[[v]])) >= 5 && length(unique(stats::na.omit(d[[v]]))) > 1, logical(1))]
  outcomes <- c(y_unc = "Uncorrected failure (ETF, LCF, LPF)",
                y_cor = "PCR-corrected failure (ETF, recrudescence)",
                y_new = "New infection")
  strat <- c(y_unc = strategy[["unc"]], y_cor = strategy[["cor"]], y_new = strategy[["new"]])
  if (!length(prep$methods)) outcomes <- outcomes["y_unc"]
  rows <- list(); flow <- list()
  for (o in names(outcomes)) {
    has_grp <- length(unique(d$grp[!is.na(d[[o]])])) > 1
    adj <- c(if (has_grp) "grp", unname(covs))
    dd0 <- d[!is.na(d[[o]]), ]
    miss <- vapply(adj, function(v) sum(is.na(dd0[[v]])), numeric(1))
    dd <- dd0[stats::complete.cases(dd0[, c("lc", adj), drop = FALSE]), ]
    flow[[o]] <- list(outcome = outcomes[[o]], n_outcome = nrow(dd0),
                      n_model = nrow(dd), n_missing_cov = nrow(dd0) - nrow(dd),
                      missing_by_cov = stats::setNames(miss, c(grp = grp_name, stats::setNames(c(dose = "dose", waz = "WAZ", age = "age", sex = "sex")[names(covs)], covs))[adj]))
    if (!nrow(dd)) next
    dd$grp <- droplevels(dd$grp)
    ev <- sum(dd[[o]]); if (ev < 2 || ev == nrow(dd)) next
    fit1 <- function(terms) tryCatch(firth_logistic(stats::reformulate(terms, o), dd, terms = "lc"),
                                     error = function(e) NULL)
    nice <- c(dose = "dose", waz = "WAZ", age = "age", sex = "sex")
    lab_of <- function(v) if (v == "grp") grp_name else nice[[names(covs)[match(v, covs)]]]
    add <- function(model, fit, terms_adj) {
      if (is.null(fit)) return(invisible())
      k <- attr(fit, "k")
      rows[[length(rows) + 1]] <<- data.frame(
        outcome = outcomes[[o]], model = model, n = nrow(dd), events = ev, epv = ev / k,
        or = exp(fit$estimate), lower = exp(fit$lower), upper = exp(fit$upper), p = fit$p,
        adjusted_for = paste(vapply(terms_adj, lab_of, ""), collapse = ", "), stringsAsFactors = FALSE)
    }
    add("Crude", fit1("lc"), character())
    if (!length(adj) || strat[[o]] == "none") next
    if (strat[[o]] == "full") {
      add("Adjusted", fit1(c("lc", adj)), adj)
    } else {
      for (v in adj) add(paste("Adjusted for", lab_of(v)), fit1(c("lc", v)), v)
    }
  }
  if (!length(rows)) return(NULL)
  out <- do.call(rbind, rows)
  attr(out, "flow") <- list(n_with_conc = n_all, n_zero_excluded = n_nonpos, by_outcome = flow,
                            strategy = strat)
  out
}

# One sentence on the participants excluded from the Firth models
.conc_flow_text <- function(fm) {
  fl <- attr(fm, "flow")
  if (is.null(fl)) return(NULL)
  u <- fl$by_outcome[["y_unc"]]
  miss <- if (!is.null(u)) u$missing_by_cov[u$missing_by_cov > 0] else numeric()
  paste0("Of ", fl$n_with_conc, " participants with a day 7 concentration and a WHO outcome, ",
         fl$n_zero_excluded, " had a concentration of zero (excluded from log-scale models)",
         if (!is.null(u)) paste0(" and ", u$n_missing_cov, " had missing covariates",
                                 if (length(miss)) paste0(" (", paste(paste0(names(miss), " ", miss), collapse = ", "), ")") else "",
                                 "; uncorrected failure models: n = ", u$n_model) else "",
         ".")
}

.conc_failure_table <- function(fm, prep) {
  s <- prep$settings
  rows <- list()
  for (o in unique(fm$outcome)) {
    x <- fm[fm$outcome == o, ]
    rows[[length(rows) + 1]] <- data.frame(
      Outcome = o, Model = x$model, `N (events)` = paste0(x$n, " (", x$events, ")"),
      `OR per halving (95% CI)` = paste0(.f(x$or, 2), " (", .f(x$lower, 2), "\u2013", .f(x$upper, 2), ")"),
      p = .fp(x$p), `Events per variable` = .f(x$epv, 1), check.names = FALSE)
    sg <- x[startsWith(x$model, "Adjusted for "), ]
    if (nrow(sg) > 1) rows[[length(rows) + 1]] <- data.frame(
      Outcome = o, Model = "Range, one covariate at a time", `N (events)` = "",
      `OR per halving (95% CI)` = paste0(.f(min(sg$or), 2), "\u2013", .f(max(sg$or), 2)),
      p = "", `Events per variable` = "", check.names = FALSE)
  }
  d <- do.call(rbind, rows)
  lab <- method_labels(prep)[[s$primary_method]]
  full_adj <- unique(fm$adjusted_for[fm$model == "Adjusted"])
  list(id = "t10f", title = paste0("Table 10f. Treatment failure and day 7 ", s$conc_name, ": crude and adjusted models"),
       data = d, plain = TRUE,
       footnote = c(paste0("Firth's penalised logistic regression; odds ratio per halving of the day 7 ", s$conc_name,
                           " concentration (OR > 1: lower exposure, higher odds of the outcome); profile penalised-likelihood 95% CI and likelihood-ratio p-values. ",
                           "Each outcome is compared with ACPR; all models of an outcome use the same participants."),
                    paste0(if (length(full_adj)) paste0("Adjusted: ", full_adj[1], " (site categorical; dose, WAZ and age continuous, linear). ") else "",
                           if (any(startsWith(fm$model, "Adjusted for "))) "With few events, models were adjusted for one covariate at a time (site, dose, WAZ, age) and the range of these odds ratios is given. " else "",
                           "Events per variable: events divided by the number of model coefficients (site with k levels counts as k \u2212 1)."),
                    paste0("PCR-corrected failure and new infection classified with ", lab,
                           if (s$primary_method %in% c("malrebay", "aster")) paste0(" (P(R) >= ", s$prob_threshold, ")") else "",
                           "; indeterminate recurrences are excluded."),
                    .conc_flow_text(fm),
                    "Dose, nutritional status and age influence exposure: adjusting for them estimates the association of concentration with failure independent of these factors, not its total effect.",
                    if (any(fm$model == "Adjusted" & fm$epv < 5)) "Fewer than 5 events per variable in some adjusted models: interpret with caution." else NULL))
}

#' Forest plot of crude and adjusted odds ratios (failure vs concentration)
#' @export
plot_conc_failure <- function(res) {
  fm <- conc_failure_models(res)
  if (is.null(fm)) return(NULL)
  lang <- res$settings$output_lang
  fm$type <- ifelse(fm$model == "Crude", "Crude", ifelse(fm$model == "Adjusted", "Adjusted (all covariates)", "Adjusted (one covariate)"))
  fm$row <- paste0(fm$outcome, "\r", fm$model)
  fm$row_lab <- ifelse(fm$model %in% c("Crude", "Adjusted"), tr(fm$outcome, lang), paste0("   ", tr(fm$model, lang)))
  fm$row_lab[fm$model == "Adjusted"] <- ""
  ord <- unique(fm$row)
  fm$row <- factor(fm$row, levels = rev(ord))
  fm$upper_plot <- pmin(fm$upper, 1e3)
  types <- c("Crude", "Adjusted (all covariates)", "Adjusted (one covariate)")
  present <- tr(intersect(types, fm$type), lang)
  fm$type <- tr(fm$type, lang)
  p <- ggplot2::ggplot(fm, ggplot2::aes(or, row, colour = type, shape = type)) +
    ggplot2::geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
    ggplot2::geom_pointrange(ggplot2::aes(xmin = lower, xmax = upper_plot), size = 0.35) +
    ggplot2::scale_x_log10() +
    ggplot2::scale_y_discrete(labels = stats::setNames(fm$row_lab, fm$row)) +
    ggplot2::scale_colour_manual(values = stats::setNames(c("#777777", "#1a1a1a", "#3B6FA0"), tr(types, lang)), breaks = present) +
    ggplot2::scale_shape_manual(values = stats::setNames(c(16, 15, 17), tr(types, lang)), breaks = present) +
    ggplot2::labs(title = paste0("Treatment failure and day 7 ", tr(res$settings$conc_name, lang)),
                  x = "Odds ratio per halving of concentration (95% CI, log scale)", y = NULL, colour = NULL, shape = NULL,
                  caption = "Firth's penalised logistic regression.") +
    .theme_tes() + ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0, size = 8), plot.caption.position = "plot")
  .tr_plot(p, lang)
}

# Multivariable linear regression of log concentration: site (or arm) adjusted
# for dose, nutritional status, age (and optionally sex). Coefficients are
# reported as geometric mean ratios (GMR).
.gvif <- function(fit) {
  X <- stats::model.matrix(fit); asg <- attr(X, "assign")
  keep <- asg > 0; X <- X[, keep, drop = FALSE]; asg <- asg[keep]
  labs <- attr(stats::terms(fit), "term.labels")
  if (length(labs) < 2) return(NULL)
  R <- suppressWarnings(stats::cor(X))
  if (anyNA(R)) return(NULL)
  dR <- det(R)
  out <- vapply(seq_along(labs), function(j) {
    i <- which(asg == j)
    g <- det(R[i, i, drop = FALSE]) * det(R[-i, -i, drop = FALSE]) / dR
    g^(1 / (2 * length(i)))
  }, numeric(1))
  stats::setNames(out, labs)
}

.conc_mvr <- function(d, prep) {
  s <- prep$settings
  blq_txt <- .blq_note(d)
  covs_all <- c(dose = "art_mgkg_day", waz = "waz_clean", age = "age_years", sex = "sex")
  lab_all <- c(dose = paste0("Dose of ", paste(unique(prep$drugs$artemisinin[prep$drugs$drug %in% s$conc_drug]), collapse = "/"),
                             " (per 1 mg/kg/day)"),
               waz = "Weight-for-age z-score (per 1 unit)", age = "Age (per year)", sex = "Sex: male vs female")
  if (s$conc_mvr_pop == "acpr") d <- d[d$outcome == "ACPR", ] else d$failure <- as.integer(d$outcome != "ACPR")
  d <- d[d$d7_conc > 0, ]
  if (nrow(d) < 5) return(NULL)
  d$y <- log(d$d7_conc)
  multi_drug <- length(unique(d$drug)) > 1
  arms <- arm_order(prep$who, prep$drugs)
  d$grp <- if (multi_drug) factor(d$arm, levels = intersect(arms$arm, d$arm)) else
    factor(d$site, levels = intersect(unique(arms$site), d$site))
  d$grp <- droplevels(d$grp)
  has_grp <- nlevels(d$grp) > 1
  covs <- covs_all[intersect(s$conc_covariates, names(covs_all))]
  dropped <- character()
  for (k in names(covs)) {
    v <- d[[covs[[k]]]]
    if (sum(!is.na(v)) < 5 || length(unique(v[!is.na(v)])) < 2) { dropped <- c(dropped, k); covs <- covs[names(covs) != k] }
  }
  if (s$conc_mvr_pop == "all") covs <- c(covs, outcome = "failure")
  lab_all <- c(lab_all, outcome = "Outcome: treatment failure vs ACPR")
  if (!has_grp && !length(covs)) return(NULL)
  terms_adj <- c(if (has_grp) "grp", unname(covs))
  cc <- stats::complete.cases(d[, c("y", terms_adj), drop = FALSE])
  dc <- d[cc, ]
  if (nrow(dc) < length(terms_adj) + 3) return(NULL)
  if (has_grp) dc$grp <- droplevels(dc$grp)
  fit <- function(terms) stats::lm(stats::reformulate(terms, "y"), data = dc)
  fadj <- fit(terms_adj)
  gmr <- function(m, term_pattern) {
    co <- summary(m)$coefficients; ci <- suppressMessages(stats::confint(m))
    i <- grep(term_pattern, rownames(co), fixed = TRUE)
    data.frame(term = rownames(co)[i], est = exp(co[i, 1]), lo = exp(ci[i, 1]), hi = exp(ci[i, 2]), p = co[i, 4])
  }
  fmt <- function(r) paste0(.f(r$est, 2), " (", .f(r$lo, 2), "\u2013", .f(r$hi, 2), ")")
  # collinearity: generalised variance inflation factors of the adjusted model (Fox & Monette 1992)
  gv <- .gvif(fadj)
  gvf <- function(term) if (is.null(gv) || is.na(gv[term])) "" else .f(gv[[term]], 2)
  rows <- list()
  if (has_grp) {
    cr <- gmr(fit("grp"), "grp"); ad <- gmr(fadj, "grp")
    ref <- levels(dc$grp)[1]
    p_glob_cr <- tryCatch(stats::anova(fit("1"), fit("grp"))[2, "Pr(>F)"], error = function(e) NA)
    red <- setdiff(terms_adj, "grp")
    p_glob_ad <- tryCatch(stats::anova(fit(if (length(red)) red else "1"), fadj)[2, "Pr(>F)"], error = function(e) NA)
    rows[[length(rows) + 1]] <- data.frame(
      Variable = paste0(if (multi_drug) "Arm" else "Site", " (global test)"), `Crude GMR (95% CI)` = "",
      `p (crude)` = .fp(p_glob_cr), `Adjusted GMR (95% CI)` = "", `p (adjusted)` = .fp(p_glob_ad),
      `GVIF^(1/(2 df))` = gvf("grp"), check.names = FALSE)
    for (j in seq_len(nrow(ad))) {
      rows[[length(rows) + 1]] <- data.frame(
        Variable = paste0("  ", sub("^grp", "", ad$term[j]), " vs ", ref),
        `Crude GMR (95% CI)` = fmt(cr[j, ]), `p (crude)` = .fp(cr$p[j]),
        `Adjusted GMR (95% CI)` = fmt(ad[j, ]), `p (adjusted)` = .fp(ad$p[j]), `GVIF^(1/(2 df))` = "", check.names = FALSE)
    }
  }
  for (k in names(covs)) {
    v <- covs[[k]]
    cr <- gmr(fit(v), v); ad <- gmr(fadj, v)
    rows[[length(rows) + 1]] <- data.frame(
      Variable = lab_all[[k]], `Crude GMR (95% CI)` = fmt(cr[1, ]), `p (crude)` = .fp(cr$p[1]),
      `Adjusted GMR (95% CI)` = fmt(ad[1, ]), `p (adjusted)` = .fp(ad$p[1]), `GVIF^(1/(2 df))` = gvf(v), check.names = FALSE)
  }
  n_pos <- nrow(d); n_cc <- nrow(dc)
  L <- s$output_lang
  short <- c(grp = if (multi_drug) "arm" else "site", art_mgkg_day = "dose (mg/kg/day)", waz_clean = "WAZ", age_years = "age",
             sex = "sex", failure = "outcome")
  model <- paste0("log(", s$conc_name, ") ~ ", paste(tr(short[terms_adj], L), collapse = " + "))
  high <- if (!is.null(gv)) names(gv)[!is.na(gv) & gv > 2.2] else character()
  high_lab <- tr(short[high], L)
  fn <- c(
    paste0("Linear regression of log day 7 ", s$conc_name, "; coefficients exponentiated as geometric mean ratios (GMR)."),
    if (s$conc_mvr_pop == "acpr") "Participants with ACPR only." else "All participants with a WHO outcome, adjusted for outcome.",
    paste0("Adjusted model: ", model, "."),
    if (!is.null(gv)) "Collinearity: GVIF^(1/(2 df)), generalised variance inflation factor of each variable in the adjusted model; values above 2.2 (equivalent to VIF > 5) indicate relevant collinearity." else NULL,
    if (length(high)) paste0("Possible collinearity: ", paste(high_lab, collapse = ", "), ".") else NULL,
    paste0("Crude: one variable at a time; adjusted: all variables in the table. Both fitted on the same ", n_cc,
           " participants with complete data", if (n_pos > n_cc) paste0(" (", n_pos - n_cc, " excluded for missing covariates)") else "", "."),
    if ("waz" %in% names(covs)) "WAZ is not defined above 10 years: older participants are excluded from the adjusted model; remove WAZ from the covariates (Settings) to include them." else NULL,
    if ("dose" %in% names(covs)) "Dose: artemisinin component from the protocol weight bands; in fixed-dose combinations it is proportional to the partner-drug dose." else NULL,
    if (length(dropped)) paste0("Not included (no data or no variation): ", paste(dropped, collapse = ", "), ".") else NULL,
    blq_txt)
  list(id = "t10e", title = paste0("Table 10e. Determinants of day 7 ", s$conc_name, ": multivariable regression"),
       data = do.call(rbind, rows), footnote = fn, plain = TRUE)
}

#' Day 7 concentration by outcome
#'
#' @param by "outcome" (ACPR vs treatment failure), "outcome_geno" (ACPR,
#'   recrudescence, new infection by the primary classification) or "site"
#'   (ACPR only)
#' @param facet for `"outcome_geno"`: `FALSE` draws all sites in one panel
#' @param panels for `"outcome_geno"` with `facet = TRUE`: `"both"` (all sites
#'   and one panel per site), `"all"` (all sites only) or `"sites"` (one panel
#'   per site only)
#' @param tests for `"outcome_geno"`: brackets with the adjusted p-values of
#'   [conc_outcome_tests()] (all sites: site-adjusted regression)
#' @param log_y log10 concentration axis
#' @export
plot_concentration <- function(res, by = c("outcome", "outcome_geno", "site"), facet = TRUE, tests = TRUE,
                               log_y = FALSE, panels = c("both", "all", "sites")) {
  by <- match.arg(by); panels <- match.arg(panels)
  if (!isTRUE(facet)) panels <- "all"
  d <- conc_data(res)
  if (is.null(d)) return(NULL)
  s <- res$settings
  L <- s$output_lang
  s$conc_name <- tr(s$conc_name, L)
  if (by == "site") d <- d[d$outcome == "ACPR", ]
  geno <- by == "outcome_geno"
  if (geno) {
    d <- d[d$outcome_geno %in% c("ACPR", "Recrudescence", "New infection"), ]
    d$outcome_geno <- droplevels(d$outcome_geno)
    if (!nrow(d)) return(NULL)
  }
  lv <- if (is.factor(d[[by]])) levels(droplevels(d[[by]])) else sort(unique(d[[by]]))
  d$group <- factor(tr(as.character(d[[by]]), L), levels = unique(tr(lv, L)))
  d$panel <- tr("All sites", L)
  if (geno && panels != "all" && length(unique(d$site)) > 1) {
    d2 <- d; d2$panel <- d2$site
    d <- if (panels == "sites") d2 else rbind(d, d2)
    d$panel <- factor(d$panel, levels = c(if (panels == "both") tr("All sites", L), sort(unique(d2$site))))
  }
  if (log_y) d <- d[d$d7_conc > 0, ]
  p <- ggplot2::ggplot(d, ggplot2::aes(group, d7_conc))
  if (!is.na(s$conc_threshold)) p <- p + ggplot2::geom_hline(yintercept = s$conc_threshold, linetype = "dashed", colour = "#8C1C1C")
  p <- p + ggplot2::geom_boxplot(outlier.shape = NA, width = 0.45) +
    ggplot2::geom_jitter(width = 0.1, height = 0, alpha = 0.5, size = 1.4)
  if (geno && tests) {
    ct <- tryCatch(conc_outcome_tests(res), error = function(e) NULL)
    br <- .conc_brackets(ct, d, log_y, L)
    if (!is.null(br) && nrow(br)) {
      p <- p + ggplot2::geom_segment(data = br, ggplot2::aes(x = x1, xend = x2, y = y, yend = y), inherit.aes = FALSE, linewidth = 0.3) +
        ggplot2::geom_segment(data = br, ggplot2::aes(x = x1, xend = x1, y = y, yend = y0), inherit.aes = FALSE, linewidth = 0.3) +
        ggplot2::geom_segment(data = br, ggplot2::aes(x = x2, xend = x2, y = y, yend = y0), inherit.aes = FALSE, linewidth = 0.3) +
        ggplot2::geom_text(data = br, ggplot2::aes(x = (x1 + x2) / 2, y = ytxt, label = label), inherit.aes = FALSE, size = 2.6)
    }
  }
  if (geno && length(unique(d$panel)) > 1) p <- p + ggplot2::facet_wrap(~ panel, nrow = 1) +
    ggplot2::scale_x_discrete(labels = function(x) gsub(" ", "\n", x))
  if (log_y) p <- p + ggplot2::scale_y_log10()
  cap <- paste0("Arms: ", paste(s$conc_drug, collapse = ", "), ".",
                if (!is.na(s$conc_threshold)) paste0(" Dashed line: ", s$conc_threshold, " ", s$conc_unit, ".") else "",
                if (geno && tests) paste0(" Brackets: ", .p_adjust_label(if (is.null(s$conc_outcome_adjust)) "BH" else s$conc_outcome_adjust),
                                          " p-values (one-sided for recrudescence; all sites: adjusted for site).") else "")
  cap <- paste(strwrap(cap, width = if (geno && panels == "all") 80 else 140), collapse = "\n")
  p <- p + ggplot2::labs(title = switch(by, outcome = paste("Day 7", s$conc_name, "by outcome"),
                                        outcome_geno = paste("Day 7", s$conc_name, "by genotyped outcome"),
                                        site = paste("Day 7", s$conc_name, "among ACPR, by site")),
                         x = NULL, y = paste0(.conc_label(s), " (", s$conc_unit, ")"), caption = cap) +
    .theme_tes() + ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0, size = 8), plot.caption.position = "plot")
  if (geno && length(unique(d$panel)) > 1) p <- p + ggplot2::theme(axis.text.x = ggplot2::element_text(size = 8))
  .tr_plot(p, L)
}

# Bracket positions for the tested comparisons, per panel
.conc_brackets <- function(ct, d, log_y, L) {
  if (is.null(ct) || is.null(ct$tests) || !nrow(ct$tests)) return(NULL)
  tt <- ct$tests[!is.na(ct$tests$p_adj), ]
  lv <- levels(d$group)
  pos <- stats::setNames(seq_along(lv), lv)
  out <- list()
  for (pn in levels(factor(d$panel))) {
    st <- if (pn == tr("All sites", L)) "All" else pn
    x <- tt[tt$stratum == st, ]
    if (!nrow(x)) next
    v <- d$d7_conc[d$panel == pn]; top <- max(v, na.rm = TRUE)
    rng <- if (log_y) log10(top) - log10(min(v[v > 0])) else top - min(0, min(v))
    x$a <- pos[tr(x$group1, L)]; x$b <- pos[tr(x$group2, L)]
    x <- x[!is.na(x$a) & !is.na(x$b), ]
    if (!nrow(x)) next
    x <- x[order(abs(x$a - x$b)), ]
    for (k in seq_len(nrow(x))) {
      step <- 0.09 * k
      yy <- if (log_y) top * 10^(rng * step) else top + rng * step
      y0 <- if (log_y) yy / 10^(rng * 0.02) else yy - rng * 0.02
      yt <- if (log_y) yy * 10^(rng * 0.035) else yy + rng * 0.035
      out[[length(out) + 1]] <- data.frame(panel = pn, x1 = min(x$a[k], x$b[k]), x2 = max(x$a[k], x$b[k]),
                                           y = yy, y0 = y0, ytxt = yt, label = { fp <- .fp(x$p_adj[k]); if (startsWith(fp, "<")) paste("p", fp) else paste("p =", fp) },
                                           stringsAsFactors = FALSE)
    }
  }
  if (!length(out)) return(NULL)
  out <- do.call(rbind, out)
  if (is.factor(d$panel)) out$panel <- factor(out$panel, levels = levels(d$panel))
  out
}

# ---- Concentration by genotyped outcome (ACPR, recrudescence, new infection) ----

#' Day 7 concentration by genotyped outcome: tests
#'
#' Compares ACPR, recrudescence and new infection (classified with the
#' primary method; ETF and indeterminate excluded), within each site and
#' pooled. Within a site: Wilcoxon rank-sum tests, one-sided for the
#' comparisons with recrudescence (lower concentration in recrudescence) and
#' two-sided for ACPR vs new infection, with a multiple-testing correction of
#' the comparisons of that site (`p_adjust`, default
#' `settings$conc_outcome_adjust`, Benjamini-Hochberg). Pooled: linear regression of the log
#' concentration on outcome and site (site-adjusted geometric mean ratios),
#' with the same one- and two-sided hypotheses and adjustment.
#' @return list(groups = n and median (IQR) by stratum and group, tests = one row per comparison)
#' @export
conc_outcome_tests <- function(prep, d = conc_data(prep), p_adjust = NULL) {
  if (is.null(p_adjust)) p_adjust <- if (is.null(prep$settings$conc_outcome_adjust)) "BH" else prep$settings$conc_outcome_adjust
  p_adjust <- match.arg(p_adjust, c("none", "holm", "BH", "bonferroni"))
  if (is.null(d)) return(NULL)
  lv <- c("ACPR", "Recrudescence", "New infection")
  d <- d[d$outcome_geno %in% lv, ]
  if (!nrow(d) || !any(d$outcome_geno %in% lv[-1])) return(NULL)
  d$g <- factor(as.character(d$outcome_geno), levels = lv)
  sites <- sort(unique(d$site))
  cmp <- list(c("Recrudescence", "ACPR", "less"), c("Recrudescence", "New infection", "less"),
              c("ACPR", "New infection", "two.sided"))
  q <- function(x, pr) if (length(x)) unname(stats::quantile(x, pr)) else NA_real_
  strata <- c(sites, if (length(sites) > 1) "All")
  grp <- do.call(rbind, lapply(strata, function(si) {
    x <- if (si == "All") d else d[d$site == si, ]
    do.call(rbind, lapply(lv, function(g) { v <- x$d7_conc[x$g == g]
      data.frame(stratum = si, group = g, n = length(v), median = q(v, .5), q1 = q(v, .25), q3 = q(v, .75),
                 stringsAsFactors = FALSE) }))
  }))
  tests <- list()
  for (si in sites) {
    x <- d[d$site == si, ]
    r <- do.call(rbind, lapply(cmp, function(cc) {
      a <- x$d7_conc[x$g == cc[1]]; b <- x$d7_conc[x$g == cc[2]]
      p <- if (length(a) && length(b)) suppressWarnings(stats::wilcox.test(a, b, alternative = cc[3], exact = FALSE)$p.value) else NA_real_
      data.frame(stratum = si, group1 = cc[1], group2 = cc[2], n1 = length(a), n2 = length(b),
                 method = "Wilcoxon rank-sum", alternative = if (cc[3] == "less") "one-sided" else "two-sided",
                 estimate = NA_real_, lower = NA_real_, upper = NA_real_, p = p, stringsAsFactors = FALSE)
    }))
    r$p_adj <- stats::p.adjust(r$p, p_adjust)
    tests[[si]] <- r
  }
  # pooled, adjusted for site: log-linear regression (concentrations > 0)
  dp <- d[d$d7_conc > 0, ]
  pooled <- if (length(sites) < 2) NULL else tryCatch({
    if (length(unique(dp$site)) > 1) fit <- stats::lm(log(d7_conc) ~ g + factor(site), data = dp) else fit <- stats::lm(log(d7_conc) ~ g, data = dp)
    b <- stats::coef(fit); keep <- !is.na(b); b <- b[keep]; V <- stats::vcov(fit)[keep, keep, drop = FALSE]; df <- fit$df.residual
    do.call(rbind, lapply(cmp, function(cc) {
      L <- stats::setNames(rep(0, length(b)), names(b))
      if (cc[1] != "ACPR") L[paste0("g", cc[1])] <- 1
      if (cc[2] != "ACPR") L[paste0("g", cc[2])] <- L[paste0("g", cc[2])] - 1
      if (cc[1] == "ACPR") L[paste0("g", cc[2])] <- -1
      if (length(L) != length(b) || !all(names(L) == names(b))) return(NULL)
      est <- sum(L * b); se <- sqrt(drop(t(L) %*% V %*% L))
      tt <- est / se
      p <- if (cc[3] == "less") stats::pt(tt, df) else 2 * stats::pt(-abs(tt), df)
      crit <- stats::qt(0.975, df)
      data.frame(stratum = "All", group1 = cc[1], group2 = cc[2], n1 = sum(dp$g == cc[1]), n2 = sum(dp$g == cc[2]),
                 method = if (length(unique(dp$site)) > 1) "Linear regression of log concentration, adjusted for site" else "Linear regression of log concentration",
                 alternative = if (cc[3] == "less") "one-sided" else "two-sided",
                 estimate = exp(est), lower = exp(est - crit * se), upper = exp(est + crit * se), p = p, stringsAsFactors = FALSE)
    }))
  }, error = function(e) NULL)
  if (!is.null(pooled) && nrow(pooled)) { pooled$p_adj <- stats::p.adjust(pooled$p, p_adjust); tests$All <- pooled }
  tests <- do.call(rbind, tests); rownames(tests) <- NULL
  structure(list(groups = grp, tests = tests, n_zero_pooled = sum(d$d7_conc <= 0)), p_adjust = p_adjust)
}

.conc_outcome_table <- function(ct, prep) {
  s <- prep$settings; u <- s$conc_unit
  g <- ct$groups; tt <- ct$tests
  cell <- function(si, gr) { x <- g[g$stratum == si & g$group == gr, ]
    if (!nrow(x) || x$n == 0) return("–")
    paste0(x$n, "; ", .f(x$median, 3), " (", .f(x$q1, 3), "–", .f(x$q3, 3), ")") }
  pc <- function(si, a, b) { x <- tt[tt$stratum == si & tt$group1 == a & tt$group2 == b, ]
    if (!nrow(x) || is.na(x$p_adj)) return("–")
    paste0(.fp(x$p_adj), if (!is.na(x$estimate)) paste0("\nGMR ", .f(x$estimate, 2), " (", .f(x$lower, 2), "–", .f(x$upper, 2), ")") else "") }
  strata <- unique(g$stratum)
  d <- data.frame(Site = ifelse(strata == "All", "All sites (adjusted for site)", strata),
                  ACPR = vapply(strata, cell, "", gr = "ACPR"),
                  Recrudescence = vapply(strata, cell, "", gr = "Recrudescence"),
                  `New infection` = vapply(strata, cell, "", gr = "New infection"),
                  `Recrudescence vs ACPR` = vapply(strata, pc, "", a = "Recrudescence", b = "ACPR"),
                  `Recrudescence vs new infection` = vapply(strata, pc, "", a = "Recrudescence", b = "New infection"),
                  `ACPR vs new infection` = vapply(strata, pc, "", a = "ACPR", b = "New infection"),
                  check.names = FALSE, stringsAsFactors = FALSE)
  lab <- method_labels(prep)[[s$primary_method]]
  list(id = "t10g", title = paste0("Table 10g. Day 7 ", s$conc_name, " by genotyped outcome"),
       data = d, plain = TRUE,
       footnote = c(paste0("Cells: n; median (IQR), ", u, ". Recurrences classified with ", lab, "; ETF and indeterminate recurrences are not shown."),
                    "By site: Wilcoxon rank-sum tests, one-sided for the comparisons with recrudescence (lower concentration in recrudescence) and two-sided for ACPR vs new infection.",
                    .p_adjust_note(attr(ct, "p_adjust"), NULL, "of each site"),
                    paste0("All sites: linear regression of the log concentration on outcome and site; GMR, geometric mean ratio (95% CI) of the first vs the second group; same hypotheses and adjustment",
                           if (ct$n_zero_pooled) paste0("; ", ct$n_zero_pooled, " concentration(s) of zero excluded from the regression") else "", ".")))
}

# ---- BLQ sensitivity -----------------------------------------------------------

# Adjusted geometric mean ratios of the determinants model (numeric), OLS or Tobit
.conc_gmr_fit <- function(d, prep, tobit = FALSE, lloq = NA) {
  s <- prep$settings
  covs_all <- c(dose = "art_mgkg_day", waz = "waz_clean", age = "age_years", sex = "sex")
  if (identical(s$conc_mvr_pop, "acpr")) d <- d[d$outcome == "ACPR", ] else d$failure <- as.integer(d$outcome != "ACPR")
  covs <- covs_all[intersect(s$conc_covariates, names(covs_all))]
  covs <- covs[vapply(covs, function(v) sum(!is.na(d[[v]])) >= 5 && length(unique(stats::na.omit(d[[v]]))) > 1, logical(1))]
  if (identical(s$conc_mvr_pop, "all")) covs <- c(covs, outcome = "failure")
  d$grp <- factor(d$site)
  terms <- c(if (length(unique(d$site)) > 1) "grp", unname(covs))
  if (!length(terms)) return(NULL)
  if (tobit) {
    if (is.na(lloq)) return(NULL)
    d$cens <- .is_blq(transform(d, d7_conc = d7_conc_raw), lloq)
    d$y <- log(ifelse(d$cens, lloq, d$d7_conc_raw))
  } else {
    d <- d[d$d7_conc > 0, ]
    d$y <- log(d$d7_conc)
  }
  d <- d[stats::complete.cases(d[, c("y", terms)]), ]
  if (nrow(d) < length(terms) + 3) return(NULL)
  if (tobit) {
    fit <- survival::survreg(survival::Surv(y, !cens, type = "left") ~ ., data = d[, c("y", "cens", terms)], dist = "gaussian")
    co <- summary(fit)$table; co <- co[setdiff(rownames(co), c("(Intercept)", "Log(scale)")), , drop = FALSE]
    est <- co[, 1]; se <- co[, 2]; p <- co[, 4]; z <- stats::qnorm(0.975)
  } else {
    fit <- stats::lm(stats::reformulate(terms, "y"), data = d)
    co <- summary(fit)$coefficients[-1, , drop = FALSE]
    est <- co[, 1]; se <- co[, 2]; p <- co[, 4]; z <- stats::qt(0.975, fit$df.residual)
  }
  data.frame(term = rownames(co), gmr = exp(est), lower = exp(est - z * se), upper = exp(est + z * se), p = p,
             n = nrow(d), n_censored = if (tobit) sum(d$cens) else 0L, model = if (tobit) "Tobit" else "Linear", stringsAsFactors = FALSE)
}

#' Sensitivity of the day 7 concentration analyses to values below the LLOQ
#'
#' Repeats the failure models (Firth), the comparisons by genotyped outcome
#' and the determinants model with five handlings of BLQ values: as
#' reported (`"none"`; concentrations of zero excluded from log-scale models),
#' set to LLOQ/2 (`"impute"`), set to the LLOQ (`"upper"`, upper bound), set
#' to `settings$conc_blq_lower` times the LLOQ (`"lower"`, near-zero lower
#' bound) and excluded (`"exclude"`; biased, because it drops the lowest
#' values). With `tobit = TRUE` the determinants model is also fitted as a
#' Tobit (left-censored at the LLOQ) regression of the log concentration.
#' Also returns the proportion of BLQ values by genotyped outcome
#' ([conc_blq_by_outcome()]).
#' @param lloq LLOQ in `settings$conc_unit` (required, e.g. 0.0391)
#' @return list(n, firth, tests, gmr, by_outcome, by_outcome_tests) data frames
#' @export
conc_blq_sensitivity <- function(prep, lloq = prep$settings$conc_lloq, tobit = TRUE) {
  if (is.null(lloq) || is.na(lloq)) stop("Give the LLOQ (e.g. lloq = 0.0391).")
  fr <- if (is.null(prep$settings$conc_blq_lower)) 0.1 else prep$settings$conc_blq_lower
  hs <- c(none = "As reported (zeros excluded from log models)", impute = "BLQ set to LLOQ/2",
          upper = "BLQ set to the LLOQ (upper bound)",
          lower = paste0("BLQ set to ", format(fr), " x LLOQ (lower bound)"),
          exclude = "BLQ excluded (biased: drops the lowest values)")
  out <- list(n = list(), firth = list(), tests = list(), gmr = list())
  for (h in names(hs)) {
    d <- conc_data(prep, blq = h, lloq = lloq)
    if (is.null(d)) next
    out$n[[h]] <- data.frame(handling = hs[[h]], n = nrow(d), n_blq = sum(d$blq_any), n_zero = sum(d$d7_conc <= 0), stringsAsFactors = FALSE)
    fm <- conc_failure_models(prep, d)
    if (!is.null(fm)) out$firth[[h]] <- cbind(handling = hs[[h]], fm)
    ct <- conc_outcome_tests(prep, d)
    if (!is.null(ct)) out$tests[[h]] <- cbind(handling = hs[[h]], ct$tests)
    g <- tryCatch(.conc_gmr_fit(d, prep), error = function(e) NULL)
    if (!is.null(g)) out$gmr[[h]] <- cbind(handling = hs[[h]], g)
  }
  if (tobit) {
    d <- conc_data(prep, blq = "none", lloq = NA)
    g <- tryCatch(.conc_gmr_fit(d, prep, tobit = TRUE, lloq = lloq), error = function(e) NULL)
    if (!is.null(g)) out$gmr$tobit <- cbind(handling = "Tobit, left-censored at the LLOQ", g)
  }
  out <- lapply(out, function(x) { x <- do.call(rbind, x); if (!is.null(x)) rownames(x) <- NULL; x })
  bo <- tryCatch(conc_blq_by_outcome(prep, lloq = lloq), error = function(e) NULL)
  out$by_outcome <- bo$table; out$by_outcome_tests <- bo$tests
  out
}

#' Proportion of day 7 concentrations below the LLOQ by outcome
#'
#' Counts BLQ values (flagged, zero or below the LLOQ, see [conc_data()]) by
#' genotyped outcome, overall and by site, and compares the proportions with
#' Fisher's exact test (two-sided): recrudescence vs ACPR, recrudescence vs
#' new infection and treatment failure (uncorrected) vs ACPR. This needs no
#' assumption about the BLQ values themselves.
#' @param lloq LLOQ in `settings$conc_unit` (default `settings$conc_lloq`)
#' @return list(table, tests)
#' @export
conc_blq_by_outcome <- function(prep, lloq = prep$settings$conc_lloq) {
  if (is.null(lloq)) lloq <- NA_real_
  d <- conc_data(prep, blq = "none", lloq = lloq)
  if (is.null(d)) return(NULL)
  d$blq_any <- .is_blq(transform(d, d7_conc = d7_conc_raw), lloq)
  d$grp <- as.character(d$outcome_geno)
  d$grp[d$grp == "ETF"] <- "Treatment failure (ETF)"
  sites <- c("All sites", sort(unique(as.character(d$site))))
  rows <- list()
  for (si in sites) {
    x <- if (si == "All sites") d else d[d$site == si, ]
    for (g in c("ACPR", "Recrudescence", "New infection", "Indeterminate", "Treatment failure (ETF)", "Treatment failure (all)")) {
      xx <- if (g == "Treatment failure (all)") x[x$outcome != "ACPR", ] else x[x$grp == g, ]
      if (!nrow(xx)) next
      rows[[length(rows) + 1]] <- data.frame(site = si, outcome = g, n_blq = sum(xx$blq_any), n = nrow(xx),
                                             percent = round(100 * mean(xx$blq_any), 1), stringsAsFactors = FALSE)
    }
  }
  tab <- do.call(rbind, rows)
  cmp <- list(c("Recrudescence", "ACPR"), c("Recrudescence", "New infection"), c("Treatment failure (all)", "ACPR"))
  tests <- list()
  for (si in sites) for (cc in cmp) {
    a <- tab[tab$site == si & tab$outcome == cc[1], ]; b <- tab[tab$site == si & tab$outcome == cc[2], ]
    if (!nrow(a) || !nrow(b)) next
    m <- matrix(c(a$n_blq, a$n - a$n_blq, b$n_blq, b$n - b$n_blq), 2, byrow = TRUE)
    ft <- stats::fisher.test(m)
    tests[[length(tests) + 1]] <- data.frame(site = si, group1 = cc[1], group2 = cc[2],
                                             blq1 = paste0(a$n_blq, "/", a$n), blq2 = paste0(b$n_blq, "/", b$n),
                                             odds_ratio = unname(ft$estimate), p = ft$p.value, test = "Fisher's exact (two-sided)",
                                             stringsAsFactors = FALSE)
  }
  list(table = tab, tests = if (length(tests)) do.call(rbind, tests) else NULL)
}

# ---- Early response and dose ------------------------------------------------------

#' Day 3 slide positivity and dose (and day 7 concentration)
#'
#' Firth logistic regression of slide positivity on `day` (default day 3) on
#' the artemisinin-component dose (mg/kg/day, per 1 mg/kg/day) in the arms of
#' `settings$conc_drug` (e.g. AL), pooled (crude, adjusted for site, for log10
#' baseline parasitaemia, and for both) and by site (crude). Denominator:
#' participants with a slide read on that day. With `conc = TRUE`, also
#' against log2 day 7 concentration (OR per halving), in the sites with
#' concentrations.
#' @return data frame, one row per model
#' @export
day3_dose_models <- function(prep, day = 3, conc = TRUE) {
  s <- prep$settings; c0 <- prep$clin; w <- prep$who; b <- prep$base
  pcol <- paste0("parasitemia_d", day)
  if (!pcol %in% names(c0)) return(NULL)
  d <- merge(w[w$drug %in% s$conc_drug, c("id", "site", "arm")], b[, intersect(c("id", "art_mgkg_day", "parasitemia_d0"), names(b))], by = "id")
  p <- c0[[pcol]][match(d$id, c0$id)]
  pos <- c0[[paste0("positive_d", day)]]; pos <- if (is.null(pos)) !is.na(p) & p > 0 else pos[match(d$id, c0$id)]
  d$y <- ifelse(pos %in% TRUE, 1L, ifelse(!is.na(p) & p == 0, 0L, NA_integer_))
  d <- d[!is.na(d$y) & !is.na(d$art_mgkg_day), ]
  if (nrow(d) < 10 || sum(d$y) < 1) return(NULL)
  d$lpar <- ifelse(!is.na(d$parasitemia_d0) & d$parasitemia_d0 > 0, log10(d$parasitemia_d0), NA)
  d$site <- factor(d$site)
  rows <- list()
  fit <- function(dd, x, terms, label, stratum, unit) {
    dd <- dd[stats::complete.cases(dd[, c("y", x, terms)]), ]
    ev <- sum(dd$y)
    if (ev < 1 || ev == nrow(dd)) return(invisible())
    if ("site" %in% terms) { dd$site <- droplevels(dd$site); if (nlevels(dd$site) < 2) return(invisible()) }
    f <- tryCatch(firth_logistic(stats::reformulate(c(x, terms), "y"), dd, terms = x), error = function(e) NULL)
    if (is.null(f)) return(invisible())
    rows[[length(rows) + 1]] <<- data.frame(stratum = stratum, exposure = unit, model = label, n = nrow(dd), events = ev,
                                            or = exp(f$estimate), lower = exp(f$lower), upper = exp(f$upper), p = f$p,
                                            stringsAsFactors = FALSE)
  }
  du <- "Dose (per 1 mg/kg/day)"
  fit(d, "art_mgkg_day", character(), "Crude", "All sites", du)
  if (nlevels(d$site) > 1) fit(d, "art_mgkg_day", "site", "Adjusted for site", "All sites", du)
  fit(d, "art_mgkg_day", "lpar", "Adjusted for baseline parasitaemia (log10)", "All sites", du)
  if (nlevels(d$site) > 1) fit(d, "art_mgkg_day", c("site", "lpar"), "Adjusted for site and baseline parasitaemia", "All sites", du)
  for (si in levels(d$site)) fit(d[d$site == si, ], "art_mgkg_day", character(), "Crude", si, du)
  if (conc && !is.null(prep$conc)) {
    cc <- prep$conc[prep$conc$d7_conc > 0, ]
    dc <- merge(d, data.frame(id = cc$id, lc = -log2(cc$d7_conc)), by = "id")
    if (nrow(dc) >= 10) {
      cu <- paste0("Day 7 ", s$conc_name, " (per halving)")
      fit(dc, "lc", character(), "Crude", "Sites with concentrations", cu)
      if (length(unique(dc$site)) > 1) fit(dc, "lc", "site", "Adjusted for site", "Sites with concentrations", cu)
      for (si in sort(unique(as.character(dc$site)))) fit(dc[dc$site == si, ], "lc", character(), "Crude", si, cu)
    }
  }
  if (!length(rows)) return(NULL)
  out <- do.call(rbind, rows)
  attr(out, "day") <- day
  out
}

.day3_table <- function(dm, prep) {
  s <- prep$settings; day <- attr(dm, "day")
  d <- data.frame(Exposure = dm$exposure, Stratum = dm$stratum, Model = dm$model,
                  `N (positive)` = paste0(dm$n, " (", dm$events, ")"),
                  `OR (95% CI)` = paste0(.f(dm$or, 2), " (", .f(dm$lower, 2), "–", .f(dm$upper, 2), ")"),
                  p = .fp(dm$p), check.names = FALSE)
  list(id = "t11", title = paste0("Table 11. Day ", day, " slide positivity, dose and day 7 ", s$conc_name, " (", paste(s$conc_drug, collapse = ", "), ")"),
       data = d, plain = TRUE,
       footnote = c(paste0("Firth's penalised logistic regression of a positive slide on day ", day,
                           " (participants with a slide read on that day). Dose: mg/kg/day of the artemisinin component from the protocol weight bands; OR per 1 mg/kg/day. ",
                           "Concentration: OR per halving of the day 7 concentration (concentrations of zero excluded)."),
                    "Profile penalised-likelihood 95% CI and likelihood-ratio p-values."))
}
