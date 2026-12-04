# Day 7 partner-drug concentration sub-analysis (default: lumefantrine in AL arms).

#' Concentration analysis data
#' @export
conc_data <- function(prep) {
  if (is.null(prep$conc) || !nrow(prep$conc)) return(NULL)
  s <- prep$settings; w <- prep$who
  d <- merge(prep$conc, w[, c("id", "site", "drug", "arm", "who_class")], by = "id")
  d <- d[d$drug %in% s$conc_drug & d$who_class %in% c("ACPR", "ETF", "LCF", "LPF"), ]
  if (!nrow(d)) return(NULL)
  if (!is.na(s$conc_lloq)) d$d7_conc[d$blq] <- s$conc_lloq / 2
  b <- prep$base
  d <- merge(d, b[, c("id", "age_years", "sex", "waz_clean", "art_mgkg_day")], by = "id", all.x = TRUE)
  d$outcome <- factor(ifelse(d$who_class == "ACPR", "ACPR", "Treatment failure"),
                      levels = c("ACPR", "Treatment failure"))
  calls <- .primary_calls(prep)
  cl <- if (length(calls)) unname(calls[d$id]) else rep(NA_character_, nrow(d))
  d$outcome_geno <- factor(dplyr::case_when(
    d$who_class == "ACPR" ~ "ACPR",
    d$who_class == "ETF" ~ "ETF",
    cl %in% "R" ~ "Recrudescence", cl %in% "NI" ~ "New infection", TRUE ~ "Indeterminate"),
    levels = c("ACPR", "ETF", "Recrudescence", "New infection", "Indeterminate"))
  d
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
                      if (n_zero) paste0(" (", n_zero, " excluded for a concentration of zero; set the LLOQ to impute values below it)") else "",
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
  out[intersect(c("t10a", "t10b", "t10c", "t10d", "t10e", "t10f"), names(out))]
}

#' Failure as a function of day 7 concentration: crude and adjusted models
#'
#' Firth's penalised logistic regression (suited to few events) of three
#' outcomes against log2 concentration: uncorrected failure (ETF, LCF, LPF),
#' PCR-corrected failure (ETF, failures before the early day, recrudescences;
#' new infections and indeterminate excluded) and new infection (vs ACPR).
#' Adjusted models add site (or arm) and the covariates of the concentration
#' settings (dose, WAZ, age, sex). Odds ratios are per halving of the
#' concentration. Crude and adjusted models use the same participants.
#' @return data frame, one row per outcome and model
#' @export
conc_failure_models <- function(prep, d = conc_data(prep)) {
  if (is.null(d)) return(NULL)
  s <- prep$settings
  d <- d[d$d7_conc > 0, ]
  if (nrow(d) < 10) return(NULL)
  d$lc <- -log2(d$d7_conc)           # coefficient = log OR per halving
  calls <- .primary_calls(prep)
  cl <- if (length(calls)) unname(calls[d$id]) else rep(NA_character_, nrow(d))
  late <- d$who_class %in% c("LCF", "LPF") & !is.na(cl) & TRUE
  early <- d$who_class %in% c("LCF", "LPF") & d$id %in% prep$who$id[prep$who$failure_day < s$early_day]
  d$y_unc <- as.integer(d$who_class != "ACPR")
  d$y_cor <- ifelse(d$who_class == "ACPR", 0L,
                    ifelse(d$who_class == "ETF" | early | (cl %in% "R"), 1L, NA_integer_))
  d$y_new <- ifelse(d$who_class == "ACPR", 0L, ifelse(!early & cl %in% "NI", 1L, NA_integer_))
  multi_drug <- length(unique(d$drug)) > 1
  d$grp <- if (multi_drug) d$arm else d$site
  covs_all <- c(dose = "art_mgkg_day", waz = "waz_clean", age = "age_years", sex = "sex")
  covs <- unname(covs_all[intersect(s$conc_covariates, names(covs_all))])
  covs <- covs[vapply(covs, function(v) sum(!is.na(d[[v]])) >= 5 && length(unique(stats::na.omit(d[[v]]))) > 1, logical(1))]
  outcomes <- c(y_unc = "Uncorrected failure (ETF, LCF, LPF)",
                y_cor = "PCR-corrected failure (ETF, recrudescence)",
                y_new = "New infection")
  if (!length(prep$methods)) outcomes <- outcomes["y_unc"]
  rows <- list()
  for (o in names(outcomes)) {
    adj <- c(if (length(unique(d$grp[!is.na(d[[o]])])) > 1) "grp", covs)
    dd <- d[!is.na(d[[o]]), ]
    dd <- dd[stats::complete.cases(dd[, c("lc", adj), drop = FALSE]), ]
    ev <- sum(dd[[o]]); if (ev < 2 || ev == nrow(dd)) next
    fit1 <- function(terms) tryCatch(firth_logistic(stats::reformulate(terms, o), dd, terms = "lc"),
                                     error = function(e) NULL)
    cr <- fit1("lc"); ad <- if (length(adj)) fit1(c("lc", adj)) else NULL
    k_adj <- if (!is.null(ad)) attr(ad, "k") else 1
    for (m in list(list("Crude", cr, 1), list("Adjusted", ad, k_adj))) {
      if (is.null(m[[2]])) next
      rows[[length(rows) + 1]] <- data.frame(
        outcome = outcomes[[o]], model = m[[1]], n = nrow(dd), events = ev,
        epv = ev / m[[3]], or = exp(m[[2]]$estimate), lower = exp(m[[2]]$lower), upper = exp(m[[2]]$upper),
        p = m[[2]]$p, adjusted_for = if (m[[1]] == "Adjusted") paste(c(if ("grp" %in% adj) (if (multi_drug) "arm" else "site"),
                                                                      names(covs_all)[match(covs, covs_all)]), collapse = ", ") else "",
        stringsAsFactors = FALSE)
    }
  }
  if (!length(rows)) return(NULL)
  do.call(rbind, rows)
}

.conc_failure_table <- function(fm, prep) {
  s <- prep$settings
  d <- data.frame(Outcome = fm$outcome, Model = fm$model, `N (events)` = paste0(fm$n, " (", fm$events, ")"),
                  `OR per halving (95% CI)` = paste0(.f(fm$or, 2), " (", .f(fm$lower, 2), "\u2013", .f(fm$upper, 2), ")"),
                  p = .fp(fm$p), `Events per variable` = .f(fm$epv, 1), `Adjusted for` = fm$adjusted_for,
                  check.names = FALSE)
  lab <- method_labels(prep)[[s$primary_method]]
  list(id = "t10f", title = paste0("Table 10f. Treatment failure and day 7 ", s$conc_name, ": crude and adjusted models"),
       data = d, plain = TRUE,
       footnote = c(paste0("Firth's penalised logistic regression; odds ratio per halving of the day 7 ", s$conc_name,
                           " concentration (OR > 1: lower exposure, higher odds of the outcome); profile penalised-likelihood 95% CI and likelihood-ratio p-values. ",
                           "Each outcome is compared with ACPR; crude and adjusted models use the same participants."),
                    paste0("PCR-corrected failure and new infection classified with ", lab,
                           if (s$primary_method %in% c("malrebay", "aster")) paste0(" (P(R) >= ", s$prob_threshold, ")") else "",
                           "; indeterminate recurrences are excluded."),
                    "Dose, nutritional status and age influence exposure: adjusting for them estimates the association of concentration with failure independent of these factors, not its total effect.",
                    if (any(fm$model == "Adjusted" & fm$epv < 5)) "Fewer than 5 events per variable in some adjusted models: interpret with caution." else NULL))
}

#' Forest plot of crude and adjusted odds ratios (failure vs concentration)
#' @export
plot_conc_failure <- function(res) {
  fm <- conc_failure_models(res)
  if (is.null(fm)) return(NULL)
  lang <- res$settings$output_lang
  fm$outcome <- factor(tr(fm$outcome, lang), levels = rev(unique(tr(fm$outcome, lang))))
  fm$model <- factor(tr(fm$model, lang), levels = tr(c("Adjusted", "Crude"), lang))
  fm$upper_plot <- pmin(fm$upper, 1e3)
  p <- ggplot2::ggplot(fm, ggplot2::aes(or, outcome, colour = model)) +
    ggplot2::geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
    ggplot2::geom_pointrange(ggplot2::aes(xmin = lower, xmax = upper_plot), position = ggplot2::position_dodge(width = 0.5)) +
    ggplot2::scale_x_log10() +
    ggplot2::scale_colour_manual(values = stats::setNames(c("#777777", "#1a1a1a"), tr(c("Crude", "Adjusted"), lang)),
                                 breaks = tr(c("Crude", "Adjusted"), lang)) +
    ggplot2::labs(title = paste0("Treatment failure and day 7 ", tr(res$settings$conc_name, lang)),
                  x = "Odds ratio per halving of concentration (95% CI, log scale)", y = NULL, colour = NULL,
                  caption = "Firth's penalised logistic regression.\nAdjusted: site and the covariates selected in Settings.") +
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
    "Concentrations of zero are excluded (set the LLOQ to impute values below it).")
  list(id = "t10e", title = paste0("Table 10e. Determinants of day 7 ", s$conc_name, ": multivariable regression"),
       data = do.call(rbind, rows), footnote = fn, plain = TRUE)
}

#' Day 7 concentration by outcome
#' @export
plot_concentration <- function(res, by = c("outcome", "outcome_geno", "site")) {
  by <- match.arg(by)
  d <- conc_data(res)
  if (is.null(d)) return(NULL)
  s <- res$settings
  s$conc_name <- tr(s$conc_name, s$output_lang)
  if (by == "site") d <- d[d$outcome == "ACPR", ]
  lv <- if (is.factor(d[[by]])) levels(droplevels(d[[by]])) else sort(unique(d[[by]]))
  d$group <- factor(tr(as.character(d[[by]]), s$output_lang), levels = unique(tr(lv, s$output_lang)))
  p <- ggplot2::ggplot(d, ggplot2::aes(group, d7_conc))
  if (!is.na(s$conc_threshold)) p <- p + ggplot2::geom_hline(yintercept = s$conc_threshold, linetype = "dashed", colour = "#8C1C1C")
  p <- p + ggplot2::geom_boxplot(outlier.shape = NA, width = 0.45) +
    ggplot2::geom_jitter(width = 0.1, alpha = 0.5, size = 1.4) +
    ggplot2::labs(title = switch(by, outcome = paste("Day 7", s$conc_name, "by outcome"),
                                 outcome_geno = paste("Day 7", s$conc_name, "by genotyped outcome"),
                                 site = paste("Day 7", s$conc_name, "among ACPR, by site")),
                  x = NULL, y = paste0(.conc_label(s), " (", s$conc_unit, ")"),
                  caption = paste0("Arms: ", paste(s$conc_drug, collapse = ", "), ".",
                                   if (!is.na(s$conc_threshold)) paste0(" Dashed line: ", s$conc_threshold, " ", s$conc_unit, ".") else "")) +
    .theme_tes()
  .tr_plot(p, s$output_lang)
}
