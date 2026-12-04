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
  d$outcome <- factor(ifelse(d$who_class == "ACPR", "ACPR", "Treatment failure"),
                      levels = c("ACPR", "Treatment failure"))
  calls <- .primary_calls(prep)
  cl <- calls[d$id]
  d$outcome_geno <- factor(dplyr::case_when(
    d$who_class == "ACPR" ~ "ACPR",
    d$who_class == "ETF" ~ "ETF",
    cl %in% "R" ~ "Recrudescence", cl %in% "NI" ~ "New infection", TRUE ~ "Indeterminate"),
    levels = c("ACPR", "ETF", "Recrudescence", "New infection", "Indeterminate"))
  d
}

.fp <- function(p) ifelse(is.na(p), "–", ifelse(p < 0.001, "< 0.001", formatC(p, format = "f", digits = 3)))

.conc_label <- function(s) {
  nm <- s$conc_name; paste0(toupper(substr(nm, 1, 1)), substr(nm, 2, nchar(nm)))
}

#' Concentration tables (by outcome, threshold, logistic regression, ACPR by site)
#' @export
concentration_tables <- function(prep) {
  d <- conc_data(prep)
  if (is.null(d)) return(list())
  s <- prep$settings; thr <- s$conc_threshold; u <- s$conc_unit; nm <- s$conc_name
  arms_txt <- paste(s$conc_drug, collapse = ", ")
  med_iqr <- function(x) c(.f(stats::median(x), 3),
                           paste0(.f(stats::quantile(x, .25), 3), "–", .f(stats::quantile(x, .75), 3)))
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
                 `% failure` = if (nrow(x)) paste0(.f(100 * mean(x$outcome != "ACPR"), 1), "%") else "–",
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
               `95% CI` = paste0(.f(exp(ci[2, 1]), 2), "–", .f(exp(ci[2, 2]), 2)), p = .fp(co[2, 4]),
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
  out[intersect(c("t10a", "t10b", "t10c", "t10d"), names(out))]
}

#' Day 7 concentration by outcome
#' @export
plot_concentration <- function(res, by = c("outcome", "outcome_geno", "site")) {
  by <- match.arg(by)
  d <- conc_data(res)
  if (is.null(d)) return(NULL)
  s <- res$settings
  if (by == "site") d <- d[d$outcome == "ACPR", ]
  d$group <- d[[by]]
  p <- ggplot2::ggplot(d, ggplot2::aes(group, d7_conc))
  if (!is.na(s$conc_threshold)) p <- p + ggplot2::geom_hline(yintercept = s$conc_threshold, linetype = "dashed", colour = "#8C1C1C")
  p + ggplot2::geom_boxplot(outlier.shape = NA, width = 0.45) +
    ggplot2::geom_jitter(width = 0.1, alpha = 0.5, size = 1.4) +
    ggplot2::labs(title = switch(by, outcome = paste("Day 7", s$conc_name, "by outcome"),
                                 outcome_geno = paste("Day 7", s$conc_name, "by genotyped outcome"),
                                 site = paste("Day 7", s$conc_name, "among ACPR, by site")),
                  x = NULL, y = paste0(.conc_label(s), " (", s$conc_unit, ")"),
                  caption = paste0("Arms: ", paste(s$conc_drug, collapse = ", "), ".",
                                   if (!is.na(s$conc_threshold)) paste0(" Dashed line: ", s$conc_threshold, " ", s$conc_unit, ".") else "")) +
    .theme_tes()
}
