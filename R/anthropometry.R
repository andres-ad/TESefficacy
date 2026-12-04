# Weight-for-age z-scores, artemisinin mg/kg dose, plausibility flags.

#' Default plausibility limits
#' @export
default_limits <- function() {
  list(hb_min = 3, hb_max = 25,           # g/dL
       waz_min = -6, waz_max = 5,         # WHO flags
       weight_min_over10 = 15, weight_max_over10 = 150)  # kg, when no z-score
}

#' Baseline variables: WAZ, dose, plausibility flags
#'
#' WAZ uses the WHO Child Growth Standards (< 5 years, `anthro`) and the WHO
#' 2007 reference (5-10 years, `anthroplus`); there is no WAZ reference above
#' 10 years. Weight is flagged when WAZ is outside the WHO limits (<-6 or >5)
#' or, above 10 years, outside a plausible range. Haemoglobin is flagged
#' outside `hb_min`-`hb_max`. Flagged values are set to NA in the `_clean`
#' columns used for tables and dosing.
#' @export
baseline_vars <- function(clin, drugs = default_drugs(), bands = default_dosing_bands(),
                          limits = default_limits()) {
  n <- nrow(clin)
  age_y <- clin$age_years
  age_days <- age_y * 365.25
  sex_code <- ifelse(clin$sex == "M", 1L, ifelse(clin$sex == "F", 2L, NA_integer_))
  waz <- rep(NA_real_, n)
  u5 <- which(!is.na(age_days) & age_days < 1826 & !is.na(sex_code) & !is.na(clin$weight_kg))
  if (length(u5)) {
    z <- anthro::anthro_zscores(sex = sex_code[u5], age = round(age_days[u5]), is_age_in_month = FALSE,
                                weight = clin$weight_kg[u5])
    waz[u5] <- z$zwei
  }
  o5 <- which(!is.na(age_days) & age_days >= 1826 & age_y < 10 & !is.na(sex_code) & !is.na(clin$weight_kg))
  if (length(o5)) {
    z <- anthroplus::anthroplus_zscores(sex = sex_code[o5], age_in_months = age_y[o5] * 12,
                                        weight_in_kg = clin$weight_kg[o5])
    waz[o5] <- z$zwfa
  }
  waz_flag <- !is.na(waz) & (waz < limits$waz_min | waz > limits$waz_max)
  over10 <- !is.na(age_y) & age_y >= 10
  wt_flag_abs <- over10 & !is.na(clin$weight_kg) &
    (clin$weight_kg < limits$weight_min_over10 | clin$weight_kg > limits$weight_max_over10)
  weight_flag <- waz_flag | wt_flag_abs
  hb <- clin$hb_d0
  hb_flag <- !is.na(hb) & (hb < limits$hb_min | hb > limits$hb_max)

  weight_clean <- ifelse(weight_flag, NA, clin$weight_kg)
  waz_clean <- ifelse(waz_flag, NA, waz)

  # artemisinin dose (mg/kg/day) from weight band
  mg_dose <- vapply(seq_len(n), function(i) {
    w <- weight_clean[i]; d <- clin$drug[i]
    if (is.na(w)) return(NA_real_)
    b <- bands[bands$drug == d & w >= bands$min_kg & w < bands$max_kg, , drop = FALSE]
    if (!nrow(b)) return(NA_real_)
    b$mg_per_dose[1]
  }, numeric(1))
  dpd <- drugs$doses_per_day[match(clin$drug, drugs$drug)]
  mgkg <- mg_dose * dpd / weight_clean

  data.frame(id = clin$id, age_years = age_y, sex = clin$sex,
             weight_kg = clin$weight_kg, weight_clean = weight_clean, weight_flag = weight_flag,
             waz = waz, waz_clean = waz_clean, waz_available = !is.na(waz),
             hb_d0 = hb, hb_clean = ifelse(hb_flag, NA, hb), hb_flag = hb_flag,
             parasitemia_d0 = clin$parasitemia_d0,
             art_mg_per_dose = mg_dose, art_mgkg_day = mgkg,
             stringsAsFactors = FALSE)
}

#' Data-check entries for values flagged as implausible
#' @export
outlier_issues <- function(base, limits = default_limits(), lang = "en") {
  out <- .new_issues()
  for (i in which(base$weight_flag)) {
    msg <- if (!is.na(base$waz[i]) && (base$waz[i] < limits$waz_min || base$waz[i] > limits$waz_max)) {
      .msg("outlier_waz", lang, base$weight_kg[i], formatC(base$waz[i], format = "f", digits = 1),
           formatC(base$age_years[i], format = "f", digits = 1), limits$waz_min, limits$waz_max)
    } else {
      .msg("outlier_weight", lang, base$weight_kg[i], formatC(base$age_years[i], format = "f", digits = 1),
           limits$weight_min_over10, limits$weight_max_over10)
    }
    out <- .add_issue(out, "warning", "baseline", NA, base$id[i], "weight_kg", msg)
  }
  for (i in which(base$hb_flag)) {
    out <- .add_issue(out, "warning", "baseline", NA, base$id[i], "hb_d0",
                      .msg("outlier_hb", lang, base$hb_d0[i], limits$hb_min, limits$hb_max))
  }
  out
}

#' Summary of plausibility checks (to help choose thresholds)
#'
#' One row per rule: limits, values checked, values excluded, observed range
#' and 1st-99th percentiles of the observed values.
#' @export
outlier_summary <- function(base, limits = default_limits()) {
  f1 <- function(x) formatC(x, format = "f", digits = 1)
  rng <- function(x) if (all(is.na(x))) NA_character_ else paste0(f1(min(x, na.rm = TRUE)), " to ", f1(max(x, na.rm = TRUE)))
  pct <- function(x) if (sum(!is.na(x)) < 2) NA_character_ else
    paste0(f1(stats::quantile(x, 0.01, na.rm = TRUE)), " to ", f1(stats::quantile(x, 0.99, na.rm = TRUE)))
  o10 <- !is.na(base$age_years) & base$age_years >= 10
  waz <- base$waz; wt10 <- base$weight_kg[o10]; hb <- base$hb_d0
  data.frame(
    variable = c("Weight-for-age z-score (< 10 years)", "Weight, >= 10 years (kg)", "Haemoglobin, day 0 (g/dL)"),
    lower_limit = c(limits$waz_min, limits$weight_min_over10, limits$hb_min),
    upper_limit = c(limits$waz_max, limits$weight_max_over10, limits$hb_max),
    checked = c(sum(!is.na(waz)), sum(!is.na(wt10)), sum(!is.na(hb))),
    excluded_low = c(sum(waz < limits$waz_min, na.rm = TRUE), sum(wt10 < limits$weight_min_over10, na.rm = TRUE),
                     sum(hb < limits$hb_min, na.rm = TRUE)),
    excluded_high = c(sum(waz > limits$waz_max, na.rm = TRUE), sum(wt10 > limits$weight_max_over10, na.rm = TRUE),
                      sum(hb > limits$hb_max, na.rm = TRUE)),
    observed_range = c(rng(waz), rng(wt10), rng(hb)),
    percentiles_1_99 = c(pct(waz), pct(wt10), pct(hb)),
    stringsAsFactors = FALSE)
}

#' Patients with values excluded by the plausibility checks
#' @export
outlier_list <- function(base) {
  b <- base[base$weight_flag | base$hb_flag, c("id", "age_years", "sex", "weight_kg", "waz", "hb_d0", "weight_flag", "hb_flag")]
  b$waz <- round(b$waz, 2)
  b
}

#' Distributions with plausibility limits
#' @export
plot_outliers <- function(base, limits = default_limits(), lang = "en") {
  mk <- function(x, lo, hi, var) if (sum(!is.na(x))) data.frame(value = x[!is.na(x)], variable = var, lo = lo, hi = hi)
  d <- rbind(
    mk(base$waz, limits$waz_min, limits$waz_max, "Weight-for-age z-score (< 10 y)"),
    mk(base$weight_kg[!is.na(base$age_years) & base$age_years >= 10], limits$weight_min_over10, limits$weight_max_over10, "Weight >= 10 y (kg)"),
    mk(base$hb_d0, limits$hb_min, limits$hb_max, "Haemoglobin day 0 (g/dL)"))
  if (is.null(d)) return(NULL)
  d$variable <- tr(d$variable, lang)
  d$flag <- d$value < d$lo | d$value > d$hi
  # extreme values are piled at the edge of the axis (limits +/- 30% of their range)
  pad <- 0.3 * (d$hi - d$lo)
  d$shown <- pmin(pmax(d$value, d$lo - pad), d$hi + pad)
  lims <- unique(d[, c("variable", "lo", "hi")])
  p <- ggplot2::ggplot(d, ggplot2::aes(shown, fill = flag)) +
    ggplot2::geom_histogram(bins = 40, colour = "white", linewidth = 0.2) +
    ggplot2::geom_vline(data = lims, ggplot2::aes(xintercept = lo), linetype = "dashed", colour = "#8C1C1C") +
    ggplot2::geom_vline(data = lims, ggplot2::aes(xintercept = hi), linetype = "dashed", colour = "#8C1C1C") +
    ggplot2::facet_wrap(~ variable, scales = "free", ncol = 3) +
    ggplot2::scale_fill_manual(values = c(`FALSE` = "#555555", `TRUE` = "#8C1C1C"), labels = tr(c("Plausible", "Excluded"), lang), name = NULL) +
    ggplot2::labs(title = "Plausibility checks", x = NULL, y = "Patients",
                  caption = "Dashed lines: limits (Settings). Values far outside the limits are shown at the edge of the axis. Excluded values are set to missing in baseline tables, z-score and dose.") +
    .theme_tes()
  .tr_plot(p, lang)
}
