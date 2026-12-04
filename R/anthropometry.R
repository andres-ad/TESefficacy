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
