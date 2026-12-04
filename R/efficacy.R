# Per-protocol and Kaplan-Meier efficacy, deterministic and probabilistic.

#' Kaplan-Meier estimate at a time point
#'
#' Same estimator and log-log confidence interval as
#' `survival::survfit(conf.type = "log-log")`. With no events the estimate is
#' 1 and the lower bound is the exact (Clopper-Pearson) one-sided 97.5% bound
#' for the number at risk at `t_end`.
#' @return named numeric: surv, lower, upper, se (of S), n_risk, n_event
#' @export
km_at <- function(time, event, t_end, conf = 0.95) {
  ok <- !is.na(time) & !is.na(event)
  time <- time[ok]; event <- event[ok]
  z <- stats::qnorm(1 - (1 - conf) / 2)
  et <- sort(unique(time[event == 1 & time <= t_end]))
  n_risk_end <- sum(time >= t_end)
  if (!length(et)) {
    lo <- if (n_risk_end > 0) (0.025)^(1 / n_risk_end) else NA_real_
    return(c(surv = 1, lower = lo, upper = 1, se = 0, n_risk = n_risk_end, n_event = 0))
  }
  n <- vapply(et, function(t) sum(time >= t), numeric(1))
  d <- vapply(et, function(t) sum(time == t & event == 1), numeric(1))
  S <- prod(1 - d / n)
  sum_gw <- sum(ifelse(n > d, d / (n * (n - d)), NA))
  se_H <- sqrt(sum_gw)                 # SE of cumulative hazard (-log S)
  if (S > 0 && S < 1 && is.finite(se_H)) {
    lo <- exp(-exp(log(-log(S)) + z * se_H / abs(log(S))))
    hi <- exp(-exp(log(-log(S)) - z * se_H / abs(log(S))))
  } else { lo <- NA_real_; hi <- NA_real_ }
  c(surv = S, lower = lo, upper = hi, se = S * se_H, n_risk = n_risk_end, n_event = sum(d))
}

#' Clopper-Pearson interval
#' @export
cp_interval <- function(x, n, conf = 0.95) {
  a <- (1 - conf) / 2
  c(est = if (n > 0) x / n else NA_real_,
    lower = if (n == 0) NA_real_ else if (x == 0) 0 else stats::qbeta(a, x, n - x + 1),
    upper = if (n == 0) NA_real_ else if (x == n) 1 else stats::qbeta(1 - a, x + 1, n - x))
}

# Patient-level analysis status for one classification vector.
# r: recrudescence indicator (1/0/NA) named by patient id, for late failures.
# corrected: use r; otherwise every LCF/LPF is a failure.
# outcome: "any" (ETF, LCF, LPF) or "clinical" (ETF, LCF; LPF is not a failure).
.patient_status <- function(who, r = NULL, corrected = TRUE, outcome = "any",
                            early_day = 7, ind = "exclude") {
  cls <- who$who_class
  late <- cls %in% c("LCF", "LPF") & who$failure_day >= early_day
  rr <- rep(NA_real_, nrow(who))
  if (!is.null(r)) rr <- unname(r[who$id])
  status <- dplyr::case_when(
    cls == "ACPR" ~ "success",
    cls == "ETF" ~ "failure",
    cls == "LPF" & outcome == "clinical" ~ "other_failure",
    cls %in% c("LCF", "LPF") & (!corrected | !late) ~ "failure",
    cls %in% c("LCF", "LPF") & late & rr %in% 1 ~ "failure",
    cls %in% c("LCF", "LPF") & late & rr %in% 0 ~ "new_infection",
    cls %in% c("LCF", "LPF") & late ~ "indeterminate",
    TRUE ~ "censored")
  # PP: success / failure; others excluded
  pp_in <- status %in% c("success", "failure")
  # KM: failures are events; everything else censored at its time;
  # indeterminate excluded or censored at failure day
  km_in <- !(status == "indeterminate" & ind == "exclude")
  data.frame(id = who$id, status = status, pp_in = pp_in,
             pp_success = status == "success",
             km_in = km_in, km_time = who$time, km_event = as.integer(status == "failure"),
             stringsAsFactors = FALSE)
}

.summ_det <- function(st, end_day) {
  x <- sum(st$pp_in & st$pp_success); n <- sum(st$pp_in)
  pp <- cp_interval(x, n)
  k <- st[st$km_in, ]
  km <- km_at(k$km_time, k$km_event, end_day)
  list(pp = c(n = n, success = x, failures = n - x, excluded = nrow(st) - n,
              est = pp[["est"]], lower = pp[["lower"]], upper = pp[["upper"]]),
       km = c(n = nrow(k), acpr = sum(k$status == "success"), failures = sum(k$km_event),
              censored = sum(k$km_event == 0 & k$status != "success"),
              cens_new = sum(k$status == "new_infection"),
              cens_lpf = sum(k$status == "other_failure"),
              cens_ind = sum(k$status == "indeterminate"),
              cens_other = sum(k$status == "censored"),
              est = km[["surv"]], lower = km[["lower"]], upper = km[["upper"]],
              se = km[["se"]], n_risk = km[["n_risk"]]))
}

#' A recurrence classification "method"
#'
#' @param name short name; @param label display label
#' @param p named vector of recrudescence probabilities (1/0 for
#'   deterministic calls; NA for indeterminate), names = patient ids
#' @param draws optional matrix (patients x draws) of per-iteration
#'   probabilities (e.g. MalReBay); used instead of independent Bernoulli draws
#' @export
tes_method <- function(name, label, p, draws = NULL) {
  det <- all(is.na(p) | p %in% c(0, 1)) && is.null(draws)
  structure(list(name = name, label = label, p = p, draws = draws,
                 type = if (det) "deterministic" else "probabilistic"), class = "tes_method")
}

# Monte Carlo propagation for probabilistic classifications:
# for each draw, sample recrudescence indicators, compute PP and KM, then
# sample once from the sampling distribution of each estimate (Jeffreys beta
# with an effective sample size for KM). Point estimate = mean over draws;
# interval = 2.5% and 97.5% quantiles of the pooled samples.
.summ_prob <- function(who_arm, method, end_day, outcome, early_day, ind, n_draws, seed) {
  set.seed(seed)
  ids <- who_arm$id
  p <- method$p
  use_draws <- !is.null(method$draws) && any(rownames(method$draws) %in% ids)
  pp_est <- km_est <- pp_smp <- km_smp <- fails_pp <- fails_km <- numeric(n_draws)
  n_pp <- n_km <- numeric(n_draws)
  cens <- matrix(0, n_draws, 4, dimnames = list(NULL, c("cens_new", "cens_lpf", "cens_ind", "cens_other")))
  ltf_ids <- intersect(names(p), ids)
  for (d in seq_len(n_draws)) {
    pr <- p[ltf_ids]
    if (use_draws) {
      have <- ltf_ids[ltf_ids %in% rownames(method$draws)]
      col <- ((d - 1) %% ncol(method$draws)) + 1
      pr[have] <- method$draws[have, col]
    }
    r <- ifelse(is.na(pr), NA, as.numeric(stats::runif(length(pr)) < pr))
    names(r) <- ltf_ids
    st <- .patient_status(who_arm, r, TRUE, outcome, early_day, ind)
    s <- .summ_det(st, end_day)
    x <- s$pp[["success"]]; n <- s$pp[["n"]]
    pp_est[d] <- x / n; n_pp[d] <- n; fails_pp[d] <- s$pp[["failures"]]
    pp_smp[d] <- stats::rbeta(1, x + 0.5, n - x + 0.5)
    S <- s$km[["est"]]; se <- s$km[["se"]]
    neff <- if (S > 0 && S < 1 && se > 0) S * (1 - S) / se^2 else s$km[["n_risk"]]
    km_est[d] <- S; n_km[d] <- s$km[["n"]]; fails_km[d] <- s$km[["failures"]]
    cens[d, ] <- s$km[colnames(cens)]
    km_smp[d] <- stats::rbeta(1, S * neff + 0.5, (1 - S) * neff + 0.5)
  }
  st0 <- .patient_status(who_arm, NULL, TRUE, outcome, early_day, ind)
  list(pp = c(n = mean(n_pp), success = sum(st0$status == "success"), failures = mean(fails_pp),
              excluded = nrow(who_arm) - mean(n_pp),
              est = mean(pp_est), lower = unname(stats::quantile(pp_smp, 0.025)),
              upper = unname(stats::quantile(pp_smp, 0.975))),
       km = c(n = mean(n_km), acpr = sum(st0$status == "success"), failures = mean(fails_km),
              censored = mean(n_km) - sum(st0$status == "success") - mean(fails_km),
              colMeans(cens),
              est = mean(km_est), lower = unname(stats::quantile(km_smp, 0.025)),
              upper = unname(stats::quantile(km_smp, 0.975)), se = stats::sd(km_est),
              n_risk = NA))
}

#' Efficacy by arm for all methods
#'
#' @param who output of [classify_who()]
#' @param methods list of [tes_method()] objects (corrected analyses)
#' @param outcome "any" (primary: ETF, LCF, LPF) or "clinical" (secondary:
#'   ETF and LCF only; LPF excluded from PP and censored at failure day in KM)
#' @param early_day late failures before this day count as failures without genotyping
#' @param ind indeterminate recurrences in KM: "exclude" or "censor"
#' @param n_draws number of Monte Carlo draws for probabilistic methods
#' @return long data frame: arm, site, drug, analysis (PP/KM), method, ...
#' @export
efficacy_table <- function(who, methods = list(), outcome = c("any", "clinical"), early_day = 7,
                           ind = c("exclude", "censor"), n_draws = 1000, seed = 2024) {
  outcome <- match.arg(outcome); ind <- match.arg(ind)
  arms <- unique(who[, c("arm", "site", "drug", "end_day")])
  rows <- list()
  for (a in seq_len(nrow(arms))) {
    wa <- who[who$arm == arms$arm[a], , drop = FALSE]
    ed <- arms$end_day[a]
    add <- function(res, method, label, type) {
      for (an in c("pp", "km")) {
        v <- res[[an]]
        rows[[length(rows) + 1]] <<- data.frame(
          arm = arms$arm[a], site = arms$site[a], drug = arms$drug[a], end_day = ed,
          outcome = outcome, analysis = toupper(an), method = method, method_label = label, type = type,
          n = v[["n"]], acpr = if (an == "pp") v[["success"]] else v[["acpr"]],
          failures = v[["failures"]],
          excluded_or_censored = if (an == "pp") v[["excluded"]] else v[["censored"]],
          cens_new = if (an == "km") v[["cens_new"]] else NA, cens_lpf = if (an == "km") v[["cens_lpf"]] else NA,
          cens_ind = if (an == "km") v[["cens_ind"]] else NA, cens_other = if (an == "km") v[["cens_other"]] else NA,
          est = v[["est"]], lower = v[["lower"]], upper = v[["upper"]], stringsAsFactors = FALSE)
      }
    }
    st <- .patient_status(wa, NULL, corrected = FALSE, outcome, early_day, ind)
    add(.summ_det(st, ed), "uncorrected", "Uncorrected", "deterministic")
    for (m in methods) {
      if (m$type == "deterministic") {
        st <- .patient_status(wa, m$p, TRUE, outcome, early_day, ind)
        add(.summ_det(st, ed), m$name, m$label, "deterministic")
      } else {
        add(.summ_prob(wa, m, ed, outcome, early_day, ind, n_draws, seed + a), m$name, m$label, "probabilistic")
      }
    }
  }
  do.call(rbind, rows)
}
