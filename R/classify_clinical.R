# WHO clinical and parasitological classification (WHO 2009 methods).

#' Visits in long format
#'
#' Scheduled visits without a recorded day take their nominal day when the
#' visit has any result; unscheduled visits without a day are dropped.
#' @export
visits_long <- function(clin) {
  vis <- tes_visits(.visit_ids(clin))
  do.call(rbind, lapply(seq_len(nrow(vis)), function(j) {
    v <- vis$visit[j]
    d <- data.frame(
      id = clin$id, visit = v, scheduled = vis$scheduled[j], nominal = vis$nominal[j],
      day = clin[[paste0("day_", v)]],
      parasitemia = clin[[paste0("parasitemia_", v)]],
      fever = clin[[paste0("fever_", v)]],
      danger = clin[[paste0("danger_", v)]],
      hb = clin[[paste0("hb_", v)]],
      positive = if (!is.null(clin[[paste0("positive_", v)]])) clin[[paste0("positive_", v)]] else
        !is.na(clin[[paste0("parasitemia_", v)]]) & clin[[paste0("parasitemia_", v)]] > 0,
      stringsAsFactors = FALSE
    )
    if (is.null(d$parasitemia)) d$parasitemia <- NA_real_
    if (is.null(d$positive)) d$positive <- FALSE
    d$positive[is.na(d$positive)] <- FALSE
    has <- !is.na(d$parasitemia) | !is.na(d$fever) | d$positive
    if (vis$scheduled[j]) d$day[is.na(d$day) & has] <- vis$nominal[j]
    d$event_day <- if (vis$scheduled[j]) vis$nominal[j] else d$day
    d[!is.na(d$day) & (!is.na(d$parasitemia) | !is.na(d$fever) | d$positive), , drop = FALSE]
  }))
}

#' Classify patients according to WHO criteria
#'
#' Exclusions: a failure (ETF, LCF, LPF) observed before the exclusion stands;
#' otherwise the exclusion code is the outcome. With `exclusion_day`, a failure
#' counts when it occurred on or before that day (WTH, LFU) or before it (VIO,
#' SPP: a violation or another species on the day of the recurrence excludes the
#' patient). Without `exclusion_day`, failures of WTH and LFU patients stand (the
#' observations precede the withdrawal or loss), while VIO and SPP keep the
#' exclusion and are flagged for review (`excl_note`). Otherwise: ETF (days 1-3), then the
#' earliest late failure (LCF: parasitaemia with fever or danger signs from
#' day 4; LPF: parasitaemia without fever from day 7), then ACPR (negative
#' slide on the last scheduled day), otherwise LFU. Failure days of scheduled
#' visits are their nominal day; unscheduled visits use the recorded day.
#'
#' @param clin validated clinical data (internal keys)
#' @param drugs drug table
#' @return one row per patient with `who_class`, `failure_day`, `time`, ...
#' @export
classify_who <- function(clin, drugs = default_drugs()) {
  vl <- visits_long(clin)
  end_day <- drugs$follow_up_days[match(clin$drug, drugs$drug)]
  out <- lapply(seq_len(nrow(clin)), function(i) {
    id <- clin$id[i]; ed <- end_day[i]
    v <- vl[vl$id == id, , drop = FALSE]
    getp <- function(vis) { x <- v$parasitemia[v$visit == vis]; if (length(x)) x[1] else NA_real_ }
    getf <- function(vis) { x <- v$fever[v$visit == vis]; length(x) > 0 && isTRUE(x[1] == 1) }
    getd <- function(vis) { x <- v$danger[v$visit == vis]; length(x) > 0 && isTRUE(x[1] == 1) }
    pos <- function(x) !is.na(x) & x > 0
    ispos <- function(vis) { x <- v$positive[v$visit == vis]; length(x) > 0 && isTRUE(x[1]) }
    p0 <- getp("d0"); p2 <- getp("d2"); p3 <- getp("d3")
    last_visit <- if (nrow(v)) max(v$day, na.rm = TRUE) else 0
    if (!is.finite(last_visit)) last_visit <- 0
    excl <- clin$exclusion_code[i]
    xday <- if (!is.null(clin$exclusion_day)) suppressWarnings(as.numeric(clin$exclusion_day[i])) else NA_real_

    res <- list(who_class = NA_character_, failure_day = NA_real_, etf_reason = NA_character_)
    if (is.na(ed)) {
      res$who_class <- "Unclassified"
    } else {
      # ETF
      etf_days <- c()
      reasons <- c()
      if (pos(p2) && !is.na(p0) && p2 > p0) { etf_days <- c(etf_days, 2); reasons <- c(reasons, "D2 > D0") }
      if (ispos("d3") && getf("d3")) { etf_days <- c(etf_days, 3); reasons <- c(reasons, "D3 parasitaemia with fever") }
      if (pos(p3) && !is.na(p0) && p3 >= 0.25 * p0) { etf_days <- c(etf_days, 3); reasons <- c(reasons, "D3 >= 25% of D0") }
      for (vv in c("d1", "d2", "d3")) {
        if (ispos(vv) && getd(vv)) {
          etf_days <- c(etf_days, as.numeric(sub("d", "", vv))); reasons <- c(reasons, "Danger signs D1-D3")
        }
      }
      if (length(etf_days)) {
        res$who_class <- "ETF"; res$failure_day <- min(etf_days)
        res$etf_reason <- paste(unique(reasons), collapse = "; ")
      } else {
        late <- v[!is.na(v$event_day) & v$event_day <= ed & v$positive, , drop = FALSE]
        if (nrow(late)) {
          febrile <- (late$fever %in% 1) | (late$danger %in% 1)
          lcf_days <- late$event_day[febrile & late$event_day >= 4]
          lpf_days <- late$event_day[!febrile & late$event_day >= 7]
          d_lcf <- if (length(lcf_days)) min(lcf_days) else Inf
          d_lpf <- if (length(lpf_days)) min(lpf_days) else Inf
          if (is.finite(d_lcf) && d_lcf <= d_lpf) {
            res$who_class <- "LCF"; res$failure_day <- d_lcf
          } else if (is.finite(d_lpf)) {
            res$who_class <- "LPF"; res$failure_day <- d_lpf
          }
        }
        if (is.na(res$who_class)) {
          end_visit <- paste0("d", ed)
          pend <- if (length(end_visit)) getp(end_visit) else NA
          res$who_class <- if (!is.na(pend) && pend == 0) "ACPR" else "LFU"
        }
      }
    }
    # exclusions: a failure observed before the exclusion stands
    note <- NA_character_
    if (!is.na(excl)) {
      fail <- res$who_class %in% c("ETF", "LCF", "LPF")
      keep <- fail && if (!is.na(xday)) {
        if (excl %in% c("VIO", "SPP")) res$failure_day < xday else res$failure_day <= xday
      } else excl %in% c("WTH", "LFU")
      if (keep) {
        note <- "failure_before_exclusion"
      } else {
        if (fail && is.na(xday)) note <- "review_failure_no_exclusion_day"
        res <- list(who_class = excl, failure_day = NA_real_, etf_reason = NA_character_)
      }
    }
    # Censoring (WHO 2009, appendix 9): lost to follow-up, withdrawal and protocol
    # violation on the last scheduled visit attended (on or before the exclusion
    # day if given); other species on the day of infection (exclusion day,
    # otherwise the last visit with data)
    sched <- v$event_day[v$scheduled & !is.na(v$event_day)]
    if (!is.na(xday)) sched <- sched[sched <= xday]
    if (!is.na(ed)) sched <- sched[sched <= ed]
    last_sched <- if (length(sched)) max(sched) else 0
    time <- switch(res$who_class,
                   ETF = , LCF = , LPF = res$failure_day,
                   ACPR = ed,
                   SPP = if (!is.na(xday)) xday else last_visit,
                   last_sched)
    data.frame(id = id, end_day = ed, who_class = res$who_class,
               failure_day = res$failure_day, last_visit_day = last_visit, last_scheduled_day = last_sched,
               time = time, etf_reason = res$etf_reason, exclusion_code = excl, excl_note = note,
               p0 = p0, p2 = p2, p3 = p3, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out)
  out <- cbind(clin[, c("id", "site", "drug")], out[, -1])
  out$arm <- paste(out$site, out$drug, sep = " - ")
  out$who_class2 <- dplyr::case_when(
    out$who_class == "ACPR" ~ "ACPR",
    out$who_class == "ETF" ~ "ETF",
    out$who_class %in% c("LCF", "LPF") ~ "LTF",
    TRUE ~ "Censored")
  out
}
