# Wrapper around MalReBay (Bayesian classification, SwissTPH).

#' Is MalReBay available (package installed and CmdStan found)?
#' @export
malrebay_available <- function() {
  ok <- requireNamespace("MalReBay", quietly = TRUE) && requireNamespace("cmdstanr", quietly = TRUE)
  if (!ok) return(FALSE)
  isTRUE(tryCatch(nchar(cmdstanr::cmdstan_path()) > 0, error = function(e) FALSE))
}

# Wide table in the MalReBay template (PatientID, Day, Site, <marker>_<n>)
.malrebay_wide <- function(samples, alleles, site_of, markers) {
  if (!nrow(samples)) return(NULL)
  mk <- intersect(markers$marker, unique(alleles$marker))
  maxn <- sapply(mk, function(m) {
    x <- alleles[alleles$marker == m, ]
    if (!nrow(x)) 0 else max(table(paste(x$id, x$day)))
  })
  # categorical alleles (e.g. amplicon sequences) get short identifiers per marker: <marker>-1, <marker>-2, ...
  is_exact <- sapply(mk, function(m) markers$binning_method[match(m, markers$marker)] == "exact", simplify = FALSE)
  ids <- sapply(mk, function(m) { u <- sort(unique(alleles$allele[alleles$marker == m])); stats::setNames(paste0(m, "-", seq_along(u)), u) },
                simplify = FALSE)
  rows <- lapply(seq_len(nrow(samples)), function(i) {
    a <- alleles[alleles$id == samples$id[i] & alleles$day == samples$day[i], ]
    r <- list(PatientID = samples$id[i], Day = samples$day[i], Site = site_of[[samples$id[i]]])
    for (m in mk) {
      ex <- is_exact[[m]]
      v <- if (ex) sort(ids[[m]][a$allele[a$marker == m]]) else sort(a$size[a$marker == m])
      for (q in seq_len(maxn[[m]])) r[[paste0(m, if (ex) "_allele_" else "_", q)]] <- if (q <= length(v)) unname(v[q]) else NA
    }
    as.data.frame(r, check.names = FALSE, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

#' Run MalReBay on the recurrence pairs
#'
#' @param pairs output of [recurrence_pairs()]
#' @param geno output of [read_genotypes()]
#' @param who output of [classify_who()] (for sites of non-recurrent day 0 samples)
#' @param group allele frequencies estimated per "site", per "arm" (e.g. arms run in different years) or "pooled"
#' @param mcmc list(n_chains, iter, burn_in_frac, random_seed, adapt_delta)
#' @param max_draws maximum number of posterior draws kept per patient
#' @return list(prob = data.frame(id, p_rec), draws = matrix (patients x draws),
#'   convergence, comparison, log)
#' @export
run_malrebay <- function(pairs, geno, who, markers = geno$markers, group = c("site", "arm", "pooled"),
                         mcmc = list(n_chains = 3, iter = 1000, burn_in_frac = 0.25,
                                     random_seed = 42, adapt_delta = 0.85),
                         max_draws = 1000, verbose = FALSE) {
  group <- match.arg(group)
  if (!malrebay_available()) stop("MalReBay or CmdStan is not available.")
  pp <- pairs[pairs$status == "paired", , drop = FALSE]
  if (!nrow(pp)) stop("No paired recurrences to classify.")
  smp <- geno$samples; al <- geno$alleles
  site_of <- setNames(switch(group, site = who$site, arm = who$arm, pooled = rep("All", nrow(who))), who$id)
  # recurrent patients: day 0 + recurrence sample used in the pair
  rec_smp <- do.call(rbind, lapply(seq_len(nrow(pp)), function(i)
    smp[smp$id == pp$id[i] & smp$day %in% c(0, pp$rec_day[i]), ]))
  # additional day 0 samples: genotyped patients that are not paired recurrences
  add_smp <- smp[smp$day == 0 & !smp$id %in% pp$id & smp$n_alleles > 0 & smp$id %in% who$id, , drop = FALSE]

  dir <- tempfile("malrebay_"); dir.create(dir)
  f_main <- file.path(dir, "recurrences.xlsx"); f_add <- file.path(dir, "additional.xlsx")
  f_mk <- file.path(dir, "markers.xlsx")
  w <- .malrebay_wide(rec_smp, al, site_of, markers)
  w$Day <- ifelse(w$Day == 0, 0, 1)
  openxlsx::write.xlsx(w, f_main)
  add_path <- NULL
  if (nrow(add_smp)) {
    wa <- .malrebay_wide(add_smp, al, site_of, markers)
    wa <- wa[, intersect(names(w), names(wa)), drop = FALSE]
    for (m in setdiff(names(w), names(wa))) wa[[m]] <- NA
    wa <- wa[, names(w)]
    openxlsx::write.xlsx(wa, f_add)
    add_path <- f_add
  }
  mk <- markers[markers$marker %in% unique(al$marker), ]
  openxlsx::write.xlsx(data.frame(marker_id = mk$marker,
                                  markertype = ifelse(mk$binning_method == "exact", "ampseq", mk$binning_method),
                                  repeatlength = ifelse(mk$binning_method == "exact", NA, mk$tolerance_bp),
                                  binning_method = mk$binning_method),
                       f_mk)
  log <- utils::capture.output(type = "message", {
    imported <- MalReBay::import_data(filepath = f_main, marker_filepath = f_mk,
                                      additional_filepath = add_path, verbose = verbose)
    fit <- MalReBay::classify_infections(imported, mcmc_config = mcmc, verbose = verbose)
    summ <- MalReBay::summarise_results(fit, imported, plots = FALSE, verbose = verbose)
  })
  prob <- data.frame(id = summ$posterior_probabilities$Sample.ID,
                     p_rec = summ$posterior_probabilities$Probability, stringsAsFactors = FALSE)
  # posterior draws (patients x iterations)
  draws <- NULL
  for (s in names(fit$ids)) {
    cls <- fit$classifications[[s]]; ids <- fit$ids[[s]]
    if (is.null(cls) || !length(cls)) next
    m <- if (is.null(dim(cls))) matrix(cls, nrow = length(ids)) else
      if (nrow(cls) == length(ids)) cls else t(cls)
    rownames(m) <- ids
    if (ncol(m) > max_draws) m <- m[, round(seq(1, ncol(m), length.out = max_draws)), drop = FALSE]
    draws <- if (is.null(draws)) m else {
      nc <- min(ncol(draws), ncol(m)); rbind(draws[, seq_len(nc), drop = FALSE], m[, seq_len(nc), drop = FALSE])
    }
  }
  list(prob = prob, draws = draws, convergence = summ$convergence,
       comparison = summ$comparison, log = log)
}
