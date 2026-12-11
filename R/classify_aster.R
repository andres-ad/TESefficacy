# Wrapper around asterTES (ASTER, EPPIcenter) with dcifer for COI,
# allele frequencies and background relatedness.

#' Is ASTER available?
#' @export
aster_available <- function() {
  requireNamespace("asterTES", quietly = TRUE) && requireNamespace("dcifer", quietly = TRUE)
}

#' Allele bins from fragment sizes (ASTER and marker diversity)
#'
#' Fragment sizes of each marker are grouped into alleles; categorical markers
#' are kept as they are, and msp1/msp2 families are pooled in one locus with
#' family-prefixed allele names. Tolerance: `match_tol_bp` (the tolerance used
#' by match counting, 0 for binned sizes) or `tolerance_bp`.
#' * `"pairwise"` (default): sorted sizes are grouped from the smallest; a bin
#'   takes every size within the tolerance of its smallest size, so no two
#'   sizes in a bin differ by more than the tolerance (as in match counting,
#'   where two fragments match when they differ by no more than the tolerance).
#' * `"chained"`: a new bin starts at every gap larger than the tolerance, so a
#'   bin can be wider than the tolerance (e.g. 200, 202, 204 with 2 bp).
#' The allele name is the rounded mean size of the bin. Where alleles are
#' defined by each method: match counting compares sizes directly (no bins);
#' MalReBay bins raw sizes itself (with the repeat lengths); TESefficacy bins
#' with this function for ASTER and for the diversity analysis.
#' @return the allele table with `allele` replaced by the bin name and the
#'   attribute `bins` (marker, allele, n sizes, min, max, width)
#' @export
bin_alleles <- function(alleles, markers, method = c("pairwise", "chained")) {
  method <- match.arg(method)
  out <- alleles
  out$allele <- NA_character_
  tol_all <- .match_tol(markers)
  bins <- list()
  for (m in unique(alleles$marker)) {
    i <- which(alleles$marker == m)
    k <- match(m, markers$marker)
    if (markers$binning_method[k] == "exact") {
      out$allele[i] <- paste0(m, "_", alleles$allele[i]); next
    }
    tol <- tol_all[k]; if (is.na(tol)) tol <- 0
    u <- sort(unique(alleles$size[i]))
    if (method == "chained") {
      bin <- cumsum(c(1, diff(u) > tol + 1e-9))
    } else {
      bin <- integer(length(u)); b <- 0L; start <- -Inf
      for (j in seq_along(u)) { if (u[j] - start > tol + 1e-9) { b <- b + 1L; start <- u[j] }; bin[j] <- b }
    }
    centre <- tapply(u, bin, function(z) round(mean(z)))
    # distinct bins with the same rounded centre keep distinct names
    nm <- make.unique(as.character(centre), sep = "_")
    names(nm) <- names(centre)
    out$allele[i] <- paste0(m, "_", nm[as.character(bin[match(alleles$size[i], u)])])
    bins[[m]] <- data.frame(marker = m, allele = paste0(m, "_", nm), n_sizes = as.vector(table(bin)),
                            min = as.vector(tapply(u, bin, min)), max = as.vector(tapply(u, bin, max)), stringsAsFactors = FALSE)
  }
  bt <- do.call(rbind, bins)
  if (!is.null(bt)) { bt$width <- bt$max - bt$min; rownames(bt) <- NULL }
  attr(out, "bins") <- bt
  out
}

# Backwards-compatible internal name
.bin_alleles <- function(alleles, markers, method = "pairwise") bin_alleles(alleles, markers, method)

#' Widest allele bin of each marker
#' @export
widest_bins <- function(alleles, markers, method = c("pairwise", "chained")) {
  bt <- attr(bin_alleles(alleles, markers, match.arg(method)), "bins")
  if (is.null(bt)) return(NULL)
  do.call(rbind, lapply(split(bt, bt$marker), function(x) x[which.max(x$width), c("marker", "allele", "n_sizes", "min", "max", "width")]))
}

#' Allele frequencies from dcifer-formatted data
#'
#' * `"mle"`: maximum-likelihood frequencies accounting for the complexity of
#'   infection (`dcifer::calcAfreq`, used by ASTER by default);
#' * `"detection"`: the number of samples in which the allele was detected
#'   divided by the allele detections at the locus.
#' @param dsmp list of samples as returned by `dcifer::formatDat()`
#' @param coi complexity of infection of each sample (used by `"mle"`)
#' @return list of named frequency vectors, one per locus
#' @export
allele_freqs <- function(dsmp, coi, method = c("mle", "detection")) {
  method <- match.arg(method)
  if (method == "mle") return(dcifer::calcAfreq(dsmp, coi, tol = 1e-5))
  loci <- names(dsmp[[1]])
  stats::setNames(lapply(loci, function(l) {
    cnt <- Reduce(`+`, lapply(dsmp, function(x) as.numeric(x[[l]])))
    names(cnt) <- names(dsmp[[1]][[l]])
    cnt / sum(cnt)
  }), loci)
}

#' Default detection-probability settings (from the asterTES README)
#' @export
default_pdet <- function() list(breaks = c(0, 10, 1000, 10000, Inf), pmiss = c(0.5, 0.2, 0.1, 0.05))

.pdet_from_density <- function(dens, pdet) {
  y <- cut(dens, pdet$breaks, labels = FALSE, include.lowest = TRUE)
  p <- 1 - pdet$pmiss[y]
  p[is.na(p)] <- 1 - stats::median(pdet$pmiss)
  p
}

#' Run ASTER on the recurrence pairs
#'
#' Alleles are defined with [bin_alleles()] (`binning`). COI is the
#' second-highest allele count across loci (`coi = "second"`,
#' `dcifer::getCOI(lrank = 2)`) or the highest (`"highest"`, `lrank = 1`).
#' Allele frequencies: maximum likelihood accounting for COI
#' (`freq = "mle"`, `dcifer::calcAfreq`) or detection-based (`"detection"`).
#' COI, allele frequencies and
#' background relatedness are estimated from day 0 samples within each group
#' (site, arm or pooled). When a group has fewer than `min_d0` day 0 samples
#' (`add_new = "auto"`) or always (`"always"`), recurrence samples that are
#' clear new infections by match counting (no shared allele at any scored
#' locus, >= 2 loci scored) are added, as independent infections. Detection probability depends on parasite density (qPCR
#' if available, otherwise microscopy on the sample day). The failure-rate
#' prior is estimated per arm (empirical Bayes in `asterKM`).
#' @param posterior "empirical" (empirical Bayes prior) or "user" (fixed `pprior`)
#' @return list(prob = data.frame(id, p_rec, logA0, logA1, ppost_user, ppost_empB), params)
#' @export
run_aster <- function(pairs, geno, who, clin, markers = geno$markers, group = c("site", "arm", "pooled"),
                      pdet = default_pdet(), pprior = 0.5, posterior = c("empirical", "user"),
                      match = NULL, add_new = c("auto", "always", "never"), min_d0 = 30,
                      binning = c("pairwise", "chained"), coi = c("second", "highest"), freq = c("mle", "detection")) {
  group <- match.arg(group); posterior <- match.arg(posterior); add_new <- match.arg(add_new)
  binning <- match.arg(binning); coi_rule <- match.arg(coi); freq_method <- match.arg(freq)
  # clear new infections (independent of ASTER): every scored locus without a
  # shared allele, with at least two loci scored (one if the panel has one locus)
  clear_new <- character()
  if (!is.null(match) && nrow(match)) {
    L <- length(attr(match, "loci"))
    clear_new <- match$id[match$n_match == 0 & match$n_scored >= min(2, L)]
  }
  if (!aster_available()) stop("asterTES or dcifer is not available.")
  pp <- pairs[pairs$status == "paired", , drop = FALSE]
  if (!nrow(pp)) stop("No paired recurrences to classify.")
  smp <- geno$samples
  al <- bin_alleles(geno$alleles, markers, binning)
  wb <- attr(al, "bins")
  grp_of <- setNames(switch(group, site = who$site, arm = who$arm, pooled = rep("All", nrow(who))), who$id)
  vl <- visits_long(clin)

  results <- list(); params <- list()
  for (g in unique(grp_of[pp$id])) {
    ids_g <- names(grp_of)[grp_of == g]
    # samples in the group: all day 0 with alleles + recurrence samples of pairs
    pp_g <- pp[pp$id %in% ids_g, , drop = FALSE]
    s0 <- smp[smp$day == 0 & smp$id %in% ids_g & smp$n_alleles > 0, , drop = FALSE]
    sr <- do.call(rbind, lapply(seq_len(nrow(pp_g)), function(i) smp[smp$id == pp_g$id[i] & smp$day == pp_g$rec_day[i], ]))
    sg <- rbind(s0, sr)
    sg$smp_id <- paste0(sg$id, "_D", sg$day)
    dfgen <- merge(al, sg[, c("id", "day", "smp_id")], by = c("id", "day"))
    dfgen <- unique(dfgen[, c("smp_id", "locus", "allele")])
    dsmp <- dcifer::formatDat(dfgen, svar = "smp_id", lvar = "locus", avar = "allele")
    sg <- sg[match(names(dsmp), sg$smp_id), ]
    nloc <- length(unique(dfgen$locus))
    # COI: second-highest allele count across loci (highest if one locus), or the highest
    coi <- dcifer::getCOI(dsmp, lrank = if (coi_rule == "highest") 1 else min(2, nloc))
    coi[is.na(coi) | coi < 1] <- 1
    is_d0 <- sg$day == 0
    # recurrence samples of clear new infections are independent infections:
    # add them to the allele-frequency sample when day 0 samples are few
    use_new <- add_new == "always" || (add_new == "auto" && sum(is_d0) < min_d0)
    is_new <- if (use_new) sg$day > 0 & sg$id %in% clear_new else rep(FALSE, nrow(sg))
    is0 <- is_d0 | is_new
    afreq <- allele_freqs(dsmp[is0], coi[is0], freq_method)
    upd <- dcifer::matchAfreq(dsmp, afreq, minfreq = 1 / sum(coi) / 10)
    dsmp <- upd$dsmp; afreq <- upd$afreq
    # background relatedness (0 if it cannot be estimated, e.g. one locus or few samples)
    rbg <- if (sum(is0) > 2) tryCatch({
      rh <- dcifer::ibdDat(dsmp[is0], coi[is0], afreq, pval = FALSE)
      mean(rh, na.rm = TRUE)
    }, error = function(e) NA_real_) else NA_real_
    rbg_estimated <- is.finite(rbg)
    if (!rbg_estimated) rbg <- 0
    # detection probability
    dens <- sg$pcr_density
    micro <- vl$parasitemia[match(paste(sg$id, sg$day), paste(vl$id, vl$day))]
    dens[is.na(dens)] <- micro[is.na(dens)]
    sg$pdet <- .pdet_from_density(dens, pdet)
    params[[g]] <- list(n_day0 = sum(is_d0), n_new_infections_added = sum(is_new), n_loci = nloc, rbg = rbg, rbg_estimated = rbg_estimated,
                        mean_coi_day0 = mean(coi[is0]), coi_rule = coi_rule, freq_method = freq_method)

    # failure-rate prior per arm
    for (a in unique(who$arm[who$id %in% pp_g$id])) {
      wa <- who[who$arm == a, , drop = FALSE]
      pa <- pp_g[pp_g$arm == a, , drop = FALSE]
      outcome <- ifelse(wa$id %in% pa$id, 1, ifelse(wa$who_class == "ACPR", 0, 2))
      lastday <- ifelse(outcome == 1, wa$failure_day, ifelse(outcome == 2, wa$time, NA))
      dfppl <- data.frame(id = wa$id, lastday = lastday, outcome = outcome, stringsAsFactors = FALSE)
      # samples of recurrent patients, day 0 first
      dfsmp <- do.call(rbind, lapply(pa$id, function(u) {
        x <- sg[sg$id == u & sg$day %in% c(0, pa$rec_day[pa$id == u]), ]
        x[order(x$day), c("id", "smp_id", "day", "pdet")]
      }))
      idx <- match(dfsmp$smp_id, sg$smp_id)
      res <- asterTES::asterKM(dsmp[idx], dfppl, dfsmp, coi[idx], afreq, rbg,
                               pprior = pprior, update_est = TRUE)
      cl <- res$classification[res$classification$outcome == 1, ]
      results[[a]] <- data.frame(id = cl$id, logA0 = cl$logA0, logA1 = cl$logA1,
                                 ppost_user = cl$ppost_user, ppost_empB = cl$ppost_empB,
                                 failure_rate_aster = res$failure_rate, stringsAsFactors = FALSE)
    }
  }
  prob <- do.call(rbind, results)
  prob$p_rec <- if (posterior == "empirical") prob$ppost_empB else prob$ppost_user
  rownames(prob) <- NULL
  list(prob = prob, params = params,
       binning = list(method = binning, widest = if (!is.null(wb) && nrow(wb)) do.call(rbind, lapply(split(wb, wb$marker), function(x) x[which.max(x$width), ])) else NULL))
}
