# Recurrence pairs and WHO match-counting (2/3, 3/3).

#' Identify day 0 / recurrence sample pairs for late treatment failures
#'
#' Late failures (LCF/LPF) on or after `early_day` need genotyping. The
#' recurrence sample is the one collected on the failure day or, if absent,
#' the non-day-0 sample closest to it.
#' @param who output of [classify_who()]
#' @param geno output of [read_genotypes()] (or NULL)
#' @param early_day failures before this day are counted as failures without genotyping
#' @export
recurrence_pairs <- function(who, geno, early_day = 7) {
  ltf <- who[who$who_class %in% c("LCF", "LPF") & who$failure_day >= early_day, , drop = FALSE]
  if (!nrow(ltf)) {
    return(data.frame(id = character(), arm = character(), site = character(), drug = character(),
                      who_class = character(), failure_day = numeric(), rec_day = numeric(),
                      status = character(), stringsAsFactors = FALSE))
  }
  smp <- if (is.null(geno)) NULL else geno$samples
  out <- lapply(seq_len(nrow(ltf)), function(i) {
    id <- ltf$id[i]; fd <- ltf$failure_day[i]
    s <- if (is.null(smp)) smp else smp[smp$id == id, , drop = FALSE]
    rec_day <- NA_real_; status <- "not genotyped"
    if (!is.null(s) && nrow(s)) {
      s0 <- s[s$day == 0, , drop = FALSE]; sr <- s[s$day > 0, , drop = FALSE]
      if (nrow(sr)) rec_day <- sr$day[which.min(abs(sr$day - fd))]
      if (!nrow(s0)) status <- "no day 0 sample"
      else if (!nrow(sr)) status <- "no recurrence sample"
      else if (s0$n_alleles[1] == 0 || isTRUE(s0$pcr_density[1] == 0)) status <- "day 0 negative / failed"
      else if (sr$n_alleles[sr$day == rec_day][1] == 0 || isTRUE(sr$pcr_density[sr$day == rec_day][1] == 0)) status <- "recurrence negative / failed"
      else status <- "paired"
    }
    data.frame(id = id, arm = ltf$arm[i], site = ltf$site[i], drug = ltf$drug[i],
               who_class = ltf$who_class[i], failure_day = fd, rec_day = rec_day,
               status = status, stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# Per-locus comparison of one pair. Alleles of the same marker (family)
# within tolerance (fragment sizes) or identical (categorical markers) are the
# same allele; msp1/msp2 families are pooled into
# one locus, so a locus is scored when both samples have any allele at it.
.compare_pair <- function(a0, ar, markers, loci) {
  vapply(loci, function(l) {
    x0 <- a0[a0$locus == l, , drop = FALSE]; xr <- ar[ar$locus == l, , drop = FALSE]
    if (!nrow(x0) || !nrow(xr)) return("IND")
    for (j in seq_len(nrow(xr))) {
      k <- match(xr$marker[j], markers$marker)
      same <- if (markers$binning_method[k] == "exact") {
        x0$marker == xr$marker[j] & x0$allele == xr$allele[j]
      } else {
        x0$marker == xr$marker[j] & abs(x0$size - xr$size[j]) <= markers$tolerance_bp[k]
      }
      if (any(same, na.rm = TRUE)) return("R")
    }
    "NI"
  }, character(1))
}

#' WHO match-counting classification (2/3 and 3/3 rules)
#'
#' With L loci (3 for msp1/msp2/third marker), the loose rule needs
#' k = round(0.7 L) matching loci (2 of 3) and the strict rule needs all L.
#' A call is indeterminate when the scored loci cannot decide it: loose rule,
#' recrudescence if >= k loci match, new infection if > L - k loci do not
#' match; strict rule, recrudescence if all L match, new infection if any
#' scored locus does not match.
#' @export
match_counting <- function(pairs, geno, markers = geno$markers, strict_pct = 98, loose_pct = 95,
                           min_typed_pct = 50, max_loci_count_rule = 6) {
  pp <- pairs[pairs$status == "paired", , drop = FALSE]
  loci <- unique(markers$locus[markers$marker %in% unique(geno$alleles$marker)])
  loci <- loci[order(match(loci, c("msp1", "msp2")), loci, na.last = TRUE)]
  L <- length(loci); k <- max(1, round(0.7 * L))
  pct <- L > max_loci_count_rule
  if (!nrow(pp)) return(NULL)
  al <- geno$alleles
  al <- al[al$id %in% pp$id, , drop = FALSE]
  res <- lapply(seq_len(nrow(pp)), function(i) {
    a0 <- al[al$id == pp$id[i] & al$day == 0, , drop = FALSE]
    ar <- al[al$id == pp$id[i] & al$day == pp$rec_day[i], , drop = FALSE]
    cmp <- .compare_pair(a0, ar, markers, loci)
    nR <- sum(cmp == "R"); nNI <- sum(cmp == "NI"); nS <- nR + nNI
    if (pct) {
      # many loci (e.g. amplicon sequencing): share of the loci typed in both samples
      if (nS < max(1, ceiling(min_typed_pct / 100 * L))) { loose <- strict <- "IND" } else {
        f <- nR / nS
        loose <- if (f >= loose_pct / 100 - 1e-9) "R" else "NI"
        strict <- if (f >= strict_pct / 100 - 1e-9) "R" else "NI"
      }
    } else {
      loose <- if (nR >= k) "R" else if (nNI > L - k) "NI" else "IND"
      strict <- if (nR == L) "R" else if (nNI >= 1) "NI" else "IND"
    }
    data.frame(id = pp$id[i], t(cmp), n_match = nR, n_scored = nS,
               call_loose = loose, call_strict = strict, check.names = FALSE,
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, res)
  attr(out, "labels") <- if (pct) c(loose = paste0("\u2265 ", loose_pct, "%"), strict = paste0("\u2265 ", strict_pct, "%")) else
    c(loose = paste0(k, "/", L), strict = paste0(L, "/", L))
  attr(out, "rule") <- if (pct) "percent" else "count"
  attr(out, "thresholds") <- c(loose = loose_pct, strict = strict_pct, min_typed = min_typed_pct, n_loci = L)
  attr(out, "loci") <- loci
  out
}

#' Convert calls (R/NI/IND) to recrudescence probability (1/0/NA)
call_to_p <- function(x) ifelse(x == "R", 1, ifelse(x == "NI", 0, NA_real_))
