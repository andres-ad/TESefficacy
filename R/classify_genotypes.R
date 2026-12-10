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

# Matching tolerance of each marker (bp): `match_tol_bp` (set by
# matching_markers(), 0 for exact matching) or, if absent, `tolerance_bp`
.match_tol <- function(markers) if ("match_tol_bp" %in% names(markers)) markers$match_tol_bp else markers$tolerance_bp

# Per-locus comparison of one pair. Fragment sizes are compared directly (no
# binning): two fragments of the same marker (family) are the same allele when
# their sizes differ by no more than the matching tolerance (0 = identical
# sizes, for sizes already binned to known alleles); categorical markers must
# be identical. msp1/msp2 families are pooled into one locus, so a locus is
# scored when both samples have any allele at it.
.compare_pair <- function(a0, ar, markers, loci) {
  tol <- .match_tol(markers)
  vapply(loci, function(l) {
    x0 <- a0[a0$locus == l, , drop = FALSE]; xr <- ar[ar$locus == l, , drop = FALSE]
    if (!nrow(x0) || !nrow(xr)) return("IND")
    for (j in seq_len(nrow(xr))) {
      k <- match(xr$marker[j], markers$marker)
      same <- if (markers$binning_method[k] == "exact") {
        x0$marker == xr$marker[j] & x0$allele == xr$allele[j]
      } else {
        x0$marker == xr$marker[j] & abs(x0$size - xr$size[j]) <= tol[k] + 1e-9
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

# ---- Allele matching: binned sizes (exact) or raw sizes (tolerance) -------------

#' Are fragment sizes binned or raw?
#'
#' Fragment analysis software (GeneMapper, Peak Scanner) can assign each peak to
#' a known allele bin (e.g. within +/- 1.5 bp), giving the bin size; raw sizes
#' have decimals and vary continuously. A marker is considered binned when all
#' its sizes are whole numbers and few distinct sizes are closer to each other
#' than the default tolerance (adjacent sizes of binned data differ by about a
#' repeat unit or more).
#' @param max_close largest share of adjacent distinct sizes closer than the
#'   tolerance for the marker to be considered binned
#' @return data frame, one row per fragment-size marker
#' @export
allele_size_check <- function(geno, markers = geno$markers, max_close = 0.2) {
  al <- geno$alleles
  mk <- markers[markers$binning_method != "exact" & markers$marker %in% unique(al$marker), , drop = FALSE]
  if (!nrow(mk)) return(NULL)
  do.call(rbind, lapply(seq_len(nrow(mk)), function(i) {
    x <- al$size[al$marker == mk$marker[i] & !is.na(al$size)]
    u <- sort(unique(x)); g <- diff(u)
    whole <- all(abs(x - round(x)) < 1e-6)
    close <- if (length(g)) mean(g < mk$tolerance_bp[i]) else 0
    data.frame(marker = mk$marker[i], locus = mk$locus[i], n_fragments = length(x), n_distinct = length(u),
               whole_numbers = whole, share_close = close, default_tolerance_bp = mk$tolerance_bp[i],
               sizes = if (whole && close <= max_close) "binned" else "raw", stringsAsFactors = FALSE)
  }))
}

#' Matching tolerance used for match counting and allele binning
#'
#' Adds `match_tol_bp` to the marker table: 0 (identical sizes) with
#' `matching = "exact"`, the marker tolerance (`tolerance_bp`) with
#' `"tolerance"`, and with `"auto"` 0 for markers whose sizes are binned
#' ([allele_size_check()]) and the tolerance otherwise. `tolerance_bp` itself
#' is kept: its defaults are the repeat lengths used by MalReBay (2 bp for
#' msp1, msp2 and glurp, 3 bp for poly-alpha and trinucleotide
#' microsatellites), which MalReBay uses to bin raw sizes itself; they are not
#' a property of the laboratory sizing. A 3 bp tolerance can merge adjacent
#' alleles of a trinucleotide repeat such as poly-alpha.
#' @return marker table with `match_tol_bp`; attribute `check` (size check)
#' @export
matching_markers <- function(markers, geno, matching = c("auto", "exact", "tolerance")) {
  matching <- match.arg(matching)
  ck <- if (!is.null(geno)) allele_size_check(geno, markers) else NULL
  tol <- markers$tolerance_bp
  frag <- markers$binning_method != "exact"
  if (matching == "exact") tol[frag] <- 0
  if (matching == "auto" && !is.null(ck)) tol[frag & markers$marker %in% ck$marker[ck$sizes == "binned"]] <- 0
  markers$match_tol_bp <- ifelse(frag, tol, NA_real_)
  attr(markers, "check") <- ck
  attr(markers, "matching") <- matching
  markers
}

#' Match counting with exact vs tolerance matching
#'
#' Repeats WHO match counting with identical sizes (tolerance 0) and with the
#' marker tolerances (`tolerance_bp`), lists the pairs and loci whose call
#' changes (with the day 0 and recurrence sizes) and the effect on 2/3 and 3/3
#' efficacy (per protocol and Kaplan-Meier).
#' @return list(loci = per-locus changes, pairs = per-pair calls, efficacy = estimates under both)
#' @export
matching_sensitivity <- function(prep) {
  if (is.null(prep$geno)) return(NULL)
  s <- prep$settings
  mk0 <- prep$markers; mk0$match_tol_bp <- ifelse(mk0$binning_method != "exact", 0, NA)
  mk1 <- prep$markers; mk1$match_tol_bp <- ifelse(mk1$binning_method != "exact", mk1$tolerance_bp, NA)
  args <- list(prep$pairs, prep$geno, strict_pct = s$match_strict_pct, loose_pct = s$match_loose_pct, min_typed_pct = s$match_min_typed_pct)
  m0 <- do.call(match_counting, c(args[1:2], list(markers = mk0), args[-(1:2)]))
  m1 <- do.call(match_counting, c(args[1:2], list(markers = mk1), args[-(1:2)]))
  if (is.null(m0) || is.null(m1)) return(NULL)
  loci <- attr(m0, "loci")
  m1 <- m1[match(m0$id, m1$id), ]
  al <- prep$geno$alleles
  sz <- function(id, day, l) { x <- al[al$id == id & al$day == day & al$locus == l, ]
    if (!nrow(x)) return("")
    paste(paste0(ifelse(x$marker == x$locus, "", paste0(x$marker, " ")), x$allele), collapse = ", ") }
  rec_day <- prep$pairs$rec_day[match(m0$id, prep$pairs$id)]
  lc <- do.call(rbind, lapply(loci, function(l) {
    ch <- which(m0[[l]] != m1[[l]])
    if (!length(ch)) return(NULL)
    data.frame(id = m0$id[ch], arm = prep$pairs$arm[match(m0$id[ch], prep$pairs$id)], locus = l,
               exact = m0[[l]][ch], tolerance = m1[[l]][ch],
               day0_alleles = mapply(sz, m0$id[ch], 0, l), recurrence_day = rec_day[ch],
               recurrence_alleles = mapply(sz, m0$id[ch], rec_day[ch], l), stringsAsFactors = FALSE)
  }))
  pr <- data.frame(id = m0$id, arm = prep$pairs$arm[match(m0$id, prep$pairs$id)],
                   who_2of3_exact = m0$call_loose, who_2of3_tolerance = m1$call_loose,
                   who_3of3_exact = m0$call_strict, who_3of3_tolerance = m1$call_strict, stringsAsFactors = FALSE)
  pr$changed <- pr$who_2of3_exact != pr$who_2of3_tolerance | pr$who_3of3_exact != pr$who_3of3_tolerance
  # efficacy under both
  ids <- prep$pairs$id
  full <- function(call) { v <- stats::setNames(rep(NA_real_, length(ids)), ids); v[m0$id] <- call_to_p(call); v }
  lab <- method_labels(prep)
  ms <- list(tes_method("who_2of3_exact", paste(lab[["who_2of3"]], "(exact)"), full(m0$call_loose)),
             tes_method("who_2of3_tolerance", paste(lab[["who_2of3"]], "(tolerance)"), full(m1$call_loose)),
             tes_method("who_3of3_exact", paste(lab[["who_3of3"]], "(exact)"), full(m0$call_strict)),
             tes_method("who_3of3_tolerance", paste(lab[["who_3of3"]], "(tolerance)"), full(m1$call_strict)))
  e <- efficacy_table(prep$who, ms, "any", s$early_day, s$ind, s$n_draws)
  e <- e[e$method != "uncorrected", c("arm", "analysis", "method", "n", "failures", "est", "lower", "upper")]
  list(loci = lc, pairs = pr, efficacy = e,
       tolerances = data.frame(marker = prep$markers$marker, tolerance_bp = prep$markers$tolerance_bp,
                               used = .match_tol(prep$markers), stringsAsFactors = FALSE))
}
