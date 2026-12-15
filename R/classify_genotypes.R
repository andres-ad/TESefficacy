# Recurrence pairs and WHO match-counting (2/3, 3/3).

#' Identify day 0 / recurrence sample pairs for late treatment failures
#'
#' Late failures (LCF/LPF) on or after `early_day` need genotyping. The
#' recurrence sample is the one collected on the failure day or, if absent,
#' the sample closest to it among those from day 4 onwards (samples from the
#' treatment days are never used as recurrence samples).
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
      # recurrence samples: from day 4 (earliest late failure); samples taken during
      # treatment (days 1-3) are never used as the recurrence sample
      s0 <- s[s$day == 0, , drop = FALSE]; sr <- s[s$day >= 4, , drop = FALSE]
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

# Grid offset of a set of sizes: the most common remainder modulo `step`
# (ties: the remainder of the smallest size among the tied ones)
.grid_offset <- function(x, step = 3) {
  x <- x[!is.na(x)]
  if (!length(x)) return(0)
  r <- round(x %% step, 6) %% step
  tb <- table(r)
  top <- as.numeric(names(tb)[tb == max(tb)])
  if (length(top) > 1) top <- r[which(r %in% top)[which.min(x[r %in% top])]]
  top[1]
}

# Nearest size on the grid offset + k * step
.grid_nearest <- function(x, offset, step = 3) offset + round((x - offset) / step) * step

#' Fragment sizes off the allele grid
#'
#' Lab-binned capillary electrophoresis sizes lie on a grid of known alleles:
#' the alleles of an allelic family are separated by multiples of the repeat
#' unit (`step`, 3 bp), but the grid need not start at a multiple of 3. The
#' offset of each family's grid is estimated as the most common remainder of
#' its sizes modulo `step` (`offset`). Lists the sizes off their family's grid,
#' by sample, marker (allelic family) and size, with the nearest grid allele
#' and whether it is within `within` bp (the binning window of GeneMapper/Peak
#' Scanner), so they can be checked against the raw export.
#' @param by "marker" (one grid per allelic family, default) or "locus"
#' @return data frame: id, day, marker, locus, size, offset, nearest, distance,
#'   within_window; attribute `offsets` (grid offset and share of sizes on the grid per family)
#' @export
allele_grid_check <- function(geno, markers = geno$markers, step = 3, within = 1.5, by = c("marker", "locus")) {
  by <- match.arg(by)
  al <- geno$alleles
  frag <- markers$marker[markers$binning_method != "exact"]
  x <- al[al$marker %in% frag & !is.na(al$size), , drop = FALSE]
  g <- x[[by]]
  offs <- vapply(split(x$size, g), .grid_offset, numeric(1), step = step)
  off_x <- unname(offs[g])
  near <- .grid_nearest(x$size, off_x, step)
  off <- abs(x$size - near) > 1e-9
  out <- data.frame(id = x$id, day = x$day, marker = x$marker, locus = x$locus, size = x$size, offset = off_x,
                    nearest = near, distance = x$size - near, stringsAsFactors = FALSE)[off, , drop = FALSE]
  out$within_window <- abs(out$distance) <= within + 1e-9
  rownames(out) <- NULL
  out <- out[order(out$marker, out$size, out$id), ]
  attr(out, "offsets") <- data.frame(group = names(offs), offset = unname(offs),
                                     n = as.vector(table(g)[names(offs)]),
                                     on_grid = vapply(names(offs), function(k) mean(!off[g == k]), numeric(1)),
                                     stringsAsFactors = FALSE, row.names = NULL)
  out
}

#' Snap off-grid fragment sizes to the nearest known allele
#'
#' Sizes within `within` bp of an allele of their family's grid (alleles every
#' `step` bp from the family's offset, see [allele_grid_check()]) are set to
#' that allele; sizes farther away are kept. Use after checking the sizes listed by
#' [allele_grid_check()] against the raw fragment-analysis export.
#' @param markers markers to snap (default: all fragment-size markers)
#' @return `geno` with corrected sizes (attribute `snapped`: the changes)
#' @export
snap_alleles <- function(geno, markers = NULL, step = 3, within = 1.5) {
  ck <- allele_grid_check(geno, if (!is.null(geno$markers)) geno$markers else default_markers(), step, within)
  if (!is.null(markers)) ck <- ck[ck$marker %in% markers, ]
  ck <- ck[ck$within_window, ]
  al <- geno$alleles
  for (i in seq_len(nrow(ck))) {
    k <- which(al$id == ck$id[i] & al$day == ck$day[i] & al$marker == ck$marker[i] & abs(al$size - ck$size[i]) < 1e-9)
    al$size[k] <- ck$nearest[i]; al$allele[k] <- as.character(ck$nearest[i])
  }
  geno$alleles <- unique(al)
  if (!is.null(geno$samples) && "n_alleles" %in% names(geno$samples)) {
    n <- stats::aggregate(allele ~ id + day, unique(geno$alleles[, c("id", "day", "marker", "allele")]), length)
    m <- match(paste(geno$samples$id, geno$samples$day), paste(n$id, n$day))
    geno$samples$n_alleles <- ifelse(is.na(m), geno$samples$n_alleles, n$allele[m])
  }
  attr(geno, "snapped") <- ck
  geno
}

#' Distinct sizes and allele bins by marker
#'
#' For each fragment-size marker (allelic family): distinct sizes, sizes off
#' the allele grid, and the number of bins and the widest bin with exact
#' alleles, pairwise binning and chained binning at the marker tolerance
#' (`tolerance_bp`, the MalReBay repeat length).
#' @export
allele_bin_summary <- function(geno, markers = geno$markers, step = 3) {
  al <- geno$alleles
  frag <- markers[markers$binning_method != "exact" & markers$marker %in% unique(al$marker), , drop = FALSE]
  if (!nrow(frag)) return(NULL)
  bins <- function(tol, method) {
    mk <- markers; mk$match_tol_bp <- ifelse(mk$binning_method != "exact", tol(mk), NA)
    attr(bin_alleles(al[al$marker %in% frag$marker, ], mk, method), "bins")
  }
  b0 <- bins(function(mk) 0, "pairwise"); bp <- bins(function(mk) mk$tolerance_bp, "pairwise"); bc <- bins(function(mk) mk$tolerance_bp, "chained")
  do.call(rbind, lapply(frag$marker, function(m) {
    x <- al$size[al$marker == m & !is.na(al$size)]
    w <- function(b) { y <- b[b$marker == m, ]; c(nrow(y), if (nrow(y)) max(y$width) else NA) }
    data.frame(marker = m, locus = frag$locus[frag$marker == m], tolerance_bp = frag$tolerance_bp[frag$marker == m],
               n_fragments = length(x), n_distinct = length(unique(x)),
               grid_offset = .grid_offset(x, step),
               n_off_grid = sum(abs(x - .grid_nearest(x, .grid_offset(x, step), step)) > 1e-9),
               bins_exact = w(b0)[1], bins_pairwise = w(bp)[1], widest_pairwise = w(bp)[2],
               bins_chained = w(bc)[1], widest_chained = w(bc)[2], stringsAsFactors = FALSE)
  }))
}

#' Matching tolerance variants for [matching_sensitivity()]
#'
#' Each variant is a function of the marker table giving the matching
#' tolerance (bp) of each marker: `exact` (0), `tolerance` (the marker
#' tolerance, i.e. the MalReBay repeat lengths: 2 bp msp1/msp2, 3 bp
#' poly-alpha) and `one_bin_msp` (one 3 bp bin for msp1/msp2, exact for
#' poly-alpha and other markers).
#' @export
matching_variants <- function() list(
  exact = function(mk) ifelse(mk$binning_method != "exact", 0, NA),
  tolerance = function(mk) ifelse(mk$binning_method != "exact", mk$tolerance_bp, NA),
  one_bin_msp = function(mk) ifelse(mk$binning_method == "msp_glurp" & mk$locus %in% c("msp1", "msp2"), 3,
                                    ifelse(mk$binning_method != "exact", 0, NA)))

#' Match counting under several allele-matching tolerances
#'
#' Repeats WHO match counting with each tolerance variant (default: exact,
#' the marker tolerances and one 3 bp bin for msp1/msp2 only), lists the pairs
#' and loci whose call differs from the first variant (with the sample IDs and
#' the day 0 and recurrence sizes) and gives 2/3 and 3/3 efficacy (per protocol
#' and Kaplan-Meier) under each variant.
#' @param variants named list of functions (see [matching_variants()])
#' @param ids optional patient IDs to show first in `detail` (e.g. recurrences to check)
#' @return list(loci = per-locus changes vs the first variant, pairs = calls under
#'   each variant, efficacy, detail = per-locus calls and sizes of `ids`, tolerances)
#' @export
matching_sensitivity <- function(prep, variants = matching_variants(), ids = NULL) {
  if (is.null(prep$geno)) return(NULL)
  s <- prep$settings
  run <- function(f) {
    mk <- prep$markers; mk$match_tol_bp <- f(mk)
    match_counting(prep$pairs, prep$geno, mk, s$match_strict_pct, s$match_loose_pct, s$match_min_typed_pct)
  }
  mm <- lapply(variants, run)
  if (any(vapply(mm, is.null, logical(1)))) return(NULL)
  m0 <- mm[[1]]; v <- names(variants)
  loci <- attr(m0, "loci")
  for (k in v) mm[[k]] <- mm[[k]][match(m0$id, mm[[k]]$id), ]
  al <- prep$geno$alleles
  sz <- function(id, day, l) { x <- al[al$id == id & al$day == day & al$locus == l, ]
    if (!nrow(x)) return("")
    paste(paste0(ifelse(x$marker == x$locus, "", paste0(x$marker, " ")), x$allele), collapse = ", ") }
  rec_day <- prep$pairs$rec_day[match(m0$id, prep$pairs$id)]
  arm <- prep$pairs$arm[match(m0$id, prep$pairs$id)]
  lc <- do.call(rbind, lapply(v[-1], function(k) do.call(rbind, lapply(loci, function(l) {
    ch <- which(m0[[l]] != mm[[k]][[l]])
    if (!length(ch)) return(NULL)
    data.frame(id = m0$id[ch], arm = arm[ch], locus = l, variant = k, call_ref = m0[[l]][ch], call_variant = mm[[k]][[l]][ch],
               day0_alleles = mapply(sz, m0$id[ch], 0, l), recurrence_day = rec_day[ch],
               recurrence_alleles = mapply(sz, m0$id[ch], rec_day[ch], l), stringsAsFactors = FALSE)
  }))))
  if (!is.null(lc)) { names(lc)[names(lc) == "call_ref"] <- paste0("call_", v[1]); rownames(lc) <- NULL }
  pr <- data.frame(id = m0$id, arm = arm, stringsAsFactors = FALSE)
  for (k in v) { pr[[paste0("who_2of3_", k)]] <- mm[[k]]$call_loose; pr[[paste0("who_3of3_", k)]] <- mm[[k]]$call_strict }
  c2 <- as.matrix(pr[, paste0("who_2of3_", v), drop = FALSE]); c3 <- as.matrix(pr[, paste0("who_3of3_", v), drop = FALSE])
  pr$changed <- apply(c2, 1, function(z) length(unique(z)) > 1) | apply(c3, 1, function(z) length(unique(z)) > 1)
  pids <- prep$pairs$id
  full <- function(call) { x <- stats::setNames(rep(NA_real_, length(pids)), pids); x[m0$id] <- call_to_p(call); x }
  lab <- method_labels(prep)
  ms <- unlist(lapply(v, function(k) list(
    tes_method(paste0("who_2of3_", k), paste0(lab[["who_2of3"]], " (", k, ")"), full(mm[[k]]$call_loose)),
    tes_method(paste0("who_3of3_", k), paste0(lab[["who_3of3"]], " (", k, ")"), full(mm[[k]]$call_strict)))), recursive = FALSE)
  e <- efficacy_table(prep$who, ms, "any", s$early_day, s$ind, s$n_draws)
  e <- e[e$method != "uncorrected", c("arm", "analysis", "method", "n", "failures", "est", "lower", "upper")]
  det <- NULL
  if (length(ids)) {
    det <- do.call(rbind, lapply(intersect(ids, m0$id), function(u) do.call(rbind, lapply(loci, function(l) {
      i <- match(u, m0$id)
      data.frame(id = u, locus = l, day0_alleles = sz(u, 0, l), recurrence_alleles = sz(u, rec_day[i], l),
                 t(stats::setNames(vapply(v, function(k) mm[[k]][[l]][i], ""), paste0("call_", v))), stringsAsFactors = FALSE, check.names = FALSE)
    }))))
  }
  tol <- data.frame(marker = prep$markers$marker, stringsAsFactors = FALSE)
  for (k in v) tol[[k]] <- variants[[k]](prep$markers)
  list(loci = lc, pairs = pr, efficacy = e, detail = det, tolerances = tol)
}

#' Recompute match counting with another allele-matching mode
#'
#' Returns `prep` with `match_tol_bp` set for `matching` ("exact", "tolerance"
#' or "auto") and match counting recomputed; classifier results are dropped
#' (rerun them, e.g. [run_aster_prep()]).
#' @export
with_allele_matching <- function(prep, matching = c("exact", "tolerance", "auto")) {
  matching <- match.arg(matching)
  prep$settings$allele_matching <- matching
  prep$markers <- matching_markers(prep$markers, prep$geno, matching)
  s <- prep$settings
  prep$match <- match_counting(prep$pairs, prep$geno, prep$markers, s$match_strict_pct, s$match_loose_pct, s$match_min_typed_pct)
  prep$malrebay <- NULL; prep$aster <- NULL
  prep[c("methods", "efficacy", "recurrences", "tables")] <- NULL
  prep
}

#' Compare two analyses: recurrence calls, P(R) and efficacy
#' @param a,b results of [finalize_tes()]
#' @param labels names of the two analyses
#' @return list(recurrences, efficacy) with the values of both analyses side by side
#' @export
compare_results <- function(a, b, labels = c("a", "b")) {
  cols <- intersect(c("who_2of3", "who_3of3", "malrebay_p", "aster_p"), intersect(names(a$recurrences), names(b$recurrences)))
  ra <- a$recurrences[, c("id", "arm", cols)]; rb <- b$recurrences[, c("id", cols)]
  r <- merge(ra, rb, by = "id", suffixes = paste0("_", labels))
  for (k in intersect(cols, c("malrebay_p", "aster_p"))) r[[paste0(k, "_diff")]] <- r[[paste0(k, "_", labels[2])]] - r[[paste0(k, "_", labels[1])]]
  ch <- rep(FALSE, nrow(r))
  for (k in intersect(cols, c("who_2of3", "who_3of3"))) ch <- ch | (r[[paste0(k, "_", labels[1])]] %in% NA) != (r[[paste0(k, "_", labels[2])]] %in% NA) |
    (!is.na(r[[paste0(k, "_", labels[1])]]) & r[[paste0(k, "_", labels[1])]] != r[[paste0(k, "_", labels[2])]])
  r$call_changed <- ch
  ea <- a$efficacy$primary; eb <- b$efficacy$primary
  k <- c("arm", "analysis", "method")
  e <- merge(ea[, c(k, "failures", "est", "lower", "upper")], eb[, c(k, "failures", "est", "lower", "upper")], by = k, suffixes = paste0("_", labels))
  e$est_diff <- e[[paste0("est_", labels[2])]] - e[[paste0("est_", labels[1])]]
  list(recurrences = r[order(r$arm, r$id), ], efficacy = e[order(e$method, e$analysis, e$arm), ])
}
