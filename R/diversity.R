# Marker diversity of day 0 infections, and a per-recurrence summary of the
# classification methods.

#' Marker diversity by site and allelic family
#'
#' From the day 0 samples with at least one allele, for each site and for all
#' sites together, per locus (msp1, msp2, poly-alpha, ...) and, for loci with
#' several allelic families (msp1: K1, MAD20, RO33; msp2: FC27, IC/3D7), per
#' family: samples typed, allele detections, distinct alleles, expected
#' heterozygosity and the most common allele.
#'
#' Allele frequencies (`freq`, default `settings$diversity_freq`):
#' * `"detection"`: the number of samples in which the allele was detected
#'   divided by the number of allele detections in that unit (each allele
#'   counted once per sample; multiclonal samples contribute several
#'   detections). He is corrected with N = allele detections.
#' * `"mle"`: maximum-likelihood frequencies accounting for the complexity of
#'   infection (`dcifer::calcAfreq`, as ASTER), with each sample's COI from
#'   its allele counts across loci (`coi`, default `settings$diversity_coi`:
#'   second-highest or highest). He is corrected with N = the sum of the COI
#'   of the samples typed (number of genomes).
#' At the locus level the families are pooled, with alleles of different
#' families counted as different alleles; at the family level frequencies are
#' within the family. He = N / (N - 1) * (1 - sum p^2). Alleles are defined as
#' for ASTER ([bin_alleles()], `settings$aster_binning`).
#' @return data frame, one row per site (and "All sites"), locus and family
#'   (`family` empty for the locus level); attribute `freq` holds the allele
#'   frequencies of each unit
#' @export
marker_diversity <- function(prep, freq = NULL, coi = NULL) {
  s <- prep$settings
  if (is.null(freq)) freq <- if (is.null(s$diversity_freq)) "detection" else s$diversity_freq
  if (is.null(coi)) coi <- if (is.null(s$diversity_coi)) "second" else s$diversity_coi
  freq <- match.arg(freq, c("detection", "mle")); coi <- match.arg(coi, c("second", "highest"))
  if (freq == "mle" && !requireNamespace("dcifer", quietly = TRUE)) stop("Maximum-likelihood frequencies need the dcifer package.")
  g <- prep$geno
  if (is.null(g) || is.null(g$alleles) || !nrow(g$alleles)) return(NULL)
  method <- if (is.null(prep$settings$aster_binning)) "pairwise" else prep$settings$aster_binning
  al <- bin_alleles(g$alleles, prep$markers, method)
  al <- al[al$day == 0 & al$id %in% prep$who$id, , drop = FALSE]
  if (!nrow(al)) return(NULL)
  al$site <- prep$who$site[match(al$id, prep$who$id)]
  al <- unique(al[, c("id", "site", "locus", "marker", "allele")])
  loci <- unique(al$locus); loci <- loci[order(match(loci, c("msp1", "msp2")), loci)]
  # units: each locus, then its families when it has several
  units <- do.call(rbind, lapply(loci, function(l) {
    fams <- sort(unique(al$marker[al$locus == l]))
    fams <- setdiff(fams, l)
    rbind(data.frame(locus = l, family = "", stringsAsFactors = FALSE),
          if (length(fams) > 1 || (length(fams) == 1 && fams != l)) data.frame(locus = l, family = fams, stringsAsFactors = FALSE))
  }))
  sites <- c(sort(unique(al$site)), if (length(unique(al$site)) > 1) "All sites")
  # COI of each sample: second-highest (or highest) number of alleles across loci
  cnt <- stats::aggregate(allele ~ id + locus, al, length)
  coi_s <- vapply(split(cnt$allele, cnt$id), function(v) { v <- sort(v, decreasing = TRUE)
    if (coi == "highest" || length(v) == 1) v[1] else v[2] }, numeric(1))
  coi_s[coi_s < 1] <- 1
  rows <- list(); fr <- list()
  for (si in sites) for (u in seq_len(nrow(units))) {
    l <- units$locus[u]; f <- units$family[u]
    x <- al[(si == "All sites" | al$site == si) & al$locus == l & (f == "" | al$marker == f), ]
    if (!nrow(x)) next
    tb <- sort(table(x$allele), decreasing = TRUE)
    if (freq == "detection") {
      N <- sum(tb); p <- as.vector(tb) / N
    } else {
      dsmp <- dcifer::formatDat(data.frame(smp = x$id, locus = "u", allele = x$allele), svar = "smp", lvar = "locus", avar = "allele")
      af <- sort(dcifer::calcAfreq(dsmp, unname(coi_s[names(dsmp)]), tol = 1e-5)[[1]], decreasing = TRUE)
      tb <- tb[names(af)]
      N <- sum(coi_s[unique(x$id)]); p <- unname(af)
    }
    he <- if (N > 1) N / (N - 1) * (1 - sum(p^2)) else NA_real_
    rows[[length(rows) + 1]] <- data.frame(site = si, locus = l, family = f, n_samples = length(unique(x$id)), n_detections = N,
                                           n_alleles = length(tb), he = he, top_allele = sub("^[^_]+_", "", names(tb)[1]),
                                           top_family = x$marker[match(names(tb)[1], x$allele)], top_freq = p[1], stringsAsFactors = FALSE)
    fr[[length(fr) + 1]] <- data.frame(site = si, locus = l, family = f, allele_family = x$marker[match(names(tb), x$allele)],
                                       allele = names(tb),
                                       size = suppressWarnings(as.numeric(sub("_[0-9]+$", "", sub("^[^_]+_", "", names(tb))))),
                                       n = as.vector(tb), freq = p, stringsAsFactors = FALSE)
  }
  if (!length(rows)) return(NULL)
  out <- do.call(rbind, rows); rownames(out) <- NULL
  attr(out, "freq") <- do.call(rbind, fr)
  attr(out, "binning") <- method
  attr(out, "freq_method") <- freq; attr(out, "coi") <- coi
  out
}

.locus_label <- function(l) { lab <- c(msp1 = "msp1", msp2 = "msp2", POLYA = "poly-α", polya = "poly-α", glurp = "glurp")
  ifelse(l %in% names(lab), lab[l], l) }

.diversity_table <- function(prep) {
  dv <- marker_diversity(prep)
  if (is.null(dv)) return(NULL)
  top <- ifelse(dv$family == "" & dv$top_family != dv$locus, paste(dv$top_family, dv$top_allele), dv$top_allele)
  mle <- identical(attr(dv, "freq_method"), "mle")
  d <- data.frame(Site = dv$site, Marker = .locus_label(dv$locus),
                  Family = ifelse(dv$family == "", ifelse(dv$locus %in% dv$locus[dv$family != ""], "All families", "–"), dv$family),
                  `Samples, n` = dv$n_samples, N = dv$n_detections, `Alleles, n` = dv$n_alleles,
                  He = .f(dv$he, 3), `Most common allele (bp)` = top, `Frequency of the most common allele` = .f(dv$top_freq, 2),
                  check.names = FALSE, stringsAsFactors = FALSE)
  names(d)[names(d) == "N"] <- if (mle) "Genomes (sum of COI), N" else "Allele detections, N"
  mk <- prep$markers
  tol <- .match_tol(mk)
  list(id = "t12", title = "Table 12. Diversity of the genotyping markers in day 0 samples, by site and allelic family", data = d, plain = TRUE,
       footnote = c("Day 0 samples with at least one allele detected; by site and for all sites together. For msp1 and msp2, the locus (all families, alleles of different families counted as different alleles) and each allelic family.",
                    if (mle)
                      paste0("Allele frequency: maximum likelihood accounting for the complexity of infection (COI; dcifer), with the COI of each sample from the ",
                             if (identical(attr(dv, "coi"), "highest")) "highest" else "second-highest",
                             " number of alleles across markers. He: expected heterozygosity corrected for sample size, N/(N \u2212 1) \u00d7 (1 \u2212 \u03a3p\u00b2), with N the sum of the COI of the samples typed.")
                    else "Allele frequency: samples in which the allele was detected divided by the allele detections in that marker or family (N; multiclonal samples contribute several detections). He: expected heterozygosity corrected for sample size, N/(N \u2212 1) \u00d7 (1 \u2212 \u03a3p\u00b2).",
                    paste0("Alleles defined as for ASTER: fragment sizes ", if (all(tol[mk$binning_method != "exact"] %in% 0, na.rm = TRUE)) "as reported (binned)" else
                             paste0("grouped within the matching tolerance (", if (identical(attr(dv, "binning"), "chained")) "chained" else "pairwise", " binning)"), ".")))
}

#' Allele-frequency pie charts by marker, allelic family and site
#'
#' One row per locus and, for msp1 and msp2, per allelic family; one column
#' per site and one for all sites. Frequencies as in [marker_diversity()].
#' @export
plot_allele_pies <- function(res) {
  dv <- marker_diversity(res)
  if (is.null(dv)) return(NULL)
  fr <- attr(dv, "freq")
  unit_lab <- function(l, f) ifelse(f == "", ifelse(l %in% dv$locus[dv$family != ""], paste0(.locus_label(l), "\n(all families)"), .locus_label(l)), f)
  ord <- unique(unit_lab(dv$locus, dv$family))
  fr$unit <- factor(unit_lab(fr$locus, fr$family), levels = ord)
  sites <- unique(dv$site)
  fr$site <- factor(fr$site, levels = sites)
  # colours: one hue per allelic family, lighter to darker by allele size; the same allele has the same colour in every pie
  hues <- c(K1 = "#1b9e77", MAD20 = "#d95f02", RO33 = "#7570b3", FC27 = "#e7298a", IC = "#66a61e", `3D7` = "#66a61e")
  keys <- unique(fr[, c("locus", "allele_family", "allele", "size")])
  keys <- keys[order(keys$locus, keys$allele_family, keys$size), ]
  keys$col <- NA_character_
  for (k in unique(paste(keys$locus, keys$allele_family))) {
    i <- which(paste(keys$locus, keys$allele_family) == k)
    au <- keys$allele[i]
    if (keys$allele_family[i[1]] %in% names(hues)) {
      base <- hues[[keys$allele_family[i[1]]]]
      keys$col[i] <- grDevices::colorRampPalette(c(grDevices::adjustcolor(base, 0.25), base, "#1a1a1a"))(max(3, length(au) + 2))[seq_along(au) + 1]
    } else keys$col[i] <- grDevices::hcl.colors(max(2, length(au)), "viridis")[seq_along(au)]
  }
  keys$key <- paste(keys$locus, keys$allele)
  fr$key <- factor(paste(fr$locus, fr$allele), levels = keys$key)
  fr <- fr[order(fr$unit, fr$site, fr$key), ]
  n_lab <- dv; n_lab$unit <- factor(unit_lab(dv$locus, dv$family), levels = ord); n_lab$site <- factor(n_lab$site, levels = sites)
  p <- ggplot2::ggplot(fr, ggplot2::aes(x = 1, y = freq, fill = key)) +
    ggplot2::geom_col(width = 1, colour = "white", linewidth = 0.15) +
    ggplot2::coord_polar(theta = "y") +
    ggplot2::facet_grid(unit ~ site, switch = "y") +
    ggplot2::scale_fill_manual(values = stats::setNames(keys$col, keys$key), guide = "none") +
    ggplot2::geom_text(data = n_lab, ggplot2::aes(x = 1.75, y = 0, label = paste0("n = ", n_samples, "; ", n_alleles, " alleles; He ", .f(he, 2))),
                       inherit.aes = FALSE, size = 2.3, vjust = 0) +
    ggplot2::labs(title = "Allele frequencies of the genotyping markers in day 0 samples", x = NULL, y = NULL,
                  caption = paste0("Allele frequencies: ",
                                   if (identical(attr(dv, "freq_method"), "mle")) paste0("maximum likelihood accounting for COI (", if (identical(attr(dv, "coi"), "highest")) "highest" else "second-highest", " allele count)") else "detection-based",
                                   ". msp1 and msp2: one colour per allelic family, darker for larger fragments; other markers: colours by fragment size.")) +
    ggplot2::theme_void(base_size = 10) +
    ggplot2::theme(strip.text = ggplot2::element_text(face = "bold"), strip.text.y.left = ggplot2::element_text(angle = 0),
                   strip.text.x = ggplot2::element_text(face = "bold", margin = ggplot2::margin(4, 0, 6, 0)),
                   strip.clip = "off", plot.margin = ggplot2::margin(8, 5, 5, 5),
                   plot.title = ggplot2::element_text(face = "bold", size = 11), plot.caption = ggplot2::element_text(size = 8, hjust = 0),
                   plot.background = ggplot2::element_rect(fill = "white", colour = NA))
  .tr_plot(p, res$settings$output_lang)
}

# Width and height (in) of the pie chart figure
.pies_size <- function(dv) {
  nu <- nrow(unique(dv[, c("locus", "family")])); ns <- length(unique(dv$site))
  c(max(6, 1.9 * ns + 1.4), 1.6 * nu + 1)
}

#' Heatmap of each recurrence's classification under the four methods
#'
#' Rows: recurrences grouped by arm; columns: WHO 2/3, WHO 3/3, MalReBay and
#' ASTER. Deterministic calls are shown as R (1) or NI (0); probabilistic
#' methods as P(R). Indeterminate calls are grey.
#' @export
plot_method_heatmap <- function(res) {
  rt <- res$recurrences
  if (is.null(rt) || !nrow(rt)) return(NULL)
  labs <- method_labels(res)
  cols <- list()
  for (k in c("who_2of3", "who_3of3")) if (k %in% names(rt)) cols[[labs[[k]]]] <- list(p = call_to_p(rt[[k]]), txt = ifelse(is.na(rt[[k]]), "", ifelse(rt[[k]] == "IND", "IND", rt[[k]])))
  if ("malrebay_p" %in% names(rt)) cols[[labs[["malrebay"]]]] <- list(p = rt$malrebay_p, txt = .f(rt$malrebay_p, 2))
  if ("aster_p" %in% names(rt)) cols[[labs[["aster"]]]] <- list(p = rt$aster_p, txt = .f(rt$aster_p, 2))
  if (!length(cols)) return(NULL)
  d <- do.call(rbind, lapply(names(cols), function(m) data.frame(id = rt$id, arm = rt$arm, method = m, p = cols[[m]]$p,
                                                                   txt = cols[[m]]$txt, stringsAsFactors = FALSE)))
  d$txt[d$txt == "–"] <- ""
  d$method <- factor(d$method, levels = names(cols))
  ord <- rt$id[order(rt$arm, rt$id)]
  d$id <- factor(d$id, levels = rev(ord))
  p <- ggplot2::ggplot(d, ggplot2::aes(method, id, fill = p)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.4) +
    ggplot2::geom_text(ggplot2::aes(label = txt, colour = !is.na(p) & p > 0.6), size = 2.3, show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "black")) +
    ggplot2::scale_fill_gradient(low = "#F2F2F2", high = "#8C1C1C", limits = c(0, 1), na.value = "#BDBDBD",
                                 name = "P(recrudescence)") +
    ggplot2::facet_grid(arm ~ ., scales = "free_y", space = "free_y") +
    ggplot2::scale_x_discrete(position = "top", labels = function(x) gsub(" (match|\\()", "\n\\1", x)) +
    ggplot2::labs(title = "Classification of each recurrence by method", x = NULL, y = NULL,
                  caption = "Deterministic calls: R = 1, NI = 0, IND (indeterminate) grey.\nProbabilistic methods: posterior probability of recrudescence.") +
    .theme_tes() + ggplot2::theme(axis.text.y = ggplot2::element_text(size = 6), strip.text.y = ggplot2::element_text(angle = 0),
                                  axis.line = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank())
  .tr_plot(p, res$settings$output_lang)
}
