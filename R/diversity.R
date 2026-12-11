# Marker diversity of day 0 infections, and a per-recurrence summary of the
# classification methods.

#' Marker diversity by site
#'
#' From the day 0 samples with at least one allele, per locus (msp1, msp2,
#' poly-alpha, ...) and site: number of samples typed at the locus, number of
#' distinct alleles, expected heterozygosity corrected for sample size
#' (He = n / (n - 1) * (1 - sum p^2), n = samples typed) and the frequency of
#' the most common allele. Alleles are defined as for ASTER
#' ([bin_alleles()], `settings$aster_binning`); msp1 and msp2 families are
#' pooled per locus. Allele frequencies are prevalence-based: the share of
#' all allele detections at the locus (each allele counted once per sample).
#' @return data frame; attribute `freq` holds the allele frequencies
#' @export
marker_diversity <- function(prep, group = c("site", "pooled")) {
  group <- match.arg(group)
  g <- prep$geno
  if (is.null(g) || is.null(g$alleles) || !nrow(g$alleles)) return(NULL)
  method <- if (is.null(prep$settings$aster_binning)) "pairwise" else prep$settings$aster_binning
  al <- bin_alleles(g$alleles, prep$markers, method)
  al <- al[al$day == 0 & al$id %in% prep$who$id, , drop = FALSE]
  if (!nrow(al)) return(NULL)
  al$site <- if (group == "site") prep$who$site[match(al$id, prep$who$id)] else "All"
  al <- unique(al[, c("id", "site", "locus", "marker", "allele")])
  loci <- unique(al$locus); loci <- loci[order(match(loci, c("msp1", "msp2")), loci)]
  rows <- list(); fr <- list()
  for (si in sort(unique(al$site))) for (l in loci) {
    x <- al[al$site == si & al$locus == l, ]
    n <- length(unique(x$id))
    if (!n) next
    tb <- sort(table(x$allele), decreasing = TRUE)
    p <- as.vector(tb) / sum(tb)
    he <- if (n > 1) n / (n - 1) * (1 - sum(p^2)) else NA_real_
    rows[[length(rows) + 1]] <- data.frame(site = si, locus = l, n_samples = n, n_alleles = length(tb),
                                           he = he, top_allele = sub("^[^_]+_", "", names(tb)[1]),
                                           top_family = x$marker[match(names(tb)[1], x$allele)],
                                           top_freq = p[1], stringsAsFactors = FALSE)
    fam <- x$marker[match(names(tb), x$allele)]
    fr[[length(fr) + 1]] <- data.frame(site = si, locus = l, family = fam, allele = names(tb),
                                       size = suppressWarnings(as.numeric(sub("_[0-9]+$", "", sub("^[^_]+_", "", names(tb))))),
                                       n = as.vector(tb), freq = p, stringsAsFactors = FALSE)
  }
  if (!length(rows)) return(NULL)
  out <- do.call(rbind, rows)
  attr(out, "freq") <- do.call(rbind, fr)
  attr(out, "binning") <- method
  out
}

.diversity_table <- function(prep) {
  dv <- marker_diversity(prep)
  if (is.null(dv)) return(NULL)
  lab <- c(msp1 = "msp1", msp2 = "msp2", POLYA = "poly-α", polya = "poly-α")
  loc <- ifelse(dv$locus %in% names(lab), lab[dv$locus], dv$locus)
  top <- ifelse(dv$locus %in% c("msp1", "msp2") & dv$top_family != dv$locus, paste(dv$top_family, dv$top_allele), dv$top_allele)
  d <- data.frame(Site = dv$site, Marker = loc, `Samples, n` = dv$n_samples, `Alleles, n` = dv$n_alleles,
                  He = .f(dv$he, 3), `Most common allele (bp)` = top, `Frequency of the most common allele` = .f(dv$top_freq, 2),
                  check.names = FALSE, stringsAsFactors = FALSE)
  mk <- prep$markers
  tol <- .match_tol(mk)
  list(id = "t12", title = "Table 12. Diversity of the genotyping markers in day 0 samples, by site", data = d, plain = TRUE,
       footnote = c("Day 0 samples with at least one allele detected. He: expected heterozygosity corrected for sample size, n/(n − 1) × (1 − Σp²), with n the number of samples typed at the marker and p the allele frequencies.",
                    paste0("Allele frequencies: share of the allele detections at the marker (each allele counted once per sample); msp1 and msp2 allelic families pooled per marker (alleles named by family and size). ",
                           "Alleles defined as for ASTER: fragment sizes ", if (all(tol[mk$binning_method != "exact"] %in% 0, na.rm = TRUE)) "as reported (binned)" else
                             paste0("grouped within the matching tolerance (", if (identical(attr(dv, "binning"), "chained")) "chained" else "pairwise", " binning)"), ".")))
}

#' Allele-frequency pie charts by marker and site
#' @export
plot_allele_pies <- function(res) {
  dv <- marker_diversity(res)
  if (is.null(dv)) return(NULL)
  fr <- attr(dv, "freq")
  lab <- c(msp1 = "msp1", msp2 = "msp2", POLYA = "poly-α", polya = "poly-α")
  fr$marker <- factor(ifelse(fr$locus %in% names(lab), lab[fr$locus], fr$locus), levels = unique(ifelse(dv$locus %in% names(lab), lab[dv$locus], dv$locus)))
  # colours: one hue per allelic family, lighter to darker by allele size
  hues <- c(K1 = "#1b9e77", MAD20 = "#d95f02", RO33 = "#7570b3", FC27 = "#e7298a", IC = "#66a61e", `3D7` = "#66a61e")
  fr <- fr[order(fr$locus, fr$family, fr$size), ]
  fr$col <- NA_character_
  for (k in unique(paste(fr$locus, fr$family))) {
    i <- which(paste(fr$locus, fr$family) == k)
    au <- unique(fr$allele[i])
    if (fr$family[i[1]] %in% names(hues)) {
      base <- hues[[fr$family[i[1]]]]
      ramp <- grDevices::colorRampPalette(c(grDevices::adjustcolor(base, 0.25), base, "#1a1a1a"))(max(3, length(au) + 2))
      fr$col[i] <- ramp[match(fr$allele[i], au) + 1]
    } else {
      # other markers (e.g. poly-alpha): a sequential palette by allele size
      fr$col[i] <- grDevices::hcl.colors(max(2, length(au)), "viridis")[match(fr$allele[i], au)]
    }
  }
  fr$key <- paste(fr$locus, fr$allele)
  fr$key <- factor(fr$key, levels = unique(fr$key))
  n_lab <- dv; n_lab$marker <- factor(ifelse(dv$locus %in% names(lab), lab[dv$locus], dv$locus), levels = levels(fr$marker))
  p <- ggplot2::ggplot(fr, ggplot2::aes(x = 1, y = freq, fill = key)) +
    ggplot2::geom_col(width = 1, colour = "white", linewidth = 0.15) +
    ggplot2::coord_polar(theta = "y") +
    ggplot2::facet_grid(marker ~ site, switch = "y") +
    ggplot2::scale_fill_manual(values = stats::setNames(fr$col, fr$key), guide = "none") +
    ggplot2::geom_text(data = n_lab, ggplot2::aes(x = 1.75, y = 0, label = paste0("n = ", n_samples, "; ", n_alleles, " alleles")),
                       inherit.aes = FALSE, size = 2.6, vjust = 0) +
    ggplot2::labs(title = "Allele frequencies of the genotyping markers in day 0 samples", x = NULL, y = NULL,
                  caption = "msp1 and msp2: one colour per allelic family, darker for larger fragments; other markers: colours by fragment size.") +
    ggplot2::theme_void(base_size = 10) +
    ggplot2::theme(strip.text = ggplot2::element_text(face = "bold"), strip.text.y.left = ggplot2::element_text(angle = 0),
                   plot.title = ggplot2::element_text(face = "bold", size = 11), plot.caption = ggplot2::element_text(size = 8, hjust = 0),
                   plot.background = ggplot2::element_rect(fill = "white", colour = NA))
  .tr_plot(p, res$settings$output_lang)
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
