# Sensitivity analyses and checks behind the manuscript text, collected in one
# object for the app (Sensitivity tab) and for scripts.

#' ASTER sensitivity analyses
#'
#' Reruns ASTER (1) with the old allele definitions (matching within the marker
#' tolerances, chained bins) and (2) with the COI from the highest allele count,
#' and compares calls, P(R) and efficacy with the main analysis.
#' @param res result of [finalize_tes()] with ASTER run
#' @return list(old_vs_main, coi_highest), each from [compare_results()]
#' @export
aster_sensitivity <- function(res) {
  if (is.null(res$aster) || !aster_available()) return(NULL)
  old <- with_allele_matching(res, "tolerance")
  old$settings$aster_binning <- "chained"
  old$aster <- run_aster_prep(old)
  old$malrebay <- res$malrebay        # MalReBay bins the raw sizes itself: unchanged
  r_old <- finalize_tes(old)
  hi <- res
  hi[c("methods", "efficacy", "recurrences", "tables")] <- NULL
  hi$settings$aster_coi <- "highest"
  hi$aster <- run_aster_prep(hi)
  r_hi <- finalize_tes(hi)
  list(old_vs_main = compare_results(r_old, res, labels = c("old", "main")),
       coi_highest = compare_results(res, r_hi, labels = c("second", "highest")),
       widest_old = old$aster$binning$widest, widest_main = res$aster$binning$widest)
}

#' Sensitivity analyses and checks
#'
#' Allele sizes (binned or raw, off-grid sizes, bins per family), match counting
#' under several tolerances, day 7 concentration below the LLOQ (checks and
#' sensitivity) and, with `aster = TRUE`, the ASTER reruns of
#' [aster_sensitivity()].
#' @param ids patient IDs whose per-locus calls are shown first (e.g. c("ZL23-221", "ZL23-293"))
#' @param lloq LLOQ for the concentration checks (default `settings$conc_lloq`)
#' @return named list of results; [export_sensitivity()] writes them to Excel
#' @export
sensitivity_analyses <- function(res, ids = NULL, lloq = res$settings$conc_lloq, aster = FALSE) {
  out <- list()
  if (!is.null(res$geno) && !is.null(res$geno$alleles)) {
    out$size_check <- allele_size_check(res$geno, res$markers)
    out$off_grid <- allele_grid_check(res$geno, res$markers)
    out$grid_offsets <- attr(out$off_grid, "offsets")
    out$snapped <- attr(res$geno, "snapped")
    out$allele_bins <- allele_bin_summary(res$geno, res$markers)
    out$matching <- tryCatch(matching_sensitivity(res, ids = ids), error = function(e) NULL)
  }
  if (!is.null(res$conc) && nrow(res$conc)) {
    out$blq_checks <- conc_blq_checks(res, lloq = lloq)
    if (!is.null(lloq) && !is.na(lloq)) out$blq <- tryCatch(conc_blq_sensitivity(res, lloq = lloq), error = function(e) NULL)
  }
  if (aster) out$aster <- aster_sensitivity(res)
  out
}

#' 2/3 and 3/3 efficacy under each matching variant, one column per variant
#' @param e the `efficacy` element of [matching_sensitivity()]
#' @export
matching_efficacy_wide <- function(e) {
  if (is.null(e) || !nrow(e)) return(NULL)
  e$cell <- paste0(.f(100 * e$est, 1), " (", .f(100 * e$lower, 1), "–", .f(100 * e$upper, 1), ")")
  w <- stats::reshape(e[, c("arm", "analysis", "method", "cell")], idvar = c("arm", "analysis"), timevar = "method", direction = "wide")
  names(w) <- sub("^cell\\.", "", names(w))
  w[order(w$analysis, w$arm), ]
}

#' Write the sensitivity analyses to an Excel workbook
#' @param sens result of [sensitivity_analyses()]
#' @export
export_sensitivity <- function(sens, file) {
  sh <- list()
  add <- function(name, x) if (!is.null(x) && is.data.frame(x) && nrow(x)) sh[[name]] <<- x
  add("size_check", sens$size_check); add("grid_offsets", sens$grid_offsets); add("off_grid_sizes", sens$off_grid); add("snapped_sizes", sens$snapped)
  add("allele_bins", sens$allele_bins)
  m <- sens$matching
  if (!is.null(m)) {
    add("matching_tolerances", m$tolerances); add("matching_detail", m$detail); add("matching_loci", m$loci)
    add("matching_pairs_changed", m$pairs[m$pairs$changed, , drop = FALSE]); add("matching_efficacy", matching_efficacy_wide(m$efficacy))
  }
  if (!is.null(sens$blq_checks)) { add("blq_summary", sens$blq_checks$summary); add("blq_values", sens$blq_checks$values) }
  if (!is.null(sens$blq)) { add("blq_n", sens$blq$n); add("blq_firth", sens$blq$firth); add("blq_tests", sens$blq$tests); add("blq_gmr", sens$blq$gmr)
    add("blq_by_outcome", sens$blq$by_outcome); add("blq_by_outcome_tests", sens$blq$by_outcome_tests) }
  a <- sens$aster
  if (!is.null(a)) {
    add("aster_old_recurrences", a$old_vs_main$recurrences); add("aster_old_efficacy", a$old_vs_main$efficacy)
    add("aster_coi_recurrences", a$coi_highest$recurrences); add("aster_coi_efficacy", a$coi_highest$efficacy)
    add("aster_widest_old", a$widest_old); add("aster_widest_main", a$widest_main)
  }
  if (!length(sh)) sh$note <- data.frame(note = "No sensitivity analyses available for these data.")
  names(sh) <- substr(names(sh), 1, 31)
  wb <- openxlsx::createWorkbook()
  hs <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#1a1a1a", fontColour = "white")
  for (n in names(sh)) {
    openxlsx::addWorksheet(wb, n)
    openxlsx::writeData(wb, n, sh[[n]], headerStyle = hs)
    openxlsx::setColWidths(wb, n, seq_len(ncol(sh[[n]])), "auto")
    openxlsx::freezePane(wb, n, firstRow = TRUE)
  }
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  invisible(file)
}
