# Exports: Excel tables, per-patient data, HTML/Word report, figures.

#' Write all tables and patient-level results to an Excel workbook
#' @export
export_xlsx <- function(res, path) {
  wb <- openxlsx::createWorkbook()
  hs <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#1a1a1a", fontColour = "white", wrapText = TRUE)
  add <- function(name, df, note = NULL) {
    name <- substr(gsub("[\\[\\]\\*\\?/\\\\:]", "", name), 1, 31)
    openxlsx::addWorksheet(wb, name)
    r <- 1
    if (!is.null(note)) { openxlsx::writeData(wb, name, note, startRow = 1); r <- 1 + length(note) + 1 }
    openxlsx::writeData(wb, name, df, startRow = r, headerStyle = hs)
    openxlsx::setColWidths(wb, name, cols = seq_len(ncol(df)), widths = "auto")
  }
  for (t in res$tables) {
    d <- t$data
    names(d)[names(d) == "row"] <- ""
    add(t$id, d, c(t$title, t$footnote))
  }
  add("efficacy_primary", res$efficacy$primary, "Efficacy (primary outcome), numeric")
  add("efficacy_secondary", res$efficacy$secondary, "Efficacy (secondary outcome: ETF + LCF), numeric")
  pat <- merge(res$who, res$base[, setdiff(names(res$base), c("sex"))], by = "id", all.x = TRUE)
  add("patients", pat, "One row per patient: WHO classification and baseline variables")
  if (!is.null(res$recurrences) && nrow(res$recurrences)) add("recurrences", res$recurrences, "One row per late treatment failure")
  if (!is.null(res$malrebay$convergence)) add("malrebay_convergence", res$malrebay$convergence)
  if (nrow(res$issues)) add("data_issues", res$issues)
  add("settings", settings_table(res))
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}

#' Settings as a two-column table
#' @export
settings_table <- function(res) {
  s <- res$settings
  data.frame(
    setting = c("Package version", "Early failure day (failure without genotyping before)", "Indeterminate recurrences in KM",
                "Allele frequencies", "Monte Carlo draws", "Primary classification method", "Probability threshold for display",
                "MalReBay MCMC", "ASTER detection probability", "ASTER prior / posterior", "Plausibility limits",
                "Day 7 concentration: drug / analyte / threshold / LLOQ", "MalReBay run", "ASTER run"),
    value = c(as.character(utils::packageVersion("TESefficacy")), s$early_day, s$ind, s$group, s$n_draws,
              method_labels(res)[[s$primary_method]], s$prob_threshold,
              paste(names(s$mcmc), unlist(s$mcmc), sep = "=", collapse = "; "),
              paste0("breaks ", paste(s$pdet$breaks, collapse = ","), "; P(miss) ", paste(s$pdet$pmiss, collapse = ",")),
              paste0(s$aster_prior, " / ", s$aster_posterior),
              paste(names(s$limits), unlist(s$limits), sep = "=", collapse = "; "),
              paste(paste(s$conc_drug, collapse = ","), s$conc_name, paste(s$conc_threshold, s$conc_unit), s$conc_lloq, sep = " / "),
              !is.null(res$malrebay), !is.null(res$aster)),
    stringsAsFactors = FALSE)
}

#' Render the analysis report
#'
#' @param format "html" or "docx"
#' @export
render_report <- function(res, path, format = c("html", "docx"), title = "Therapeutic efficacy study: results") {
  format <- match.arg(format)
  old_ctype <- Sys.getlocale("LC_CTYPE")
  if (!l10n_info()$`UTF-8`) {
    suppressWarnings(try(Sys.setlocale("LC_CTYPE", "C.UTF-8"), silent = TRUE))
    on.exit(suppressWarnings(Sys.setlocale("LC_CTYPE", old_ctype)), add = TRUE)
  }
  tmpdir <- tempfile("report_"); dir.create(tmpdir)
  rds <- file.path(tmpdir, "res.rds"); saveRDS(res, rds)
  rmd <- file.path(tmpdir, "report.Rmd")
  file.copy(system.file("report", "report.Rmd", package = "TESefficacy"), rmd)
  fmt <- if (format == "html") rmarkdown::html_document(theme = "flatly", toc = TRUE, self_contained = TRUE) else
    rmarkdown::word_document()
  out <- rmarkdown::render(rmd, output_format = fmt, output_dir = tmpdir, quiet = TRUE,
                           params = list(res_path = rds, title = title), envir = new.env())
  file.copy(out, path, overwrite = TRUE)
  invisible(path)
}

#' Save all figures as PNG files in a zip archive
#' @export
export_figures <- function(res, path) {
  dir <- tempfile("figs_"); dir.create(dir)
  save <- function(p, name, w = 8, h = 5) if (!is.null(p)) ggplot2::ggsave(file.path(dir, paste0(name, ".png")), p, width = w, height = h, dpi = 200)
  save(plot_km(res, "uncorrected"), "km_uncorrected")
  for (m in names(res$methods)) save(plot_km(res, m), paste0("km_", m))
  save(plot_forest(res, "KM"), "forest_km", 8, 6)
  save(plot_forest(res, "PP"), "forest_pp", 8, 6)
  save(plot_probabilities(res), "recurrence_probabilities", 8, 9)
  if (!is.null(conc_data(res))) {
    save(plot_concentration(res, "outcome"), "concentration_outcome", 6, 4.5)
    save(plot_concentration(res, "site"), "concentration_site", 6, 4.5)
  }
  files <- list.files(dir, full.names = TRUE)
  old <- setwd(dir); on.exit(setwd(old))
  utils::zip(path, basename(files), flags = "-q")
  invisible(path)
}
