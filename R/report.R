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
  arms <- arm_order(res$who, res$drugs)
  for (t in res$tables) .write_table_sheet(wb, substr(t$id, 1, 31), t, arms)
  add("efficacy_primary", res$efficacy$primary, "Efficacy (primary outcome), numeric")
  if (!is.null(res$efficacy$secondary)) add("efficacy_secondary", res$efficacy$secondary, "Efficacy (secondary outcome: ETF + LCF), numeric")
  pat <- merge(res$who, res$base[, setdiff(names(res$base), c("sex"))], by = "id", all.x = TRUE)
  add("patients", pat, "One row per patient: WHO classification and baseline variables")
  if (!is.null(res$recurrences) && nrow(res$recurrences)) add("recurrences", res$recurrences, "One row per late treatment failure")
  if (!is.null(res$malrebay$convergence)) add("malrebay_convergence", res$malrebay$convergence)
  if (!is.null(res$aster$params)) add("aster_parameters", aster_params_table(res$aster))
  if (nrow(res$issues)) add("data_issues", res$issues)
  add("outlier_summary", outlier_summary(res$base, res$settings$limits))
  ol <- outlier_list(res$base); if (nrow(ol)) add("outliers", ol)
  add("settings", settings_table(res))
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}

#' Settings as a two-column table
#' @export
settings_table <- function(res) {
  s <- res$settings
  out <- data.frame(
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
  v <- classifier_versions()
  v <- v[v$installed, ]
  if (nrow(v)) out <- rbind(out, data.frame(setting = paste(v$package, "version"),
                                            value = paste0(v$version, ifelse(is.na(v$commit), "", paste0(" (commit ", substr(v$commit, 1, 7), ")"))),
                                            stringsAsFactors = FALSE))
  out
}

#' Render the analysis report
#'
#' @param format "html" or "docx"
#' @export
render_report <- function(res, path, format = c("html", "docx"), title = NULL) {
  if (is.null(title)) title <- if (identical(res$settings$output_lang, "pt")) "Estudo de efic\u00e1cia terap\u00eautica: resultados" else "Therapeutic efficacy study: results"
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

# KM figure height: about 3.8 inches per row of drug panels (two panels per row)
.km_height <- function(res) 1.4 + 3.8 * ceiling(length(unique(res$who$drug)) / 2)

#' All figures of a results object
#' @param titles FALSE removes the titles and captions, for manuscripts where they are in the legends
#' @return named list of list(plot, width, height) (inches)
#' @export
all_figures <- function(res, titles = TRUE) {
  f <- list()
  add <- function(name, p, w = 8, h = 5) if (!is.null(p))
    f[[name]] <<- list(plot = if (isTRUE(titles)) p else .strip_plot_titles(p), width = w, height = h)
  kh <- .km_height(res)
  add("km_uncorrected", plot_km(res, "uncorrected"), 9, kh)
  for (m in names(res$methods)) add(paste0("km_", m), plot_km(res, m), 9, kh)
  add("forest_km", plot_forest(res, "KM"), 8, 6)
  add("forest_pp", plot_forest(res, "PP"), 8, 6)
  add("recurrence_probabilities", plot_probabilities(res), 8, 9)
  add("method_heatmap", plot_method_heatmap(res), 7, max(4, 1.2 + 0.16 * NROW(res$recurrences)))
  # NULL without genotypes, or if maximum-likelihood frequencies are set and dcifer is missing
  dv <- tryCatch(marker_diversity(res), error = function(e) NULL)
  if (!is.null(dv)) {
    wh <- .pies_size(dv)
    add("allele_frequencies", plot_allele_pies(res), wh[1], wh[2])
  }
  if (!is.null(conc_data(res))) {
    add("concentration_outcome", plot_concentration(res, "outcome"), 6, 4.5)
    add("concentration_outcome_genotyped", plot_concentration(res, "outcome_geno"), 7, 4.5)
    add("concentration_outcome_genotyped_all_sites", plot_concentration(res, "outcome_geno", panels = "all"), 5, 4.5)
    add("concentration_outcome_genotyped_by_site", plot_concentration(res, "outcome_geno", panels = "sites"), 7, 4.5)
    add("concentration_site", plot_concentration(res, "site"), 6, 4.5)
    add("concentration_failure_models", plot_conc_failure(res), 8, 4)
  }
  add("plausibility_checks", plot_outliers(res$base, res$settings$limits, res$settings$output_lang), 10, 3.5)
  f
}

#' Save one figure as PDF (vector, for publication) or PNG
#' @export
save_figure <- function(plot, path, width = 8, height = 5, format = tools::file_ext(path), dpi = 300) {
  if (tolower(format) == "pdf") {
    dev <- if (isTRUE(capabilities("cairo"))) grDevices::cairo_pdf else grDevices::pdf
    ggplot2::ggsave(path, plot, width = width, height = height, device = dev)
  } else {
    ggplot2::ggsave(path, plot, width = width, height = height, dpi = dpi)
  }
  invisible(path)
}

#' Save all figures (PDF and/or PNG) in a zip archive
#' @param formats "pdf" (vector, for publication) and/or "png"
#' @param titles FALSE removes the titles and captions
#' @export
export_figures <- function(res, path, formats = c("pdf", "png"), titles = TRUE) {
  dir <- tempfile("figs_"); dir.create(dir)
  for (nm in names(f <- all_figures(res, titles))) for (fmt in formats) {
    save_figure(f[[nm]]$plot, file.path(dir, paste0(nm, ".", fmt)), f[[nm]]$width, f[[nm]]$height, fmt)
  }
  files <- list.files(dir, full.names = TRUE)
  old <- setwd(dir); on.exit(setwd(old))
  utils::zip(path, basename(files), flags = "-q")
  invisible(path)
}

# Formatted worksheet for one report table (title, header, row groups, footnotes)
.write_table_sheet <- function(wb, sheet, tab, arms = NULL) {
  openxlsx::addWorksheet(wb, sheet, gridLines = FALSE)
  d <- tab$data
  grouped <- "row" %in% names(d) && !isTRUE(tab$plain)
  if (grouped) {
    arm_cols <- setdiff(names(d), c("group", "row"))
    hdr <- c("", if (!is.null(arms)) .col_labels(arm_cols, arms) else sub(" - ", "\n", arm_cols))
    body <- list(); grp_rows <- integer()
    groups <- if ("group" %in% names(d)) unique(d$group) else NA
    for (g in groups) {
      x <- if (is.na(g)) d else d[d$group == g, ]
      if (!is.na(g)) { body[[length(body) + 1]] <- c(g, rep("", length(arm_cols))); grp_rows <- c(grp_rows, length(body)) }
      for (i in seq_len(nrow(x))) body[[length(body) + 1]] <- c(x$row[i], unlist(x[i, arm_cols]))
    }
    m <- as.data.frame(do.call(rbind, body), stringsAsFactors = FALSE)
  } else {
    hdr <- names(d); m <- d; m[] <- lapply(m, as.character); grp_rows <- integer()
  }
  names(m) <- make.unique(hdr)
  nc <- ncol(m)
  openxlsx::writeData(wb, sheet, tab$title, startRow = 1, startCol = 1)
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(textDecoration = "bold", fontSize = 11), rows = 1, cols = 1)
  openxlsx::writeData(wb, sheet, as.data.frame(t(hdr)), startRow = 3, colNames = FALSE)
  openxlsx::writeData(wb, sheet, m, startRow = 4, colNames = FALSE)
  last <- 3 + nrow(m)
  font <- "Arial"
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(fontName = font, fontSize = 9, textDecoration = "bold", fgFill = "#1a1a1a",
                                                      fontColour = "white", halign = "center", valign = "center", wrapText = TRUE,
                                                      border = "TopBottom", borderColour = "#1a1a1a"),
                     rows = 3, cols = seq_len(nc), gridExpand = TRUE)
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(fontName = font, fontSize = 9, halign = "center", valign = "center", wrapText = TRUE,
                                                      border = "bottom", borderColour = "#CCCCCC"),
                     rows = 4:last, cols = seq_len(nc), gridExpand = TRUE)
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(fontName = font, fontSize = 9, halign = "left", valign = "center", wrapText = TRUE,
                                                      textDecoration = if (grouped) "bold" else NULL, border = "bottom", borderColour = "#CCCCCC"),
                     rows = 4:last, cols = 1, gridExpand = TRUE)
  for (r in grp_rows) {
    openxlsx::mergeCells(wb, sheet, cols = seq_len(nc), rows = 3 + r)
    openxlsx::addStyle(wb, sheet, openxlsx::createStyle(fontName = font, fontSize = 9, textDecoration = "bold", fgFill = "#E6E6E6",
                                                        halign = "left"), rows = 3 + r, cols = seq_len(nc), gridExpand = TRUE)
  }
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(border = "bottom", borderColour = "#1a1a1a"), rows = last, cols = seq_len(nc),
                     gridExpand = TRUE, stack = TRUE)
  if (length(tab$footnote)) {
    openxlsx::writeData(wb, sheet, data.frame(tab$footnote), startRow = last + 2, colNames = FALSE)
    openxlsx::addStyle(wb, sheet, openxlsx::createStyle(fontName = font, fontSize = 8, textDecoration = "italic"),
                       rows = last + 1 + seq_along(tab$footnote), cols = 1)
  }
  openxlsx::setColWidths(wb, sheet, cols = 1, widths = if (grouped) 38 else 24)
  if (nc > 1) openxlsx::setColWidths(wb, sheet, cols = 2:nc, widths = 18)
  invisible(wb)
}

#' Export one table: Excel (formatted, ready to paste into documents), Word, PNG or PDF
#' @param width width of PNG/PDF images in inches (6.5 = text width of a portrait
#'   Letter/A4 page with default margins; 9 = landscape)
#' @export
export_table <- function(tab, path, arms = NULL, width = 6.5) {
  ext <- tolower(tools::file_ext(path))
  if (ext %in% c("png", "pdf")) {
    # images are drawn at the text width of the page, so that pasting them into a
    # document does not shrink the font; the title goes into the table
    if (ext == "pdf") tab <- .pdf_safe_tab(tab)
    ft <- table_flextable_fixed(tab, arms, width = width)
    return(.save_table_image(ft, path, width))
  }
  if (ext == "docx") {
    ft <- tes_flextable(tab, arms, width = 9)
    flextable::save_as_docx(ft, path = path, pr_section = officer::prop_section(
      page_size = officer::page_size(orient = "landscape")))
  } else {
    wb <- openxlsx::createWorkbook()
    .write_table_sheet(wb, substr(tab$id, 1, 31), tab, arms)
    openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  }
  invisible(path)
}

#' All tables in one Word document (landscape), ready to paste into manuscripts
#' @export
export_tables_docx <- function(res, path) {
  arms <- arm_order(res$who, res$drugs)
  doc <- officer::read_docx()
  doc <- officer::body_set_default_section(doc, officer::prop_section(page_size = officer::page_size(orient = "landscape")))
  for (t in res$tables) {
    doc <- flextable::body_add_flextable(doc, tes_flextable(t, arms, width = 9))
    doc <- officer::body_add_par(doc, "")
  }
  print(doc, target = path)
  invisible(path)
}

#' ASTER parameters by allele-frequency group
#' @export
aster_params_table <- function(aster) {
  pr <- aster$params
  data.frame(group = names(pr), day0_samples = sapply(pr, `[[`, "n_day0"),
             new_infections_added = sapply(pr, `[[`, "n_new_infections_added"),
             loci = sapply(pr, `[[`, "n_loci"), mean_coi_day0 = sapply(pr, `[[`, "mean_coi_day0"),
             background_relatedness = sapply(pr, `[[`, "rbg"),
             relatedness_estimated = sapply(pr, `[[`, "rbg_estimated"), row.names = NULL)
}
