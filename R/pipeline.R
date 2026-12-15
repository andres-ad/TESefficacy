# Analysis pipeline shared by the app, the report and scripts.

#' Default analysis settings
#' @export
default_settings <- function() {
  list(
    output_lang = "en",         # language of tables, figures and report: "en" or "pt"
    early_day = 7,              # late failures before this day: failure without genotyping
    ind = "exclude",            # indeterminate recurrences in KM: "exclude" or "censor"
    match_strict_pct = 98,      # panels with > 6 loci: strict rule, % of loci typed in both samples that match
    match_loose_pct = 95,       # panels with > 6 loci: loose rule
    match_min_typed_pct = 50,   # panels with > 6 loci: minimum % of loci typed in both samples (otherwise indeterminate)
    amp_allele_col = "pseudocigar_masked",
    t1_rows = c("LFU", "WTH", "VIO", "SPP"),  # Table 1: exclusion rows shown
    t1_group = character(),     # Table 1: exclusion codes added up in one "Withdrawn" row (e.g. c("WTH", "VIO", "SPP"))
    t2_tests = "columns",       # Table 2: p-values between sites and between arms of a site: "columns", "footnote" or "none"
    t2_compare = c("sites", "arms"), # Table 2 comparisons: "sites" (all arms of a site together), "sites_drug" (between sites, arms of t2_site_drug only) and/or "arms" (within each site)
    t2_site_drug = "AL",        # Table 2: drug of the "sites_drug" comparison
    t2_site_expected = character(), # Table 2: rows whose differences between sites are expected from the design; p < 0.05 marked "*"
    t2_site_expected_note = NULL,   # Table 2: footnote for "*" (text, or c(en = , pt = ))
    p_adjust = "none",          # Table 2: multiple-testing correction across its tests: "none", "holm", "BH", "bonferroni"
    conc_outcome_adjust = "BH", # Table 10g / Figure 2: correction of the comparisons within each site
    site_info = NULL,           # Table 2: optional site rows (read_site_info(): transmission stratum, incidence, age eligibility)
    t3_days = c(2, 3),          # Table 3: days reported
    t4_ind_reasons = FALSE,     # Table 4: break down indeterminate recurrences by reason
    secondary_outcome = FALSE,  # efficacy against clinical failure (ETF + LCF; Table 7)
    group = "site",             # allele frequencies: "site", "arm" or "pooled"
    allele_matching = "auto",   # match counting: "auto" (exact when sizes are binned), "exact" or "tolerance"
    snap_alleles = FALSE,       # move sizes within snap_window bp of the snap_step grid to the known allele (all methods)
    snap_step = 3, snap_window = 1.5,
    aster_binning = "pairwise", # alleles for ASTER and diversity: "pairwise" (bin never wider than the tolerance) or "chained"
    aster_coi = "second",       # ASTER COI: "second" (second-highest allele count) or "highest"
    aster_freq = "mle",         # ASTER allele frequencies: "mle" (dcifer maximum likelihood, accounting for COI) or "detection"
    diversity_freq = "detection", # marker diversity (Table S4, pies): "detection" or "mle"
    diversity_coi = "second",   # marker diversity with "mle": COI rule ("second" or "highest")
    n_draws = 1000,             # Monte Carlo draws for probabilistic methods
    primary_method = "who_2of3",# method used in outcome tables and secondary outcome
    prob_threshold = 0.5,       # threshold to display probabilistic calls as R/NI
    limits = default_limits(),
    mcmc = list(n_chains = 3, iter = 1000, burn_in_frac = 0.25, random_seed = 42, adapt_delta = 0.85),
    pdet = default_pdet(),
    aster_prior = 0.5,
    aster_posterior = "empirical",
    aster_add_new = "auto",     # add clear new infections to allele frequencies: "auto", "always", "never"
    aster_min_d0 = 30,          # "auto": add them when a group has fewer day 0 samples than this
    conc_drug = "AL",           # arms with day 7 drug concentrations
    conc_name = "lumefantrine", # analyte name used in tables and figures
    conc_unit = "\u00b5g/mL",
    conc_threshold = 0.2,       # threshold in conc_unit (NA = no threshold analysis)
    conc_lloq = NA,             # assay LLOQ in conc_unit (e.g. 0.0391 \u00b5g/mL)
    conc_blq = "auto",          # values below the LLOQ: "auto" (LLOQ/2 when the LLOQ is set), "none", "impute", "upper", "lower", "exclude"
    conc_blq_lower = 0.1,       # lower-bound substitution for BLQ values, as a fraction of the LLOQ (sensitivity analysis)
    conc_adjust = c(unc = "full", cor = "single", new = "single"),  # Firth models: "full", "single" (one covariate at a time) or "none"
    conc_mvr_pop = "acpr",      # multivariable model: "acpr" (ACPR only) or "all" (adjusted for outcome)
    conc_covariates = c("dose", "waz", "age")  # also available: "sex"
  )
}

#' Prepare clinical and genotype data (no Bayesian/ASTER runs)
#'
#' @param clin_res,geno_res,conc_res outputs of the read_* functions
#' @param markers marker table; NULL = markers of the genotype file
#' @return list with clin, who, base, pairs, match, geno, conc, drugs, bands, markers, settings, issues
#' @export
prepare_tes <- function(clin_res, geno_res = NULL, conc_res = NULL, drugs = default_drugs(),
                        bands = default_dosing_bands(), markers = NULL,
                        settings = default_settings()) {
  issues <- rbind(clin_res$issues, if (!is.null(geno_res)) geno_res$issues, if (!is.null(conc_res)) conc_res$issues)
  if (is.null(clin_res$data) || any(clin_res$issues$level == "error")) {
    stop("The clinical file has errors; fix them before running the analysis.")
  }
  clin <- clin_res$data
  who <- classify_who(clin, drugs)
  issues <- rbind(issues, exclusion_issues(who, clin_res$lang))
  base <- baseline_vars(clin, drugs, bands, settings$limits)
  issues <- rbind(issues, outlier_issues(base, settings$limits, clin_res$lang))
  geno <- if (!is.null(geno_res) && !is.null(geno_res$samples)) geno_res else NULL
  if (is.null(markers)) markers <- if (!is.null(geno$markers)) geno$markers else default_markers()
  # optional: sizes off the allele grid moved to the nearest known allele (within the binning window)
  if (!is.null(geno) && isTRUE(settings$snap_alleles)) {
    geno$markers <- markers
    geno <- snap_alleles(geno, step = if (is.null(settings$snap_step)) 3 else settings$snap_step,
                         within = if (is.null(settings$snap_window)) 1.5 else settings$snap_window)
    sn <- attr(geno, "snapped")
    if (!is.null(sn) && nrow(sn))
      issues <- .add_issue(issues, "info", "genotypes", message = .msg("geno_snapped", clin_res$lang, nrow(sn),
                           paste(utils::head(paste0(sn$id, " d", sn$day, " ", sn$marker, " ", sn$size, "\u2192", sn$nearest), 12), collapse = "; ")))
  }
  markers <- matching_markers(markers, geno, if (is.null(settings$allele_matching)) "auto" else settings$allele_matching)
  ck <- attr(markers, "check")
  if (!is.null(ck)) for (i in seq_len(nrow(ck))) {
    tol <- markers$match_tol_bp[match(ck$marker[i], markers$marker)]
    issues <- .add_issue(issues, "info", "genotypes", column = ck$marker[i],
                         message = .msg(if (ck$sizes[i] == "binned") "geno_sizes_binned" else "geno_sizes_raw", clin_res$lang,
                                        ck$marker[i], ck$n_distinct[i], tol))
  }
  if (!is.null(geno) && !is.null(ck)) {
    og <- allele_grid_check(geno, markers)
    nfr <- sum(geno$alleles$marker %in% ck$marker)
    # sizes mostly on a 3 bp grid (binned by the lab): list those off it
    if (nrow(og) && nrow(og) < 0.2 * nfr)
      issues <- .add_issue(issues, "info", "genotypes", message = .msg("geno_off_grid", clin_res$lang, nrow(og), nfr,
                           paste(utils::head(paste0(og$id, " d", og$day, " ", og$marker, " ", og$size), 12), collapse = "; ")))
  }
  if (!is.null(conc_res) && !is.null(conc_res$data))
    issues <- rbind(issues, .conc_issues(conc_res$data, settings$conc_lloq, clin_res$lang))
  pairs <- recurrence_pairs(who, geno, settings$early_day)
  mc <- if (!is.null(geno)) match_counting(pairs, geno, markers, settings$match_strict_pct, settings$match_loose_pct,
                                           settings$match_min_typed_pct) else NULL
  list(clin = clin, who = who, base = base, pairs = pairs, match = mc, geno = geno,
       conc = if (!is.null(conc_res)) conc_res$data else NULL,
       drugs = drugs, bands = bands, markers = markers, settings = settings, issues = issues,
       malrebay = NULL, aster = NULL)
}

#' Data-check messages for exclusions overridden by an earlier failure, or to review
#' @export
exclusion_issues <- function(who, lang = "en") {
  out <- data.frame(level = character(), file = character(), row = integer(), id = character(),
                    column = character(), message = character(), stringsAsFactors = FALSE)
  if (!"excl_note" %in% names(who)) return(out)
  for (i in which(who$excl_note %in% "failure_before_exclusion"))
    out <- .add_issue(out, "info", "clinical", NA, who$id[i], "exclusion_code",
                      .msg("excl_failure_first", lang, who$exclusion_code[i], who$who_class[i], who$failure_day[i]))
  for (i in which(who$excl_note %in% "review_failure_no_exclusion_day"))
    out <- .add_issue(out, "warning", "clinical", NA, who$id[i], "exclusion_code",
                      .msg("excl_failure_review", lang, who$exclusion_code[i]))
  out
}

#' Per-patient recurrence classification table (all methods)
#' @export
recurrence_table <- function(prep) {
  pr <- prep$pairs
  if (!nrow(pr)) return(pr)
  out <- pr
  mc <- prep$match
  if (!is.null(mc)) {
    loci <- attr(mc, "loci"); lab <- attr(mc, "labels")
    m <- mc[, c("id", loci, "n_match", "n_scored", "call_loose", "call_strict")]
    names(m)[names(m) == "call_loose"] <- "who_2of3"
    names(m)[names(m) == "call_strict"] <- "who_3of3"
    out <- merge(out, m, by = "id", all.x = TRUE, sort = FALSE)
  }
  if (!is.null(prep$malrebay)) {
    out$malrebay_p <- prep$malrebay$prob$p_rec[match(out$id, prep$malrebay$prob$id)]
  }
  if (!is.null(prep$aster)) {
    out$aster_p <- prep$aster$prob$p_rec[match(out$id, prep$aster$prob$id)]
  }
  out[order(out$arm, out$id), ]
}

#' Method labels
#' @export
method_labels <- function(prep = NULL) {
  lab <- if (!is.null(prep$match)) attr(prep$match, "labels") else c(loose = "2/3", strict = "3/3")
  if (identical(attr(prep$match, "rule"), "percent")) {
    out <- c(uncorrected = "Uncorrected",
             who_2of3 = paste0("Match counting (", lab[["loose"]], " of loci)"),
             who_3of3 = paste0("Match counting (", lab[["strict"]], " of loci)"),
             malrebay = "Bayesian (MalReBay)", aster = "ASTER")
    return(setNames(tr(out, prep$settings$output_lang), names(out)))
  }
  out <- c(uncorrected = "Uncorrected",
    who_2of3 = paste0("WHO ", lab[["loose"]], " match counting", if (lab[["loose"]] == lab[["strict"]]) " (loose rule)" else ""),
    who_3of3 = paste0("WHO ", lab[["strict"]], " match counting", if (lab[["loose"]] == lab[["strict"]]) " (strict rule)" else ""),
    malrebay = "Bayesian (MalReBay)",
    aster = "ASTER")
  setNames(tr(out, prep$settings$output_lang), names(out))
}

#' Build the list of classification methods available in `prep`
#' @export
build_methods <- function(prep) {
  rt <- recurrence_table(prep)
  labs <- method_labels(prep)
  ms <- list()
  if (!nrow(rt)) return(ms)
  mk <- function(name, p, draws = NULL) tes_method(name, labs[[name]], setNames(p, rt$id), draws)
  if ("who_2of3" %in% names(rt)) {
    ms$who_2of3 <- mk("who_2of3", call_to_p(rt$who_2of3))
    ms$who_3of3 <- mk("who_3of3", call_to_p(rt$who_3of3))
  }
  if (!is.null(prep$malrebay)) ms$malrebay <- mk("malrebay", rt$malrebay_p, prep$malrebay$draws)
  if (!is.null(prep$aster)) ms$aster <- mk("aster", rt$aster_p)
  ms
}

#' Compute efficacy (primary and secondary outcomes) for all methods
#' @export
compute_efficacy <- function(prep, methods = build_methods(prep)) {
  s <- prep$settings
  prim <- efficacy_table(prep$who, methods, "any", s$early_day, s$ind, s$n_draws)
  pm <- if (s$primary_method %in% names(methods)) methods[s$primary_method] else if (length(methods)) methods[1] else list()
  sec <- if (isTRUE(s$secondary_outcome)) efficacy_table(prep$who, pm, "clinical", s$early_day, s$ind, s$n_draws) else NULL
  list(primary = prim, secondary = sec)
}

#' Run the complete analysis
#'
#' @param run_malrebay,run_aster run the Bayesian / ASTER classifiers when
#'   available and genotypes are present
#' @return results object used by tables, plots, report and exports
#' @export
run_tes <- function(prep, run_malrebay = FALSE, run_aster = FALSE, verbose = FALSE) {
  s <- prep$settings
  if (!is.null(prep$geno) && any(prep$pairs$status == "paired")) {
    if (run_malrebay && malrebay_available()) {
      prep$malrebay <- run_malrebay(prep$pairs, prep$geno, prep$who, prep$markers, s$group, s$mcmc,
                                    verbose = verbose)
    }
    if (run_aster && aster_available()) {
      prep$aster <- run_aster_prep(prep)
    }
  }
  finalize_tes(prep)
}

#' Run ASTER with the settings of a prepared object
#'
#' @param coi,binning override `settings$aster_coi` ("second" or "highest") and
#'   `settings$aster_binning` ("pairwise" or "chained"), e.g. for a sensitivity analysis
#' @export
run_aster_prep <- function(prep, coi = NULL, binning = NULL, freq = NULL) {
  s <- prep$settings
  if (is.null(freq)) freq <- if (is.null(s$aster_freq)) "mle" else s$aster_freq
  if (is.null(coi)) coi <- if (is.null(s$aster_coi)) "second" else s$aster_coi
  if (is.null(binning)) binning <- if (is.null(s$aster_binning)) "pairwise" else s$aster_binning
  run_aster(prep$pairs, prep$geno, prep$who, prep$clin, prep$markers, s$group, s$pdet, s$aster_prior,
            s$aster_posterior, prep$match, s$aster_add_new, s$aster_min_d0, binning = binning, coi = coi, freq = freq)
}

#' Compute efficacy and tables for a prepared object (after classifiers ran)
#' @export
finalize_tes <- function(prep) {
  methods <- build_methods(prep)
  prep$methods <- methods
  prep$efficacy <- compute_efficacy(prep, methods)
  prep$recurrences <- recurrence_table(prep)
  prep$tables <- build_tables(prep)
  class(prep) <- c("tes_results", "list")
  prep
}
