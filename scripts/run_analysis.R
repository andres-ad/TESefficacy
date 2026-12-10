# Angola TES 2023-2024: tables, figures and numbers of the manuscript.
# Run line by line. The templates come from scripts/convert_angola2023_to_templates.R.
# The same results come out of the Shiny app with the settings below.

library(TESefficacy)

# ---- Paths (edit) -----------------------------------------------------------
dir_data <- "~/Documents/tes_angola/data/templates"
dir_out  <- "~/Documents/tes_angola/output"
dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)

# ---- Read data ----------------------------------------------------------------
clin <- read_clinical(file.path(dir_data, "clinical.xlsx"))
geno <- read_genotypes(file.path(dir_data, "genotypes.xlsx"), clinical_ids = clin$data$id)
conc <- read_concentration(file.path(dir_data, "concentration.xlsx"), clinical_ids = clin$data$id)
sites <- read_site_info(file.path(dir_data, "clinical.xlsx"))   # Table 2 rows: transmission stratum, age eligibility
sites

# Data checks: errors must be fixed, warnings should be reviewed
issues <- rbind(clin$issues, geno$issues, conc$issues)
table(issues$level)
View(issues)

# ---- Settings (as reported in Table SM2) ------------------------------------------
settings <- default_settings()
settings$output_lang     <- "en"
settings$early_day       <- 7
settings$ind             <- "exclude"     # indeterminate recurrences excluded from KM
settings$group           <- "site"        # allele frequencies per province
settings$primary_method  <- "who_2of3"
settings$n_draws         <- 1000
settings$mcmc            <- list(n_chains = 3, iter = 1500, burn_in_frac = 0.25, random_seed = 42, adapt_delta = 0.85)
settings$pdet            <- list(breaks = c(0, 10, 1000, 10000, Inf), pmiss = c(0.5, 0.2, 0.1, 0.05))
settings$aster_prior     <- 0.5
settings$aster_posterior <- "empirical"
settings$allele_matching <- "exact"       # sizes binned by the lab (GeneMapper/Peak Scanner, +/- 1.5 bp): identical sizes = same allele
settings$aster_binning   <- "pairwise"
settings$aster_coi       <- "second"      # second-highest allele count (sensitivity: "highest", below)
settings$conc_drug       <- "AL"
settings$conc_name       <- "lumefantrine"
settings$conc_threshold  <- 0.2           # µg/mL
settings$conc_lloq       <- NA            # main analysis: values as reported (BLQ sensitivity below)
settings$conc_covariates <- c("dose", "waz", "age")
settings$conc_adjust     <- c(unc = "full", cor = "single", new = "single")
settings$t2_tests        <- "columns"
settings$site_info       <- sites
settings$secondary_outcome <- FALSE
lloq <- 0.0391                            # assay LLOQ (µg/mL), for the checks and the sensitivity analysis

# ---- WHO classification, genotype checks and match counting ---------------------
prep <- prepare_tes(clin, geno, conc, settings = settings)
table(prep$who$arm, prep$who$who_class)
table(prep$pairs$arm, prep$pairs$status)

# Are the fragment sizes binned or raw? ("binned": whole numbers, adjacent alleles >= 3 bp apart)
allele_size_check(prep$geno, prep$markers)
prep$markers[, c("marker", "binning_method", "tolerance_bp", "match_tol_bp")]   # match_tol_bp: 0 = exact

# Sizes off the 3 bp allele grid, by sample, family and size: check them in the raw export
off_grid <- allele_grid_check(prep$geno, step = 3, within = 1.5)
off_grid
# After checking them against the raw export (or fixing the CE file), snap the sizes within
# +/- 1.5 bp to the known allele and rerun from prepare_tes() (optional):
# geno <- snap_alleles(geno, step = 3, within = 1.5)
# attr(geno, "snapped")                      # sizes changed
# prep <- prepare_tes(clin, geno, conc, settings = settings)

# Distinct sizes vs allele bins per allelic family (exact, pairwise and chained at the old tolerances)
allele_bin_summary(prep$geno, prep$markers)

# Match counting: exact (reference) vs the old tolerances (2 bp msp, 3 bp poly-alpha) vs one 3 bp bin
# for msp1/msp2 only (poly-alpha exact). Check ZL23-221 and ZL23-293 first.
ms <- matching_sensitivity(prep, ids = c("ZL23-221", "ZL23-293"))
ms$tolerances
ms$detail                                   # per-locus sizes and calls of the two recurrences
ms$loci                                     # every locus whose call differs from exact matching
ms$pairs[ms$pairs$changed, ]                # pairs whose 2/3 or 3/3 call changes under any variant
table(ms$loci$variant, ms$loci$locus)
ms_eff <- reshape(ms$efficacy[, c("arm", "analysis", "method", "est", "lower", "upper")],
                  idvar = c("arm", "analysis"), timevar = "method", direction = "wide")
ms_eff[ms_eff$analysis == "KM", ]

# ---- MalReBay and ASTER ----------------------------------------------------------
malrebay_available()
aster_available()
prep$malrebay <- run_malrebay(prep$pairs, prep$geno, prep$who, prep$markers, settings$group, settings$mcmc)
prep$malrebay$convergence
prep$aster <- run_aster_prep(prep)
prep$aster$params
prep$aster$binning$widest                   # widest allele bin per marker

# ---- Efficacy, tables and figures ---------------------------------------------------
res <- finalize_tes(prep)
names(res$tables)
View(res$recurrences)
res$efficacy$primary[res$efficacy$primary$analysis == "KM", c("arm", "method", "n", "failures", "est", "lower", "upper")]

# Table 2 tests (between provinces, between arms within province)
baseline_tests(res)

# Table 3: day 2 and day 3 negativity, n/N, % (95% CI)
res$tables$t3$data
d2 <- res$tables$t3$data[res$tables$t3$data$row == "Day 2", -1]
unlist(d2)                                   # day 2 by arm
range(as.numeric(sub(".*, ([0-9.]+)%.*", "\\1", unlist(d2))))   # range for the Results text

# Indeterminate recurrences by reason (Table 4 total; detail in Table S2)
table(indeterminate_reasons(res)$arm, indeterminate_reasons(res)$reason)

# ---- Day 7 lumefantrine -------------------------------------------------------------
# BLQ checks: minimum, ties, zeros, flags, values below the LLOQ and close to LLOQ/2
blq <- conc_blq_checks(res, lloq = lloq)
blq$summary
blq$values

# Firth models (Table S6): full adjustment for uncorrected failure; corrected failure and
# new infection crude + one covariate at a time (each OR and range)
fm <- conc_failure_models(res)
fm
attr(fm, "flow")                             # participants excluded: zeros vs missing covariates
res$tables$t10f$data

# Determinants of lumefantrine (Table S7)
res$tables$t10e$data

# Concentration by genotyped outcome (Figure 2): by province (Wilcoxon, BH) and pooled (site-adjusted)
ct <- conc_outcome_tests(res)
ct$groups                                    # n and median (IQR) per province and outcome
ct$tests
ct$groups[ct$groups$stratum == "Zaire", ]    # manuscript: check the n of new infections
res$recurrences[res$recurrences$site == "Zaire" & res$recurrences$who_2of3 %in% "NI", c("id", "arm", "who_2of3")]

# BLQ sensitivity: as reported vs LLOQ/2 vs excluded (and Tobit for the determinants model)
sens <- conc_blq_sensitivity(res, lloq = lloq)
sens$n
sens$firth[, c("handling", "outcome", "model", "n", "events", "or", "lower", "upper", "p")]
sens$tests[, c("handling", "stratum", "group1", "group2", "n1", "n2", "p", "p_adj")]
sens$gmr

# Day 3 slide positivity vs dose (AL arms; and vs day 7 lumefantrine)
day3_dose_models(res)

# ---- Old vs corrected allele definitions: ASTER and MalReBay -----------------------
# Old: tolerance matching and chained bins at 2 bp (msp) / 3 bp (poly-alpha); corrected: exact, pairwise
prep_old <- with_allele_matching(prep, "tolerance")
prep_old$settings$aster_binning <- "chained"
prep_old$aster <- run_aster_prep(prep_old)
prep_old$aster$binning$widest               # chained bins: poly-alpha neighbours merged
# MalReBay bins the raw sizes itself with the repeat lengths (msp: new bin at gaps >= 2 bp;
# poly-alpha: 3 bp grid), so it does not merge on-grid neighbours; it changes only if sizes are snapped
prep_old$malrebay <- prep$malrebay
res_old <- finalize_tes(prep_old)
old_new <- compare_results(res_old, res, labels = c("old", "corrected"))
old_new$recurrences[old_new$recurrences$call_changed | abs(old_new$recurrences$aster_p_diff) > 0.05, ]
old_new$efficacy[old_new$efficacy$analysis == "KM" & old_new$efficacy$method != "uncorrected", ]
# If the sizes were snapped, MalReBay was rerun on the snapped sizes above: compare its P(R) with the
# unsnapped run by keeping both results objects and calling compare_results(res_unsnapped, res).

# ---- ASTER sensitivity: COI from the highest allele count -------------------------
prep_hi <- prep
prep_hi$settings$aster_coi <- "highest"
prep_hi$aster <- run_aster_prep(prep_hi)
res_hi <- finalize_tes(prep_hi)
coi_cmp <- merge(res$recurrences[, c("id", "arm", "aster_p")], res_hi$recurrences[, c("id", "aster_p")],
                 by = "id", suffixes = c("_second", "_highest"))
coi_cmp$diff <- coi_cmp$aster_p_highest - coi_cmp$aster_p_second
coi_cmp[order(-abs(coi_cmp$diff)), ]
e1 <- res$efficacy$primary; e2 <- res_hi$efficacy$primary
cmp <- merge(e1[e1$method == "aster", c("arm", "analysis", "est", "lower", "upper")],
             e2[e2$method == "aster", c("arm", "analysis", "est", "lower", "upper")],
             by = c("arm", "analysis"), suffixes = c("_second", "_highest"))
cmp

# ---- Marker diversity (Table S8, Figure S4) -------------------------------------------
res$tables$t12$data
plot_allele_pies(res)

# ---- Figures ----------------------------------------------------------------------------
plot_concentration(res, "outcome_geno")      # Figure 2
plot_conc_failure(res)
plot_km(res, "uncorrected")
plot_forest(res, "KM")
plot_method_heatmap(res)

# ---- Outputs ------------------------------------------------------------------------------
export_xlsx(res, file.path(dir_out, "TES_tables.xlsx"))
render_report(res, file.path(dir_out, "TES_report.docx"), "docx")
export_figures(res, file.path(dir_out, "TES_figures.zip"))
supplementary_file(res, file.path(dir_out, "Supplementary_File.docx"),
                   title = "Therapeutic efficacy of four artemisinin-based combination therapies in Angola, 2023-2024")
supplementary_file(res, file.path(dir_out, "Supplementary_File.pdf"),
                   title = "Therapeutic efficacy of four artemisinin-based combination therapies in Angola, 2023-2024")
ggplot2::ggsave(file.path(dir_out, "Figure2_lumefantrine_by_genotyped_outcome.png"),
                plot_concentration(res, "outcome_geno"), width = 9, height = 4.5, dpi = 300)

# Sensitivity results in one workbook
openxlsx::write.xlsx(list(off_grid_sizes = off_grid, allele_bins = allele_bin_summary(prep$geno, prep$markers),
                          matching_loci = if (is.null(ms$loci)) data.frame() else ms$loci,
                          matching_pairs = ms$pairs, matching_efficacy = ms$efficacy,
                          matching_detail = if (is.null(ms$detail)) data.frame() else ms$detail,
                          old_vs_corrected_recurrences = old_new$recurrences, old_vs_corrected_efficacy = old_new$efficacy,
                          blq_summary = blq$summary, blq_values = blq$values,
                          blq_firth = sens$firth, blq_tests = sens$tests, blq_gmr = sens$gmr,
                          conc_by_outcome = ct$groups, conc_tests = ct$tests,
                          firth = fm, day3_dose = day3_dose_models(res),
                          baseline_tests = baseline_tests(res),
                          aster_coi_recurrences = coi_cmp, aster_coi_efficacy = cmp,
                          diversity = marker_diversity(res)),
                     file.path(dir_out, "TES_sensitivity.xlsx"))
saveRDS(res, file.path(dir_out, "TES_results.rds"))
