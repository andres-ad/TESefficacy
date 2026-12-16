# Angola TES 2023-2024: tables, figures and numbers of the manuscript.
# Run line by line. The templates come from scripts/convert_angola2023_to_templates.R.
# The app gives the same results with the settings below (Settings tab), and the same
# sensitivity analyses (Sensitivity tab, "Sensitivity analyses (Excel)").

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
settings$snap_alleles    <- FALSE         # TRUE after checking the off-grid sizes: moves those within 1.5 bp to the known allele
settings$aster_binning   <- "pairwise"
settings$aster_coi       <- "second"        # ASTER COI: second-highest allele count ("highest" in the sensitivity analysis)
settings$aster_freq      <- "mle"           # ASTER allele frequencies: dcifer maximum likelihood accounting for COI
settings$diversity_freq  <- "detection"     # Table S4 / Figure S1: "detection" or "mle" (dcifer, as ASTER)
settings$diversity_coi   <- "second"        # COI rule for diversity_freq = "mle"      # second-highest allele count (sensitivity: "highest", below)
settings$conc_drug       <- "AL"
settings$conc_name       <- "lumefantrine"
settings$conc_threshold  <- 0.2           # µg/mL
settings$conc_lloq       <- 0.0391        # assay LLOQ (µg/mL): used for the checks and the sensitivity analysis
settings$conc_blq        <- "none"        # main analysis: values as reported (zeros excluded from log models)
settings$conc_covariates <- c("dose", "waz", "age")
settings$conc_adjust     <- c(unc = "full", cor = "single", new = "single")
settings$t2_tests        <- "columns"
# Table 2: AL ran at all three sites in 2023, so sites are compared within the AL arms;
# the two arms of each site were enrolled a year apart (not randomized) and are also compared
settings$t2_compare      <- c("sites_drug", "arms")
settings$t2_site_drug    <- "AL"
settings$p_adjust        <- "none"
# differences between sites expected from the eligibility criteria (age 6-143 months and
# 1,000-100,000 parasites/µL in Benguela; 6-59 months and 2,000-200,000/µL in Lunda Sul and Zaire)
settings$t2_site_expected <- c("Age (years)", "Weight (kg)", "Weight-for-age z-score", "Parasitaemia (parasites/µL)")
settings$t2_site_expected_note <- c(
  en = "Difference expected from the eligibility criteria, which differed between sites (age and parasite density; see Methods).",
  pt = "Diferença esperada pelos critérios de elegibilidade, que diferiram entre locais (idade e densidade parasitária; ver Métodos).")
settings$site_info       <- sites
settings$t4_ind_reasons  <- FALSE
settings$secondary_outcome <- FALSE

# ---- WHO classification, genotype checks and match counting ---------------------
prep <- prepare_tes(clin, geno, conc, settings = settings)
table(prep$who$arm, prep$who$who_class)
table(prep$pairs$arm, prep$pairs$status)

# Binned or raw sizes, and sizes off the 3 bp grid of their allelic family (check these in the raw export)
allele_size_check(prep$geno, prep$markers)
og <- allele_grid_check(prep$geno, prep$markers)
attr(og, "offsets")                          # grid offset per family and share of sizes on it
og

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
fm <- conc_failure_models(res)               # Table S7: each OR, and the range for one covariate at a time
fm
attr(fm, "flow")                             # participants excluded: zeros vs missing covariates
res$tables$t10e$data                         # Table S8
ct <- conc_outcome_tests(res)                # Figure 3: by province (Wilcoxon, BH) and pooled (site-adjusted)
ct$groups
ct$tests
day3_dose_models(res)                        # Table S9: day 3 positivity vs dose and day 7 concentration (AL arms)

# ---- Sensitivity analyses (same as the app's Sensitivity tab) ------------------------
sens <- sensitivity_analyses(res, ids = c("ZL23-221", "ZL23-293"), aster = TRUE)
sens$allele_bins                             # distinct sizes vs bins and widest bin per family
sens$matching$tolerances                     # exact / old tolerances / one 3 bp bin for msp1/msp2
sens$matching$detail                         # ZL23-221 and ZL23-293 by locus
sens$matching$pairs[sens$matching$pairs$changed, ]
sens$matching$loci
matching_efficacy_wide(sens$matching$efficacy)
sens$blq_checks$summary                      # zeros, ties, values below the LLOQ and near LLOQ/2
sens$blq$n
sens$blq$firth[, c("handling", "outcome", "model", "n", "events", "or", "lower", "upper", "p")]
sens$blq$tests[, c("handling", "stratum", "group1", "group2", "n1", "n2", "p", "p_adj")]
sens$blq$gmr                                 # LLOQ/2, LLOQ (upper bound), lower bound, excluded, Tobit
sens$blq$by_outcome                          # proportion below the LLOQ by genotyped outcome
sens$blq$by_outcome_tests                    # Fisher: recrudescence vs ACPR / new infection, failure vs ACPR
sens$aster$old_vs_main$efficacy              # ASTER: old (tolerance, chained) vs corrected allele definitions
sens$aster$old_vs_main$recurrences
sens$aster$coi_highest$efficacy              # ASTER: COI highest vs second-highest allele count
sens$aster$coi_highest$recurrences
export_sensitivity(sens, file.path(dir_out, "TES_sensitivity.xlsx"))

# ---- Marker diversity (Table S4, Figure S1) -------------------------------------------
res$tables$t12$data
plot_allele_pies(res)

# ---- Figures ----------------------------------------------------------------------------
plot_concentration(res, "outcome_geno", panels = "all")     # Figure 3: all sites
plot_concentration(res, "outcome_geno", panels = "sites")   # Figure S5: by site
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

# Manuscript figures, numbered as in the manuscript, without titles (they are in the
# legends), as PNG (300 dpi) and PDF (vector, fonts embedded). Figure 1 is the map.
figs <- all_figures(res, titles = FALSE)
manuscript_figs <- c(
  Figure2_KM_PCR_corrected                               = paste0("km_", res$settings$primary_method),
  Figure3_lumefantrine_by_genotyped_outcome              = "concentration_outcome_genotyped_all_sites",
  FigureSM1_plausibility_checks                          = "plausibility_checks",
  FigureS1_allele_frequencies                            = "allele_frequencies",
  FigureS2_KM_uncorrected                                = "km_uncorrected",
  FigureS3a_KM_WHO_3of3                                  = "km_who_3of3",
  FigureS3b_KM_MalReBay                                  = "km_malrebay",
  FigureS3c_KM_ASTER                                     = "km_aster",
  FigureS4_efficacy_by_method                            = "forest_km",
  FigureS5_lumefantrine_by_genotyped_outcome_by_site     = "concentration_outcome_genotyped_by_site")
setdiff(manuscript_figs, names(figs))   # must be empty
for (nm in names(manuscript_figs)) for (ext in c("png", "pdf")) {
  f <- figs[[manuscript_figs[[nm]]]]
  save_figure(f$plot, file.path(dir_out, paste0(nm, ".", ext)), f$width, f$height)
}

saveRDS(res, file.path(dir_out, "TES_results.rds"))
