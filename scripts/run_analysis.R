# TES analysis without the app. Run line by line.
# Produces the same tables, figures and report as the Shiny app.

library(TESefficacy)

# ---- Paths (edit) -----------------------------------------------------------
dir_data <- "~/Documents/my_tes/templates"
dir_out  <- "~/Documents/my_tes/output"
dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)

# ---- Read data ----------------------------------------------------------------
# Files in the template format (English or Portuguese headers; see write_template()).
# For data in another format, convert them first (e.g. scripts/convert_angola2023_to_templates.R).
clin <- read_clinical(file.path(dir_data, "clinical.xlsx"))
geno <- read_genotypes(file.path(dir_data, "genotypes.xlsx"), clinical_ids = clin$data$id)
conc <- read_concentration(file.path(dir_data, "concentration.xlsx"), clinical_ids = clin$data$id)

# Data checks: errors must be fixed, warnings should be reviewed
issues <- rbind(clin$issues, geno$issues, conc$issues)
table(issues$level)
View(issues)

# ---- Settings -----------------------------------------------------------------
settings <- default_settings()
settings$early_day      <- 7           # failures before day 7: failure without genotyping
settings$ind            <- "exclude"   # indeterminate recurrences in KM: "exclude" or "censor"
settings$group          <- "site"      # allele frequencies per site or "pooled"
settings$primary_method <- "who_2of3"  # classification for Table 4, 4b and secondary outcome
settings$conc_drug      <- "AL"         # arms with day 7 concentrations
settings$conc_name      <- "lumefantrine"
settings$conc_threshold <- 0.2          # in settings$conc_unit (NA = no threshold analysis)
settings$conc_lloq      <- NA           # assay LLOQ: BLQ values imputed as LLOQ/2
settings$mcmc           <- list(n_chains = 3, iter = 2000, burn_in_frac = 0.25, random_seed = 42, adapt_delta = 0.85)

markers <- geno$markers                # panel from the genotype file; edit markers$tolerance_bp if needed

# ---- WHO classification and match counting -------------------------------------
prep <- prepare_tes(clin, geno, conc, markers = markers, settings = settings)
table(prep$who$arm, prep$who$who_class)
table(prep$pairs$status)
prep$match

# ---- Bayesian (MalReBay) and ASTER -----------------------------------------------
malrebay_available()
aster_available()
prep$malrebay <- run_malrebay(prep$pairs, prep$geno, prep$who, prep$markers, settings$group, settings$mcmc)
prep$malrebay$convergence
prep$aster <- run_aster(prep$pairs, prep$geno, prep$who, prep$clin, prep$markers, settings$group,
                        settings$pdet, settings$aster_prior, settings$aster_posterior)

# ---- Efficacy, tables, figures ----------------------------------------------------
res <- finalize_tes(prep)
View(res$recurrences)
res$efficacy$primary[res$efficacy$primary$analysis == "KM", c("arm", "method", "n", "failures", "est", "lower", "upper")]
tes_flextable(res$tables$t6, arm_order(res$who, res$drugs))
plot_forest(res, "KM")
plot_km(res, "who_2of3")

# ---- Outputs ----------------------------------------------------------------------
export_xlsx(res, file.path(dir_out, "TES_tables.xlsx"))
render_report(res, file.path(dir_out, "TES_report.html"), "html")
render_report(res, file.path(dir_out, "TES_report.docx"), "docx")
export_figures(res, file.path(dir_out, "TES_figures.zip"))
saveRDS(res, file.path(dir_out, "TES_results.rds"))
