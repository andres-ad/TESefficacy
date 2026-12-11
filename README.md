# TESefficacy

> **Disclaimer.** This package and app were developed with the help of Claude (Anthropic), an AI assistant. The core calculations (WHO classification, match counting, Kaplan-Meier and per-protocol estimates) are covered by unit tests on simulated data, but not all features have been tested on real study data. Features for amplicon sequencing data (allele_data files, percentage-based match counting, MalReBay and ASTER with many loci) have only been tested on simulated data, and MalReBay has not been run end to end with amplicon panels. Check the results against an independent analysis before using them for decisions or publication, and report problems as GitHub issues.

Analysis code for the manuscript **"Therapeutic efficacy of four artemisinin-based combination therapies in Angola, 2023-2024"**: the 2023-2024 therapeutic efficacy study (TES) of artemether-lumefantrine (AL), artesunate-amodiaquine (ASAQ), dihydroartemisinin-piperaquine (DHAP) and artesunate-pyronaridine (ASPY) in Benguela, Lunda Sul and Zaire provinces. The study data are not in this repository. [`scripts/convert_angola2023_to_templates.R`](scripts/convert_angola2023_to_templates.R) converts the study files to the input templates, and [`scripts/run_analysis.R`](scripts/run_analysis.R) reproduces the tables, figures, Supplementary File and the numbers reported in the manuscript (see [Reproducing the manuscript](#reproducing-the-manuscript)).

The code is organised as an R package with a Shiny app, so the same analysis can be applied to other TES:

- **WHO classification** of each patient (ETF, LCF, LPF, ACPR, LFU, exclusions) from the visit data.
- **Recurrence classification** with four methods, side by side:
  - WHO **2/3** and **3/3** match counting (computed by the app);
  - **Bayesian** classification with [MalReBay](https://github.com/SwissTPH/MalReBay);
  - **ASTER** with [asterTES](https://github.com/EPPIcenter/asterTES) and [dcifer](https://github.com/EPPIcenter/dcifer).
- **Efficacy**: per-protocol and Kaplan-Meier, uncorrected and PCR-corrected for each method, by site and drug; optional secondary outcome against clinical failure (ETF + LCF; off by default).
- **Baseline**: weight-for-age z-scores (WHO standards), artemisinin dose (mg/kg/day) from weight bands, plausibility checks.
- **Day 7 drug concentration** sub-analysis (drug, analyte, unit and threshold configurable; default lumefantrine in AL arms), including a **multivariable regression** of log concentration on site adjusted for dose (mg/kg/day), nutritional status (WAZ), age and optionally sex (crude and adjusted geometric mean ratios, global test for site).
- **Input templates** in English, Portuguese or French (the language of the interface); **outputs** as HTML/Word report, a **Supplementary File** (Word or PDF) documenting the settings and supporting results, Excel tables, figures and patient-level CSV.
- **Robust to missing data**: only patient code, drug and visit parasitaemia are required. Without genotypes the analysis is uncorrected; without age/sex/weight, haemoglobin, fever, qPCR density, concentrations or dates the corresponding results are skipped or adapted, with a note in the data checks. Parasitaemia can be recorded as `pos`/`neg` when densities are not available.
- **Study-agnostic**: any sites and drugs (drug table and dosing bands are editable), any follow-up length (visits are detected from the column names, e.g. `d63`, `u4`), capillary electrophoresis or amplicon sequencing (any marker panel, declared in the Markers sheet).

## Reproducing the manuscript

1. Convert the study files (clinical database, `CE Results_TES_Angola.csv`, `Angola_2023_ClinLum.xlsx`) with `scripts/convert_angola2023_to_templates.R`; it also writes a Sites sheet (transmission stratum, incidence, age eligibility) for Table 2.
2. Run `scripts/run_analysis.R` line by line. Its settings are those reported in Table SM2 of the Supplementary File: WHO 2/3 match counting as the primary PCR correction (3/3, MalReBay and ASTER as sensitivity analyses), early-failure day 7, indeterminate recurrences excluded from Kaplan-Meier, allele frequencies per province, 1,000 Monte Carlo draws, MalReBay with 3 chains of 1,500 iterations (25% burn-in, seed 42, adapt_delta 0.85), ASTER detection probabilities 0.5/0.2/0.1/0.05 by density (0-10, 10-1,000, 1,000-10,000, > 10,000 parasites/µL) with an empirical-Bayes prior starting at 0.5, exact allele matching (the CE sizes are binned to known alleles), day 7 lumefantrine threshold 0.2 µg/mL.
3. The script also gives the sensitivity analyses and checks behind the manuscript text: allele sizes off the 3 bp grid of their allelic family, match counting with exact matching vs the MalReBay repeat-length tolerances vs one 3 bp bin for msp1/msp2, ASTER with the old (chained, tolerance) and corrected (exact) allele definitions and with COI from the highest allele count, values of lumefantrine below the LLOQ (0.0391 µg/mL; as reported, LLOQ/2, excluded, Tobit), concentration by genotyped outcome by province, day 3 positivity vs dose, Table 2 tests and marker diversity. They are collected in `TES_sensitivity.xlsx`.

Supplementary tables: S1 late treatment failures by type, S2 genotyping by participant, S3 agreement between methods, S4 per-protocol efficacy by method, S5 Kaplan-Meier efficacy by method, S6 failure vs lumefantrine (Firth), S7 determinants of lumefantrine (geometric mean ratios), S8 marker diversity. Figures: S1 uncorrected Kaplan-Meier curves, S2 corrected Kaplan-Meier curves by method, S3 efficacy by method, S4 allele frequencies. Methods, settings and diagnostic tables and figures are numbered SM1, SM2, ...

## Installation

```r
install.packages("remotes")
remotes::install_github("<user>/TESefficacy")
```

The WHO match-counting methods work with this alone. For the Bayesian and ASTER methods:

```r
# MalReBay needs CmdStan (and a C++ compiler: Rtools on Windows, Xcode CLT on macOS)
install.packages("cmdstanr", repos = c("https://stan-dev.r-universe.dev", getOption("repos")))
cmdstanr::install_cmdstan()
remotes::install_github("SwissTPH/MalReBay")

# ASTER
remotes::install_github("EPPIcenter/dcifer")
remotes::install_github("EPPIcenter/asterTES")
```

## Use

```r
library(TESefficacy)
run_app(launch.browser = TRUE)
```

The interface is available in English, Portuguese and French (selector at the top right, or `?lang=pt` / `?lang=fr` in the URL); tables, figures and the report in English or Portuguese.

1. **Data**: download a template (in the interface language: English, Portuguese or French), fill it in and upload it. Files with column names in any of the three languages are recognised. Errors and warnings are listed with file, row, patient and column. The summary counts WHO outcomes per arm; *Definitions* opens the WHO definitions. *Load simulated example* loads a fictitious study to explore the app (also `?example=1` in the URL).
2. **Settings**: output language (English or Portuguese), early-failure day, handling of indeterminate recurrences, optional efficacy against clinical failure, table options (Table 2 p-values, Table 4 breakdown of indeterminate recurrences; Table 2 site rows come from a Sites sheet of the clinical file), allele matching (automatic, exact or within the tolerance) and optional snapping of off-grid sizes, allele frequencies per site, per arm or pooled, MCMC and ASTER parameters (allele bins, COI rule), plausibility limits (with an outlier summary to help choose them), drug concentration analysis (LLOQ and handling of values below it, Firth adjustment per outcome).
3. **Recurrences**: run MalReBay and ASTER; per-patient classification by every method, concordance, posterior probabilities, MCMC convergence, ASTER parameters. A warning appears when MalReBay or asterTES have newer versions on GitHub.
4. **Results**: tables (each downloadable as Excel, Word, PDF or PNG; PNG/PDF images are drawn at the text width of a portrait page, 6.5 in, or a landscape page, 9 in, so that pasting them into Word or Google Docs keeps the font at about 9-10 pt), efficacy by method (forest plot), Kaplan-Meier curves with number at risk, drug concentration and failure models, classification of each recurrence by method (heatmap) and marker diversity (allele-frequency pie charts) (figures downloadable as PDF or PNG).
5. **Sensitivity**: allele matching (exact, MalReBay tolerances, one 3 bp bin for msp1/msp2; per-locus detail for chosen patients; effect on 2/3 and 3/3 efficacy), allele sizes (binned or raw, sizes off their family's 3 bp grid, bins per allelic family), ASTER reruns (old allele definitions; COI from the highest allele count) and day 7 concentration below the LLOQ (checks, Firth models, comparisons by genotyped outcome, linear and Tobit models), all downloadable in one Excel workbook.
6. **Download**: report (HTML, Word), all tables (formatted Excel, Word), all figures (PDF and PNG), patient-level results, and the **Supplementary File** (Word or PDF): methods and settings of the analysis in prose and tables (with software versions), data checks, per-patient recurrence classification, concordance, MalReBay convergence, ASTER parameters, efficacy by classification method, forest plots, Kaplan-Meier curves and the day 7 concentration analysis, numbered as Tables S1, S2, ... and Figures S1, S2, ... (sections can be chosen; `supplementary_file()` outside the app).

The same analysis, including the sensitivity analyses (`sensitivity_analyses()`, `export_sensitivity()`), can be run without the app: see [`scripts/run_analysis.R`](scripts/run_analysis.R) (to be run line by line).

## Methods

**WHO classification** (WHO 2009). A failure observed before an exclusion stands; otherwise the exclusion code (WTH, VIO, SPP, LFU) is the outcome. With `exclusion_day`, a failure counts when it occurred on or before that day (WTH, LFU) or before it (VIO, SPP: a violation or another species on the day of the recurrence excludes the patient). Without `exclusion_day`, failures of WTH and LFU patients stand, while VIO and SPP stay excluded and are flagged in the data checks. ETF: day 2 parasitaemia > day 0; day 3 parasitaemia with fever; day 3 parasitaemia >= 25% of day 0; danger signs on days 1-3 with parasitaemia. Late failures: the **earliest** recurrent parasitaemia within follow-up determines the class (LCF if febrile or with danger signs, from day 4; LPF otherwise, from day 7). Scheduled visits use their nominal day; unscheduled visits their recorded day. ACPR: negative slide on the last scheduled day. Otherwise LFU. Kaplan-Meier censoring (WHO 2009, appendix 9): lost to follow-up, withdrawal and protocol violation on the last scheduled visit attended (on or before the optional `exclusion_day`); other species on `exclusion_day` (otherwise the last visit with data); new infections on the day of recurrence; undetermined or missing PCR excluded by default.

**Allele definitions.** Where alleles are defined differs by method. *Match counting* compares fragment sizes directly, without binning: two fragments of the same marker (family) are the same allele when they differ by no more than the matching tolerance (`settings$allele_matching`: `"exact"`, identical sizes, for sizes already binned to known alleles by the fragment-analysis software, e.g. GeneMapper or Peak Scanner within +/- 1.5 bp; `"tolerance"`, the marker `tolerance_bp`; `"auto"`, the default, exact when `allele_size_check()` finds binned sizes). The default `tolerance_bp` values are MalReBay's repeat lengths (2 bp for msp1/msp2/glurp, 3 bp for poly-alpha and trinucleotide microsatellites), not a property of the laboratory sizing; a 3 bp tolerance merges adjacent alleles of a trinucleotide repeat such as poly-alpha. *MalReBay* bins the raw sizes itself with these repeat lengths (msp1/msp2: a new bin at each gap of 2 bp or more; microsatellites: a grid of the repeat length), so on-grid alleles stay distinct but off-grid sizes can merge with a neighbour; `allele_grid_check()` lists sizes off the 3 bp grid of their allelic family (alleles of a family are separated by multiples of 3 bp; the grid offset is the most common remainder of the family's sizes modulo 3) and `snap_alleles()` moves those within +/- 1.5 bp to the known allele. *ASTER* and the *marker diversity* analysis use alleles from `bin_alleles()` within the matching tolerance: pairwise binning (default; no two sizes of an allele differ by more than the tolerance) or chained binning (a new allele at each gap larger than the tolerance, so an allele can be wider than the tolerance). `allele_bin_summary()` compares distinct sizes and bins per family; `matching_sensitivity()` lists the loci and pairs whose call changes between tolerances, with the effect on 2/3 and 3/3 efficacy.

**Match counting.** Markers of the same locus are pooled (e.g. msp1 families K1, MAD20, RO33; msp2 families FC27, IC/3D7). Fragment-size markers: two alleles match when they belong to the same marker (family) and their sizes match (see Allele definitions). Categorical markers (`binning_method = exact`, e.g. amplicon haplotypes): identical allele identifiers. A locus is scored when both samples have at least one allele. **Panels with more than 6 loci** (e.g. amplicon sequencing): recrudescence when at least 98% (strict) or 95% (loose) of the loci typed in both samples share an allele, otherwise new infection; indeterminate when fewer than 50% of the panel loci were typed in both samples (all three percentages can be changed in Settings). **Panels with up to 6 loci**: with L loci and k = round(0.7 L) (2 of 3 for msp1/msp2/third marker): **2/3** (loose) is recrudescence if >= k loci match, new infection if > L - k loci do not match; **3/3** (strict) is recrudescence if all L loci match, new infection if any scored locus does not match; otherwise indeterminate.

**MalReBay.** Run per site, per arm or pooled, with the day 0 samples of non-recurrent genotyped patients as additional data for allele frequencies. The per-iteration posterior classification probabilities are kept for the efficacy calculation.

**Allele frequencies and COI, by method.** Match counting uses no frequencies. MalReBay estimates allele frequencies and multiplicity of infection within its model. ASTER: maximum-likelihood frequencies accounting for COI (`dcifer::calcAfreq`; `settings$aster_freq = "mle"`, or `"detection"`), COI from the second-highest or highest allele count across loci (`settings$aster_coi`). Marker diversity (Table S8, Figure S4), by site and for all sites, per locus and per allelic family: detection-based frequencies (detections of the allele / all allele detections; `settings$diversity_freq = "detection"`) or maximum likelihood as for ASTER (`"mle"`, with `settings$diversity_coi`); He = N/(N - 1)(1 - sum p^2), with N the allele detections (detection-based) or the sum of the COI of the samples typed (maximum likelihood).

**ASTER.** Fragment sizes are grouped into categorical alleles (see Allele definitions); COI (`dcifer::getCOI`, second-highest allele count, or the highest with `settings$aster_coi = "highest"`), allele frequencies and background relatedness from day 0 samples per site (or arm, or pooled); when there are fewer than 30 day 0 samples, recurrence samples that are clear new infections (no locus matches) are added; detection probability from qPCR density (microscopy if missing); failure-rate prior estimated per arm (empirical Bayes, `asterKM`).

**Efficacy.** Per protocol: ACPR / (ACPR + failures), Clopper-Pearson CI; new infections, indeterminate recurrences and censored patients excluded. Kaplan-Meier: failures are events; ACPR censored at the last day; new infections censored on the day of recurrence; indeterminate recurrences excluded (or censored, in settings); log-log CI (identical to `survival::survfit`). Failures before day 7 are failures without genotyping. **Probabilistic methods**: for each of N draws (MalReBay posterior iterations, or Bernoulli draws from the ASTER posterior), recrudescence indicators are sampled and per-protocol and Kaplan-Meier estimates computed; the point estimate is the mean over draws and the 95% interval combines classification and sampling uncertainty (one Jeffreys-beta draw per classification draw, with an effective sample size S(1 - S)/SE² for KM). With no failures, the KM lower bound is the exact one-sided binomial bound for the number still at risk at the end of follow-up. **Secondary outcome** (optional, `settings$secondary_outcome`): only ETF and LCF are failures; LPF excluded from per protocol and censored on the day of recurrence in KM.

**Plausibility checks.** Weight-for-age z-score (WHO growth standards, `anthro` under 5 years and `anthroplus` 5-10 years) outside -6 to 5, weight outside 15-150 kg from 10 years, and haemoglobin outside 3-25 g/dL are listed per patient and excluded from the baseline tables and dose calculations (not from the efficacy analysis). Limits can be changed in Settings.

**Drug concentration.** Day 7 concentration by outcome and site; by genotyped outcome (ACPR, recrudescence, new infection), with Wilcoxon tests by site (one-sided for recrudescence, Benjamini-Hochberg) and a site-adjusted log-linear regression pooled (`conc_outcome_tests()`, Table 10g, Figure 2); multivariable linear regression of log concentration on site (or arm), mg/kg dose, weight-for-age z-score and age (geometric mean ratios); and Firth's penalised logistic regression of uncorrected failure, PCR-corrected failure and new infection (each vs ACPR) on concentration (odds ratio per halving): crude and fully adjusted for uncorrected failure, crude and adjusted for one covariate at a time (with the range) for the outcomes with few events (`settings$conc_adjust`). Values below the LLOQ (flagged, zero, or below `settings$conc_lloq`) are kept as reported, set to LLOQ/2 or excluded (`settings$conc_blq`); `conc_blq_checks()` and `conc_blq_sensitivity()` (with an optional Tobit model) document the choice. Day 3 slide positivity vs dose: `day3_dose_models()`.

**Baseline.** Table 2 gives p-values between provinces (Kruskal-Wallis, Fisher's exact test for sex) and between the arms of each province (Wilcoxon, Fisher) (`baseline_tests()`), and optional site rows from a Sites sheet (`read_site_info()`).

## Input files

All files use the templates (`write_template()` or the app's Data tab); headers may be in English, Portuguese or French.

| File | Content |
|---|---|
| Clinical | One row per patient: site, drug, age, sex, weight, exclusion code (WTH, VIO, SPP, LFU), and per visit `day_`, `parasitemia_`, `fever_`, `temperature_`, `danger_signs_`, `hb_` for scheduled visits `d<day>` and unscheduled visits `u<n>`. Columns can be added for other visits (e.g. `d63`) |
| Genotypes | Long format, one row per allele: `id`, `day`, `pcr_density` (optional qPCR density, used by ASTER), `marker` (allelic family of fragment-size markers, e.g. K1, FC27), `locus`, `allele` (fragment size or allele identifier/sequence). Wide files (one row per sample, `<marker>_<n>` allele columns) are also accepted. Optional Markers sheet describing the panel |
| Amplicon sequencing | Instead of the genotype file: the pipeline allele table (`allele_data.txt` or `allele_data_collapsed.txt`: `sample_name`, `target_name`, `asv`, `asv_masked`, `pseudocigar_masked`, `reads`, ...) plus a sample sheet (`sample_name`, `id`, `day`, `pcr_density`). Targets are the loci; the allele column (`pseudocigar_masked` by default, `asv_masked` or `asv`) is chosen in the app. For MalReBay, alleles are converted to short identifiers per target |
| Day 7 concentration | `id`, `d7_concentration`, `below_loq` |
| Sites (optional sheet of the clinical workbook) | `site`, `transmission_stratum`, `incidence_per_1000`, `age_eligibility`, optional `incidence_note` (rows of Table 2) |
| Drugs | Follow-up days and doses per day per drug; weight bands (mg of the artemisinin component per dose). Defaults: AL, ASAQ, DHAP, ASPY |

Data in other formats must be converted to the templates first. [`scripts/convert_angola2023_to_templates.R`](scripts/convert_angola2023_to_templates.R) is an example for the Angola TES 2023-2024 database.

The PDF Supplementary File and table PDFs are drawn with `svglite` and converted with `rsvg` and `qpdf` (fonts embedded); without these packages the base `pdf()` device is used. Install them with `install.packages(c("svglite", "rsvg", "qpdf"))` (on Linux servers `rsvg` needs `librsvg2-dev`).

## Development

```r
devtools::test()   # unit tests (KM vs survfit, WHO rules, adapters, pipeline, templates)
```
