# TESefficacy

> **Disclaimer.** This package and app were developed with the help of Claude (Anthropic), an AI assistant. The core calculations (WHO classification, match counting, Kaplan-Meier and per-protocol estimates) are covered by unit tests on simulated data, but not all features have been tested on real study data. Features for amplicon sequencing data (allele_data files, percentage-based match counting, MalReBay and ASTER with many loci) have only been tested on simulated data, and MalReBay has not been run end to end with amplicon panels. Check the results against an independent analysis before using them for decisions or publication, and report problems as GitHub issues.

R package and Shiny app for the analysis of antimalarial therapeutic efficacy studies (TES):

- **WHO classification** of each patient (ETF, LCF, LPF, ACPR, LFU, exclusions) from the visit data.
- **Recurrence classification** with four methods, side by side:
  - WHO **2/3** and **3/3** match counting (computed by the app);
  - **Bayesian** classification with [MalReBay](https://github.com/SwissTPH/MalReBay);
  - **ASTER** with [asterTES](https://github.com/EPPIcenter/asterTES) and [dcifer](https://github.com/EPPIcenter/dcifer).
- **Efficacy**: per-protocol and Kaplan-Meier, uncorrected and PCR-corrected for each method, by site and drug; secondary outcome against clinical failure (ETF + LCF).
- **Baseline**: weight-for-age z-scores (WHO standards), artemisinin dose (mg/kg/day) from weight bands, plausibility checks.
- **Day 7 drug concentration** sub-analysis (drug, analyte, unit and threshold configurable; default lumefantrine in AL arms), including a **multivariable regression** of log concentration on site adjusted for dose (mg/kg/day), nutritional status (WAZ), age and optionally sex (crude and adjusted geometric mean ratios, global test for site).
- **Input templates** in English, Portuguese or French (the language of the interface); **outputs** as HTML/Word report, a **Supplementary File** (Word or PDF) documenting the settings and supporting results, Excel tables, figures and patient-level CSV.
- **Robust to missing data**: only patient code, drug and visit parasitaemia are required. Without genotypes the analysis is uncorrected; without age/sex/weight, haemoglobin, fever, qPCR density, concentrations or dates the corresponding results are skipped or adapted, with a note in the data checks. Parasitaemia can be recorded as `pos`/`neg` when densities are not available.
- **Study-agnostic**: any sites and drugs (drug table and dosing bands are editable), any follow-up length (visits are detected from the column names, e.g. `d63`, `u4`), capillary electrophoresis or amplicon sequencing (any marker panel, declared in the Markers sheet).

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
2. **Settings**: output language (English or Portuguese), early-failure day, handling of indeterminate recurrences, allele tolerance, allele frequencies per site, per arm or pooled, MCMC and ASTER parameters, plausibility limits (with an outlier summary to help choose them), drug concentration analysis.
3. **Recurrences**: run MalReBay and ASTER; per-patient classification by every method, concordance, posterior probabilities, MCMC convergence, ASTER parameters. A warning appears when MalReBay or asterTES have newer versions on GitHub.
4. **Results**: tables (each downloadable as Excel, Word, PDF or PNG; PNG/PDF images are drawn at the text width of a portrait page, 6.5 in, or a landscape page, 9 in, so that pasting them into Word or Google Docs keeps the font at about 9-10 pt), efficacy by method (forest plot), Kaplan-Meier curves with number at risk, drug concentration and failure models (figures downloadable as PDF or PNG).
5. **Download**: report (HTML, Word), all tables (formatted Excel, Word), all figures (PDF and PNG), patient-level results, and the **Supplementary File** (Word or PDF): methods and settings of the analysis in prose and tables (with software versions), data checks, per-patient recurrence classification, concordance, MalReBay convergence, ASTER parameters, efficacy by classification method, forest plots, Kaplan-Meier curves and the day 7 concentration analysis, numbered as Tables S1, S2, ... and Figures S1, S2, ... (sections can be chosen; `supplementary_file()` outside the app).

The same analysis can be run without the app: see [`scripts/run_analysis.R`](scripts/run_analysis.R) (to be run line by line).

## Methods

**WHO classification** (WHO 2009). A failure observed before an exclusion stands; otherwise the exclusion code (WTH, VIO, SPP, LFU) is the outcome. With `exclusion_day`, a failure counts when it occurred on or before that day (WTH, LFU) or before it (VIO, SPP: a violation or another species on the day of the recurrence excludes the patient). Without `exclusion_day`, failures of WTH and LFU patients stand, while VIO and SPP stay excluded and are flagged in the data checks. ETF: day 2 parasitaemia > day 0; day 3 parasitaemia with fever; day 3 parasitaemia >= 25% of day 0; danger signs on days 1-3 with parasitaemia. Late failures: the **earliest** recurrent parasitaemia within follow-up determines the class (LCF if febrile or with danger signs, from day 4; LPF otherwise, from day 7). Scheduled visits use their nominal day; unscheduled visits their recorded day. ACPR: negative slide on the last scheduled day. Otherwise LFU. Kaplan-Meier censoring (WHO 2009, appendix 9): lost to follow-up, withdrawal and protocol violation on the last scheduled visit attended (on or before the optional `exclusion_day`); other species on `exclusion_day` (otherwise the last visit with data); new infections on the day of recurrence; undetermined or missing PCR excluded by default.

**Match counting.** Markers of the same locus are pooled (e.g. msp1 families K1, MAD20, RO33; msp2 families FC27, IC/3D7). Fragment-size markers: two alleles match when they belong to the same marker (family) and differ by no more than its tolerance (default: MalReBay repeat lengths, 2 bp for msp1/msp2/glurp, 3 bp for microsatellites). Categorical markers (`binning_method = exact`, e.g. amplicon haplotypes): identical allele identifiers. A locus is scored when both samples have at least one allele. **Panels with more than 6 loci** (e.g. amplicon sequencing): recrudescence when at least 98% (strict) or 95% (loose) of the loci typed in both samples share an allele, otherwise new infection; indeterminate when fewer than 50% of the panel loci were typed in both samples (all three percentages can be changed in Settings). **Panels with up to 6 loci**: with L loci and k = round(0.7 L) (2 of 3 for msp1/msp2/third marker): **2/3** (loose) is recrudescence if >= k loci match, new infection if > L - k loci do not match; **3/3** (strict) is recrudescence if all L loci match, new infection if any scored locus does not match; otherwise indeterminate.

**MalReBay.** Run per site, per arm or pooled, with the day 0 samples of non-recurrent genotyped patients as additional data for allele frequencies. The per-iteration posterior classification probabilities are kept for the efficacy calculation.

**ASTER.** Fragment sizes are binned into categorical alleles (same tolerance as match counting); COI (`dcifer::getCOI`, second-highest allele count), allele frequencies and background relatedness from day 0 samples per site (or arm, or pooled); when there are fewer than 30 day 0 samples, recurrence samples that are clear new infections (no locus matches) are added; detection probability from qPCR density (microscopy if missing); failure-rate prior estimated per arm (empirical Bayes, `asterKM`).

**Efficacy.** Per protocol: ACPR / (ACPR + failures), Clopper-Pearson CI; new infections, indeterminate recurrences and censored patients excluded. Kaplan-Meier: failures are events; ACPR censored at the last day; new infections censored on the day of recurrence; indeterminate recurrences excluded (or censored, in settings); log-log CI (identical to `survival::survfit`). Failures before day 7 are failures without genotyping. **Probabilistic methods**: for each of N draws (MalReBay posterior iterations, or Bernoulli draws from the ASTER posterior), recrudescence indicators are sampled and per-protocol and Kaplan-Meier estimates computed; the point estimate is the mean over draws and the 95% interval combines classification and sampling uncertainty (one Jeffreys-beta draw per classification draw, with an effective sample size for KM). **Secondary outcome**: only ETF and LCF are failures; LPF excluded from per protocol and censored on the day of recurrence in KM.

**Plausibility checks.** Weight-for-age z-score (WHO growth standards, `anthro` under 5 years and `anthroplus` 5-10 years) outside -6 to 5, weight outside 15-150 kg from 10 years, and haemoglobin outside 3-25 g/dL are listed per patient and excluded from the baseline tables and dose calculations (not from the efficacy analysis). Limits can be changed in Settings.

**Drug concentration.** Day 7 concentration by outcome and site; multivariable linear regression of log concentration on site (or arm), mg/kg dose, weight-for-age z-score and age (geometric mean ratios); and Firth's penalised logistic regression of uncorrected failure, PCR-corrected failure and new infection (each vs ACPR) on concentration (odds ratio per halving), crude and adjusted for site and the selected covariates.

## Input files

All files use the templates (`write_template()` or the app's Data tab); headers may be in English, Portuguese or French.

| File | Content |
|---|---|
| Clinical | One row per patient: site, drug, age, sex, weight, exclusion code (WTH, VIO, SPP, LFU), and per visit `day_`, `parasitemia_`, `fever_`, `temperature_`, `danger_signs_`, `hb_` for scheduled visits `d<day>` and unscheduled visits `u<n>`. Columns can be added for other visits (e.g. `d63`) |
| Genotypes | Long format, one row per allele: `id`, `day`, `pcr_density` (optional qPCR density, used by ASTER), `marker` (allelic family of fragment-size markers, e.g. K1, FC27), `locus`, `allele` (fragment size or allele identifier/sequence). Wide files (one row per sample, `<marker>_<n>` allele columns) are also accepted. Optional Markers sheet describing the panel |
| Amplicon sequencing | Instead of the genotype file: the pipeline allele table (`allele_data.txt` or `allele_data_collapsed.txt`: `sample_name`, `target_name`, `asv`, `asv_masked`, `pseudocigar_masked`, `reads`, ...) plus a sample sheet (`sample_name`, `id`, `day`, `pcr_density`). Targets are the loci; the allele column (`pseudocigar_masked` by default, `asv_masked` or `asv`) is chosen in the app. For MalReBay, alleles are converted to short identifiers per target |
| Day 7 concentration | `id`, `d7_concentration`, `below_loq` |
| Drugs | Follow-up days and doses per day per drug; weight bands (mg of the artemisinin component per dose). Defaults: AL, ASAQ, DHAP, ASPY |

Data in other formats must be converted to the templates first. [`scripts/convert_angola2023_to_templates.R`](scripts/convert_angola2023_to_templates.R) is an example for the Angola TES 2023-2024 database.

The PDF Supplementary File and table PDFs are drawn with `svglite` and converted with `rsvg` and `qpdf` (fonts embedded); without these packages the base `pdf()` device is used. Install them with `install.packages(c("svglite", "rsvg", "qpdf"))` (on Linux servers `rsvg` needs `librsvg2-dev`).

## Development

```r
devtools::test()   # unit tests (KM vs survfit, WHO rules, adapters, pipeline, templates)
```
