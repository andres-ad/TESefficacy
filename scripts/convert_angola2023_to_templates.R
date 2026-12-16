# Convert the Angola TES 2023-2024 original files to the TESefficacy templates.
# Study-specific: not part of the package. Run line by line, check the
# outputs, then upload the three template files to the app (or use
# scripts/run_analysis.R).
#
# Reproduces fix_machine_classification.R / compile_databases.R:
# - "Outra exclusão" + withdrawal reason -> WTH; protocol-violation reasons ->
#   VIO; other species -> SPP (exclusion reason; day of the first vivax/ovale/
#   malariae written in "Outra Especie" without falciparum); no reason and incomplete
#   follow-up -> LFU; no reason and complete follow-up -> not excluded.
# - Negative slides recorded only in "Outra Especie" -> parasitaemia 0.
# - Falciparum together with another species in "Outra Especie" -> a falciparum-positive
#   slide that day (WHO 2009: other species with falciparum recrudescence = failure);
#   when the density is missing or 0, the slide is entered as positive without density.
# - Last-day slide missing (others present, except day 1) and Classification
#   "Completou o estudo" -> ACPR.
# - Day 0 density of 0 -> missing.
# - Patient codes "BD2391" -> "BD23-091".
# - Forms entered under a mistyped patient code -> merged or removed (12 codes).

library(TESefficacy)
library(readxl)
library(openxlsx)

dir_data <- "~/Documents/tes_angola/data"
f_clin <- file.path(dir_data, "AngolaTES2023_24_base_de_dados_COMPLETA_AAD.xlsx")
f_ce   <- file.path(dir_data, "CE Results_TES_Angola.csv")
f_conc <- file.path(dir_data, "Angola_2023_ClinLum.xlsx")
dir_out <- file.path(dir_data, "templates")
dir.create(dir_out, showWarnings = FALSE)

# ---- Clinical -------------------------------------------------------------------
raw <- as.data.frame(read_excel(f_clin, col_types = "text", na = c("", "NA")))
num <- function(x) suppressWarnings(as.numeric(x))

# duplicated codes must be resolved first
raw$Codigo[duplicated(raw$Codigo)]

# single forms entered under a mistyped code, which created 12 extra "patients" (all lost
# to follow-up in the analysis; checked against the raw database Dec 2026). None has both
# an enrolment form and a visit. In most, the same visit is also under the correct code.
# - VD23-053: the day 28 visit missing from BD23-053
# - ZL23-149: the enrolment form missing from ZL23-225 (same enrolment date as ZL23-224 and
#   ZL23-226; no other patient without the form fits the date)
# - BL23-417: the enrolment form of BL23-295 or BL23-296 (both lack the form and fit the
#   enrolment date), so age, sex and weight are left missing in both
v28 <- c("Dias d28", "Parasitemia d28", "Outra Especie d28", "Hemoglobina d28", "Febre28")
raw[which(raw$Codigo == "BD23-053"), v28] <- raw[which(raw$Codigo == "VD23-053"), v28]
v0 <- c("Data de entrada", "Idade", "Sexo", "Peso")
raw[which(raw$Codigo == "ZL23-225"), v0] <- raw[which(raw$Codigo == "ZL23-149"), v0]
mistyped <- c("BG23-057", "VD23-053", "BK23-280", "BL23-380", "BL23-387", "BL23-417",
              "LQ23-341", "LZ23-278", "ZL23-149", "ZL23-358", "ZL23-396", "ZL23-056")
setdiff(mistyped, raw$Codigo)   # must be empty
raw <- raw[!raw$Codigo %in% mistyped, ]
table(raw$Provincia, raw$Farmaco)   # 610 patients
raw[raw$Codigo %in% c("BD23-053", "ZL23-225"), c("Codigo", v0, v28)]

drug_code <- ifelse(grepl("Coartem", raw$Farmaco), "AL",
             ifelse(grepl("Duo", raw$Farmaco), "DHAP",
             ifelse(grepl("ASAQ", raw$Farmaco), "ASAQ",
             ifelse(grepl("Pyramax", raw$Farmaco), "ASPY", raw$Farmaco))))
table(raw$Farmaco, drug_code, useNA = "ifany")

enrol <- num(raw$`Data de entrada`)
clin <- data.frame(
  id = raw$Codigo,
  site = raw$Provincia,
  drug = drug_code,
  enrolment_date = format(as.Date(enrol, origin = "1899-12-30")),
  age_years = num(raw$Idade),
  sex = ifelse(grepl("^F", raw$Sexo), "F", ifelse(grepl("^M", raw$Sexo), "M", NA)),
  weight_kg = num(raw$Peso),
  stringsAsFactors = FALSE
)

# visits: template name -> suffix in the original database
visits <- c(d0 = "d0", d1 = "d1", d2 = "d2", d3 = "d3", d7 = "d7", d14 = "d14", d21 = "d21",
            d28 = "d28", d35 = "d35", d42 = "d42",
            u1 = "dVisita Não Programada 1a", u2 = "dVisita Não Programada 2a",
            u3 = "dVisita Não Programada 3a")
getcol <- function(name) if (name %in% names(raw)) raw[[name]] else rep(NA_character_, nrow(raw))
for (v in names(visits)) {
  sfx <- visits[[v]]
  p <- num(getcol(paste("Parasitemia", sfx)))
  other_species <- getcol(paste("Outra Especie", sfx))
  p[is.na(p) & other_species %in% "negativo"] <- 0
  clin[[paste0("day_", v)]] <- num(getcol(paste("Dias", sfx)))
  clin[[paste0("parasitemia_", v)]] <- p
  clin[[paste0("fever_", v)]] <- num(getcol(paste0("Febre", sub("^d", "", sfx))))
  clin[[paste0("hb_", v)]] <- num(getcol(paste("Hemoglobina", sfx)))
}

# last-day slide missing (earlier scheduled slides present, except day 1) and the site's
# Classification is "Completou o estudo" -> last-day slide taken as negative (ACPR,
# unless the visit data show a failure)
end_day0 <- default_drugs()$follow_up_days[match(clin$drug, default_drugs()$drug)]
sched0 <- c(d0 = 0, d1 = 1, d2 = 2, d3 = 3, d7 = 7, d14 = 14, d21 = 21, d28 = 28, d35 = 35, d42 = 42)
acpr_site <- sapply(seq_len(nrow(clin)), function(i) {
  if (is.na(end_day0[i]) || !grepl("^Completou", raw$Classification[i])) return(FALSE)
  before <- paste0("parasitemia_", setdiff(names(sched0)[sched0 < end_day0[i]], "d1"))   # day 1 not required
  is.na(clin[i, paste0("parasitemia_d", end_day0[i])]) && all(!is.na(unlist(clin[i, before])))
})
clin$id[acpr_site]
# LL23-006 and LL23-010: "falciparum" written on day 21 with parasitaemia 0 and no day 28
# data; the final classification form lists 106 and 62 parasites/uL on day 21, so
# they are late failures on day 21 (Mateusz, Dec 2026), not ACPR from site completion
acpr_site[clin$id %in% c("LL23-006", "LL23-010")] <- FALSE
clin$parasitemia_d21[clin$id == "LL23-006"] <- 106
clin$parasitemia_d21[clin$id == "LL23-010"] <- 62
# ZP23-067: day 35 slide negative on the visit form, but the final classification form lists
# 5107 parasites/uL on day 35 and there is no day 42 visit, so it is a late failure on day 35
# without a PCR result (Mateusz; decided Dec 2026), not ACPR from site completion
acpr_site[clin$id == "ZP23-067"] <- FALSE
clin$parasitemia_d35[clin$id == "ZP23-067"] <- 5107
for (i in which(acpr_site)) clin[i, paste0("parasitemia_d", end_day0[i])] <- 0
# day 0 density of 0: not possible in an enrolled patient, taken as missing (BL23-239,
# ZP23-071 and ZP23-090; "falciparum" written on day 0 in the last two). After the rule
# above, which requires the day 0 slide.
zero_d0 <- clin$parasitemia_d0 %in% 0
clin$id[zero_d0]   # BL23-239, ZP23-071, ZP23-090
clin$parasitemia_d0[zero_d0] <- NA

# exclusions
abandon <- c("Abandono", "Os pais ou acompanhantes retiraram o consentimento",
             "Abandono Os pais ou acompanhantes retiraram o consentimento")
vio <- c("Não completou o tratamento (vomitos, efeitos adversos, faltou dose, etc).",
         "Teve uma doença que interferiou com a classificação final do paciente",
         "Sinais de malária grave ou perigo na ausência de parasitémia durante o seguimento",
         "Tomou outro medicamento com efeito antimalárico durante o seguimento")
spp <- "Presença de outra espécie de Plasmodium que não seja falciparum durante o seguimento"

excluded <- raw$Classification %in% "Outra exclusão"
reason <- raw$`Exclusion reason`
end_day <- default_drugs()$follow_up_days[match(clin$drug, default_drugs()$drug)]
sched <- c(d0 = 0, d1 = 1, d2 = 2, d3 = 3, d7 = 7, d14 = 14, d21 = 21, d28 = 28, d35 = 35, d42 = 42)
complete <- sapply(seq_len(nrow(clin)), function(i) {
  vv <- names(sched)[sched <= end_day[i]]
  all(!is.na(unlist(clin[i, paste0("parasitemia_", vv)]))) && all(!is.na(unlist(clin[i, paste0("fever_", vv)])))
})
clin$exclusion_code <- ifelse(excluded & reason %in% abandon, "WTH",
                       ifelse(excluded & reason %in% vio, "VIO",
                       ifelse(excluded & reason %in% spp, "SPP",
                       ifelse(excluded & is.na(reason) & !complete, "LFU", NA))))
table(reason[excluded], clin$exclusion_code[excluded], useNA = "ifany")

# other Plasmodium species (vivax, ovale, malariae, knowlesi in "Outra Especie")
# - with falciparum on the same slide (e.g. "falciparum vivax"): a falciparum recurrence
#   (WHO 2009: other species with falciparum recrudescence = failure), classified from
#   the visit data and genotyping; a missing or 0 density is entered as positive
# - without falciparum: gives the day of SPP, for patients excluded for another species
#   (exclusion reason) only; entries in other patients are ignored. A falciparum failure
#   before that day still stands in the app.
has_other <- function(x) !is.na(x) & grepl("vivax|ovale|malariae|knowlesi", x, ignore.case = TRUE)
has_pf    <- function(x) !is.na(x) & grepl("falciparum", x, ignore.case = TRUE)
spp_day <- mixed_day <- rep(NA_real_, nrow(clin))
mixed <- NULL
for (v in names(visits)) {
  sp <- getcol(paste("Outra Especie", visits[[v]]))
  dd <- if (v %in% names(sched)) rep(sched[[v]], nrow(clin)) else clin[[paste0("day_", v)]]
  only <- has_other(sp) & !has_pf(sp) & !is.na(dd)
  mix  <- has_other(sp) &  has_pf(sp) & !is.na(dd)
  spp_day[only]  <- pmin(spp_day[only],  dd[only],  na.rm = TRUE)
  mixed_day[mix] <- pmin(mixed_day[mix], dd[mix], na.rm = TRUE)
  k <- paste0("parasitemia_", v)
  if (any(mix)) mixed <- rbind(mixed, data.frame(id = clin$id[mix], visit = v, day = dd[mix], species = sp[mix],
                                                 density = clin[[k]][mix], stringsAsFactors = FALSE))
  # falciparum seen but density missing or 0: positive without density
  fill <- mix & (is.na(clin[[k]]) | clin[[k]] %in% 0)
  if (any(fill)) {
    clin[[k]] <- as.character(clin[[k]])
    clin[[k]][fill] <- "positive"
  }
}
# mixed slides, with the density as recorded (NA or 0 now entered as positive)
mixed
# patients with another species written, and their exclusion code (only SPP uses it)
data.frame(id = clin$id, spp_day, mixed_day, exclusion_code = clin$exclusion_code)[!is.na(spp_day) | !is.na(mixed_day), ]
# excluded for another species, but it was only seen together with falciparum:
# classified from the visit data (falciparum recurrence)
drop_spp <- clin$exclusion_code %in% "SPP" & is.na(spp_day) & !is.na(mixed_day)
clin$id[drop_spp]
clin$exclusion_code[drop_spp] <- NA
clin$exclusion_day <- ifelse(clin$exclusion_code %in% "SPP", spp_day, NA)
# entries of "Outra Especie" that are neither a species nor "negativo" (check by hand)
sp_all <- unlist(lapply(visits, function(sfx) getcol(paste("Outra Especie", sfx))))
sort(unique(sp_all[!is.na(sp_all) & !sp_all %in% c("falciparum", "negativo")]))

# check against the site's final classification ("Classification"): list every
# disagreement and look at it (the classification itself follows the visit data)
chk <- classify_who(clinical_from_df(clin)$data)
site_class <- raw$Classification[match(chk$id, raw$Codigo)]
table(site_class, chk$who_class, useNA = "ifany")
agree <- (chk$who_class %in% c("LCF", "LPF", "ETF") & site_class %in% "Falência terapêutica") |
  (chk$who_class == "ACPR" & grepl("^Completou", site_class)) |
  (chk$who_class %in% c("WTH", "VIO", "SPP", "LFU") & site_class %in% "Outra exclusão")
chk[!agree, c("id", "site", "drug", "who_class", "failure_day", "excl_note")]
# excluded with a reason not in the lists: classified from the visit data
unique(reason[excluded & !is.na(reason) & !reason %in% c(abandon, vio, spp)])

# ---- Genotypes (CE) -----------------------------------------------------------------
ce <- read.csv(f_ce, check.names = FALSE, colClasses = "character", na.strings = c("", "NA"))
names(ce) <- trimws(names(ce))
pid <- sub("D[0-9]+$", "", ce$Study_number)
patient_code <- paste0(substr(pid, 1, 4), "-", formatC(as.integer(substr(pid, 5, nchar(pid))), width = 3, flag = "0"))
geno <- data.frame(id = patient_code, day = num(ce$Visit), pcr_density = num(ce$PCR_18S),
                   stringsAsFactors = FALSE)
# allele columns: "msp1 RO33_VIC 1" -> RO33_1, "msp2 IC_VIC 1" -> IC_1, "Poly_A HEX 1" -> POLYA_1
fam <- c(RO33 = "RO33", K1 = "K1", MAD20 = "MAD20", FC27 = "FC27", IC = "IC")
for (cn in grep("^(msp1|msp2|Poly_A)", names(ce), value = TRUE)) {
  parts <- strsplit(gsub("[.]", " ", cn), " +")[[1]]
  n <- parts[length(parts)]
  mk <- if (parts[1] == "Poly_A") "POLYA" else fam[[sub("_.*$", "", parts[2])]]
  geno[[paste0(mk, "_", n)]] <- num(ce[[cn]])
}
# LL23-006: its recurrence sample is recorded as day 2 in the genotyping file; it is
# the day 21 sample (confirmed Dec 2026)
geno[geno$id == "LL23-006", c("id", "day", "pcr_density")]
geno$day[geno$id == "LL23-006" & geno$day %in% 2] <- 21
head(geno)
setdiff(geno$id, clin$id)   # genotyped codes not found in the clinical file

# ---- Day 7 lumefantrine ------------------------------------------------------------------
cl <- as.data.frame(read_excel(f_conc, col_types = "text"))
conc <- data.frame(id = paste0(substr(cl$ID, 1, 4), "-", substr(cl$ID, 5, nchar(cl$ID))),
                   d7_concentration = num(cl$d7_lum),
                   below_loq = toupper(cl$blq) %in% c("TRUE", "1"))
setdiff(conc$id, clin$id)

# ---- Write templates (English headers) -------------------------------------------------------
dict <- clinical_dictionary()
names(clin) <- ifelse(names(clin) %in% dict$key, dict$en[match(names(clin), dict$key)], names(clin))
# site information for the optional rows of Table 2 (check that the names match clin$site);
# transmission_stratum is the protocol transmission setting, which set the eligibility criteria
sort(unique(clin$site))
sites <- data.frame(site = c("Benguela", "Lunda Sul", "Zaire"),
                    transmission_stratum = c("Low", "Moderate", "Moderate"),
                    incidence_per_1000 = c(172, 105, 465),   # 2023, NMCP (municipality; email gave per 100,000: 17197, 10455, 46509)
                    age_eligibility = c("6\u2013143 months", "6\u201359 months", "6\u201359 months"))
setdiff(sites$site, clin$site)   # must be empty
write.xlsx(list(Data = clin, Sites = sites), file.path(dir_out, "clinical.xlsx"))
write.xlsx(list(Data = geno, Markers = default_markers()), file.path(dir_out, "genotypes.xlsx"))
write.xlsx(list(Data = conc), file.path(dir_out, "concentration.xlsx"))

# ---- Check that they read cleanly -------------------------------------------------------------
chk_clin <- read_clinical(file.path(dir_out, "clinical.xlsx"))
chk_geno <- read_genotypes(file.path(dir_out, "genotypes.xlsx"), clinical_ids = chk_clin$data$id)
chk_conc <- read_concentration(file.path(dir_out, "concentration.xlsx"), clinical_ids = chk_clin$data$id)
read_site_info(file.path(dir_out, "clinical.xlsx"))
rbind(chk_clin$issues, chk_geno$issues, chk_conc$issues)
table(classify_who(chk_clin$data)$who_class)
