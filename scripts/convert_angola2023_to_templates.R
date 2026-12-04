# Convert the Angola TES 2023-2024 original files to the TESefficacy templates.
# Study-specific: not part of the package. Run line by line, check the
# outputs, then upload the three template files to the app (or use
# scripts/run_analysis.R).
#
# Reproduces fix_machine_classification.R / compile_databases.R:
# - "Outra exclusão" + withdrawal reason -> WTH; protocol-violation reasons ->
#   VIO; other species (exclusion reason, or vivax/ovale/malariae in "Outra
#   Especie" at any visit, from that day) -> SPP; no reason and incomplete follow-up -> LFU; no
#   reason and complete follow-up -> not excluded.
# - Negative slides recorded only in "Outra Especie" -> parasitaemia 0.
# - Patient codes "BD2391" -> "BD23-091".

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

# corrections agreed with the study team (Mateusz, Dec 2026): parasitaemia found
# on the final classification form but not on the visit form
fix_par <- data.frame(id  = c("LL23-006", "LL23-010", "ZP23-067"),
                      visit = c("d21", "d21", "d35"),
                      value = c(106, 62, 5107))
for (k in seq_len(nrow(fix_par))) clin[clin$id == fix_par$id[k], paste0("parasitemia_", fix_par$visit[k])] <- fix_par$value[k]
# end-of-follow-up slide missing, final classification form filed as ACPR (negative slide)
clin$parasitemia_d28[clin$id == "BL23-254"] <- 0
clin$parasitemia_d42[clin$id == "ZP23-012"] <- 0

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

# other Plasmodium species during follow-up (WHO 2009: withdrawal) -> SPP from the
# day it was seen ("Outra Especie" = vivax, ovale, malariae, including mixed entries
# such as "vivax negativo"). A falciparum failure before that day still stands in the app.
other_sp <- function(x) !is.na(x) & grepl("vivax|ovale|malariae|knowlesi", x, ignore.case = TRUE)
spp_day <- rep(NA_real_, nrow(clin))
for (v in names(visits)) {
  sp <- getcol(paste("Outra Especie", visits[[v]]))
  dd <- if (v %in% names(sched)) rep(sched[[v]], nrow(clin)) else clin[[paste0("day_", v)]]
  hit <- other_sp(sp) & !is.na(dd)
  spp_day[hit] <- pmin(spp_day[hit], dd[hit], na.rm = TRUE)
}
# patients with another species, and how they were coded before
data.frame(id = clin$id, spp_day, code_before = clin$exclusion_code)[!is.na(spp_day), ]
set_spp <- !is.na(spp_day) & (is.na(clin$exclusion_code) | clin$exclusion_code %in% c("LFU", "SPP"))
clin$exclusion_code[set_spp] <- "SPP"
clin$exclusion_day <- ifelse(set_spp, spp_day, NA)
# entries of "Outra Especie" that are neither a species nor "negativo" (check by hand)
sp_all <- unlist(lapply(visits, function(sfx) getcol(paste("Outra Especie", sfx))))
sort(unique(sp_all[!is.na(sp_all) & !sp_all %in% c("falciparum", "negativo")]))

# exclusions agreed with the study team: too little data (BL23-295, LL23-031, BL23-380);
# BD23-090: persistent vomiting on day 2 without microscopy -> lost to follow-up.
# BL23-205 and BL23-206 ("Outra exclusão" without reason, complete data) are classified
# from the visit data (ACPR) by the rule above.
clin$exclusion_code[clin$id %in% c("BL23-295", "LL23-031", "BL23-380", "BD23-090")] <- "LFU"

# check against the site's final classification ("Classification"), which the study
# team uses for the efficacy endpoints: list every disagreement and look at it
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
write.xlsx(list(Data = clin), file.path(dir_out, "clinical.xlsx"))
write.xlsx(list(Data = geno, Markers = default_markers()), file.path(dir_out, "genotypes.xlsx"))
write.xlsx(list(Data = conc), file.path(dir_out, "concentration.xlsx"))

# ---- Check that they read cleanly -------------------------------------------------------------
chk_clin <- read_clinical(file.path(dir_out, "clinical.xlsx"))
chk_geno <- read_genotypes(file.path(dir_out, "genotypes.xlsx"), clinical_ids = chk_clin$data$id)
chk_conc <- read_concentration(file.path(dir_out, "concentration.xlsx"), clinical_ids = chk_clin$data$id)
rbind(chk_clin$issues, chk_geno$issues, chk_conc$issues)
table(classify_who(chk_clin$data)$who_class)
