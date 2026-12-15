# Configuration: visits, column dictionaries (EN/PT), drugs, dosing bands, markers.

#' Default visit identifiers of the clinical template
#'
#' Scheduled visits are "d<day>" (nominal day); unscheduled visits "u<n>".
#' The template can be extended with more columns (e.g. d49, d56, d63, u4):
#' visits are detected from the column names.
#' @export
default_visit_ids <- function() {
  c("d0", "d1", "d2", "d3", "d7", "d14", "d21", "d28", "d35", "d42", "u1", "u2", "u3")
}

#' Visit table (identifier, nominal day, scheduled)
#' @param ids visit identifiers ("d<day>" or "u<n>")
#' @export
tes_visits <- function(ids = default_visit_ids()) {
  ids <- unique(ids[grepl("^[du][0-9]+$", ids)])
  sched <- startsWith(ids, "d")
  num <- as.numeric(substring(ids, 2))
  o <- order(!sched, num)
  data.frame(visit = ids[o], nominal = ifelse(sched, num, NA)[o], scheduled = sched[o],
             stringsAsFactors = FALSE)
}

# Visit identifiers present in a data frame with internal keys
.visit_ids <- function(df) {
  v <- sub("^(day|parasitemia|fever|temperature|danger|hb)_", "",
           grep("^(day|parasitemia|fever|temperature|danger|hb)_[du][0-9]+$", names(df), value = TRUE))
  tes_visits(c(default_visit_ids(), v))$visit
}

# Exclusion codes accepted in the clinical template
tes_exclusion_codes <- function() {
  data.frame(
    code = c("WTH", "VIO", "SPP", "LFU"),
    en   = c("Withdrawal of consent", "Protocol violation (incomplete treatment, other antimalarial, intercurrent illness, ...)",
             "Non-falciparum species during follow-up (without P. falciparum on the same slide)", "Lost to follow-up"),
    pt   = c("Retirada do consentimento", "Viola\u00e7\u00e3o do protocolo (tratamento incompleto, outro antimal\u00e1rico, doen\u00e7a intercorrente, ...)",
             "Esp\u00e9cie n\u00e3o falciparum durante o seguimento (sem P. falciparum na mesma l\u00e2mina)", "Perdido no seguimento"),
    fr   = c("Retrait du consentement", "Violation du protocole (traitement incomplet, autre antipaludique, maladie intercurrente, ...)",
             "Esp\u00e8ce non falciparum pendant le suivi (sans P. falciparum sur la m\u00eame lame)", "Perdu de vue"),
    stringsAsFactors = FALSE
  )
}

# ---------------------------------------------------------------------------
# Column dictionaries. `key` is the internal name; `en`/`pt`/`fr` are the template
# headers. Visit-level variables are expanded for every visit in tes_visits().
# ---------------------------------------------------------------------------

.clin_patient_cols <- function() {
  data.frame(
    key = c("id", "site", "drug", "enrol_date", "age_years", "sex", "weight_kg",
            "height_cm", "muac_cm", "exclusion_code", "exclusion_day"),
    en  = c("id", "site", "drug", "enrolment_date", "age_years", "sex", "weight_kg",
            "height_cm", "muac_cm", "exclusion_code", "exclusion_day"),
    pt  = c("codigo", "local", "farmaco", "data_entrada", "idade_anos", "sexo", "peso_kg",
            "altura_cm", "pb_cm", "codigo_exclusao", "dia_exclusao"),
    fr  = c("code", "site", "medicament", "date_inclusion", "age_ans", "sexe", "poids_kg",
            "taille_cm", "pb_cm", "code_exclusion", "jour_exclusion"),
    type = c("character", "character", "character", "date", "numeric", "character", "numeric",
             "numeric", "numeric", "character", "numeric"),
    required = c(TRUE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE),
    desc_en = c(
      "Unique patient code",
      "Study site (e.g. province)",
      "Drug code; must match the drug table (AL, ASAQ, DHAP, ASPY by default)",
      "Date of enrolment (YYYY-MM-DD)",
      "Age in years (decimals allowed)",
      "F or M",
      "Body weight on day 0 (kg)",
      "Height or length on day 0 (cm), optional",
      "Mid-upper arm circumference on day 0 (cm), optional",
      "Leave empty if not excluded. WTH, VIO, SPP or LFU (see Instructions)",
      "Day of withdrawal, protocol violation or other-species infection, optional. Kaplan-Meier censoring: SPP on this day; WTH and VIO on the last scheduled visit on or before this day. A slide with P. falciparum and another species is a falciparum recurrence: record the parasitaemia, not SPP"),
    desc_pt = c(
      "C\u00f3digo \u00fanico do paciente",
      "Local do estudo (por exemplo, prov\u00edncia)",
      "C\u00f3digo do f\u00e1rmaco; deve existir na tabela de f\u00e1rmacos (AL, ASAQ, DHAP, ASPY por defeito)",
      "Data de entrada (AAAA-MM-DD)",
      "Idade em anos (decimais permitidos)",
      "F ou M",
      "Peso no dia 0 (kg)",
      "Altura ou comprimento no dia 0 (cm), opcional",
      "Per\u00edmetro braquial no dia 0 (cm), opcional",
      "Deixar vazio se n\u00e3o exclu\u00eddo. WTH, VIO, SPP ou LFU (ver Instru\u00e7\u00f5es)",
      "Dia da retirada, viola\u00e7\u00e3o do protocolo ou infe\u00e7\u00e3o por outra esp\u00e9cie, opcional. Censura Kaplan-Meier: SPP neste dia; WTH e VIO na \u00faltima visita programada at\u00e9 este dia. Uma l\u00e2mina com P. falciparum e outra esp\u00e9cie \u00e9 uma recorr\u00eancia de falciparum: registar a parasitemia, n\u00e3o SPP"),
    desc_fr = c(
      "Code unique du patient",
      "Site de l'\u00e9tude (par exemple, province)",
      "Code du m\u00e9dicament ; doit figurer dans la table des m\u00e9dicaments (AL, ASAQ, DHAP, ASPY par d\u00e9faut)",
      "Date d'inclusion (AAAA-MM-JJ)",
      "\u00c2ge en ann\u00e9es (d\u00e9cimales autoris\u00e9es)",
      "F ou M",
      "Poids au jour 0 (kg)",
      "Taille ou longueur au jour 0 (cm), facultatif",
      "P\u00e9rim\u00e8tre brachial au jour 0 (cm), facultatif",
      "Laisser vide si non exclu. WTH, VIO, SPP ou LFU (voir Instructions)",
      "Jour du retrait, de la violation du protocole ou de l'infection par une autre esp\u00e8ce, facultatif. Censure de Kaplan-Meier : SPP \u00e0 ce jour ; WTH et VIO \u00e0 la derni\u00e8re visite programm\u00e9e jusqu'\u00e0 ce jour. Une lame avec P. falciparum et une autre esp\u00e8ce est une r\u00e9currence de falciparum : saisir la parasit\u00e9mie, pas SPP"),
    stringsAsFactors = FALSE
  )
}

.clin_visit_vars <- function() {
  data.frame(
    var = c("day", "parasitemia", "fever", "temperature", "danger", "hb"),
    en  = c("day", "parasitemia", "fever", "temperature", "danger_signs", "hb"),
    pt  = c("dia", "parasitemia", "febre", "temperatura", "sinais_perigo", "hemoglobina"),
    fr  = c("jour", "parasitemie", "fievre", "temperature", "signes_danger", "hemoglobine"),
    type = c("numeric", "numeric", "numeric", "numeric", "numeric", "numeric"),
    required_d0 = c(FALSE, TRUE, FALSE, FALSE, FALSE, FALSE),
    desc_en = c(
      "Actual day of the visit relative to day 0 (required for unscheduled visits)",
      "Asexual P. falciparum parasites per \u00b5L; 0 if the slide is negative; empty if not done. If only positivity was recorded, write pos / neg (density-based ETF criteria are then not evaluable)",
      "1 if axillary temperature >= 37.5 \u00b0C (or fever by protocol definition), 0 otherwise",
      "Axillary temperature (\u00b0C), optional; used if fever is empty",
      "1 if danger signs or severe malaria, 0 otherwise; optional",
      "Haemoglobin (g/dL), optional"),
    desc_pt = c(
      "Dia real da visita em rela\u00e7\u00e3o ao dia 0 (obrigat\u00f3rio nas visitas n\u00e3o programadas)",
      "Parasitas assexuados de P. falciparum por \u00b5L; 0 se a l\u00e2mina for negativa; vazio se n\u00e3o realizado. Se s\u00f3 se registou a positividade, escreva pos / neg (os crit\u00e9rios de ETF baseados na densidade n\u00e3o s\u00e3o avali\u00e1veis)",
      "1 se temperatura axilar >= 37,5 \u00b0C (ou febre segundo o protocolo), 0 caso contr\u00e1rio",
      "Temperatura axilar (\u00b0C), opcional; usada se febre estiver vazia",
      "1 se sinais de perigo ou mal\u00e1ria grave, 0 caso contr\u00e1rio; opcional",
      "Hemoglobina (g/dL), opcional"),
    desc_fr = c(
      "Jour r\u00e9el de la visite par rapport au jour 0 (obligatoire pour les visites non programm\u00e9es)",
      "Parasites asexu\u00e9s de P. falciparum par \u00b5L ; 0 si la lame est n\u00e9gative ; vide si non r\u00e9alis\u00e9. Si seule la positivit\u00e9 a \u00e9t\u00e9 enregistr\u00e9e, \u00e9crire pos / neg (les crit\u00e8res d'ETF fond\u00e9s sur la densit\u00e9 ne sont alors pas \u00e9valuables)",
      "1 si temp\u00e9rature axillaire >= 37,5 \u00b0C (ou fi\u00e8vre selon le protocole), 0 sinon",
      "Temp\u00e9rature axillaire (\u00b0C), facultatif ; utilis\u00e9e si fi\u00e8vre est vide",
      "1 si signes de danger ou paludisme grave, 0 sinon ; facultatif",
      "H\u00e9moglobine (g/dL), facultatif"),
    stringsAsFactors = FALSE
  )
}

#' Full clinical column dictionary (patient + visit-level columns)
#' @param visits visit identifiers (see [tes_visits()])
#' @export
clinical_dictionary <- function(visits = default_visit_ids()) {
  pc <- .clin_patient_cols()
  pc$visit <- NA_character_
  pc$var   <- pc$key
  vv <- .clin_visit_vars()
  vis <- tes_visits(visits)$visit
  vrows <- do.call(rbind, lapply(vis, function(v) {
    data.frame(
      key = paste0(vv$var, "_", v),
      en  = paste0(vv$en, "_", v),
      pt  = paste0(vv$pt, "_", v),
      fr  = paste0(vv$fr, "_", v),
      type = vv$type,
      required = v == "d0" & vv$required_d0,
      desc_en = paste0(vv$desc_en, " [", v, "]"),
      desc_pt = paste0(vv$desc_pt, " [", v, "]"),
      desc_fr = paste0(vv$desc_fr, " [", v, "]"),
      visit = v, var = vv$var,
      stringsAsFactors = FALSE
    )
  }))
  rbind(pc, vrows)
}

#' Genotyping (capillary electrophoresis) column dictionary
#' @export
genotype_dictionary <- function() {
  data.frame(
    key = c("id", "day", "pcr_density", "marker", "locus", "allele"),
    en  = c("id", "day", "pcr_density", "marker", "locus", "allele"),
    pt  = c("codigo", "dia", "densidade_qpcr", "marcador", "loco", "alelo"),
    fr  = c("code", "jour", "densite_qpcr", "marqueur", "locus", "allele"),
    type = c("character", "numeric", "numeric", "character", "character", "character"),
    required = c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE),
    desc_en = c(
      "Patient code (same as clinical file)",
      "Day the sample was collected (0 for day 0)",
      "Parasite density by qPCR (parasites/\u00b5L), optional; 0 if PCR negative",
      "Marker or allelic family of fragment-size markers (e.g. K1, MAD20, RO33, FC27, IC); empty for other loci",
      "Locus or amplicon target (e.g. msp1, msp2, POLYA, or the target name of an amplicon panel)",
      "One allele per row: fragment size (bp) or allele identifier/sequence. Leave empty (one row per sample) if no allele was detected"),
    desc_pt = c(
      "C\u00f3digo do paciente (o mesmo do ficheiro cl\u00ednico)",
      "Dia da colheita da amostra (0 para o dia 0)",
      "Densidade parasit\u00e1ria por qPCR (parasitas/\u00b5L), opcional; 0 se PCR negativo",
      "Marcador ou fam\u00edlia al\u00e9lica dos marcadores de tamanho de fragmento (por exemplo K1, MAD20, RO33, FC27, IC); vazio para os outros loci",
      "Loco ou alvo de amplic\u00e3o (por exemplo msp1, msp2, POLYA, ou o nome do alvo de um painel de amplic\u00f5es)",
      "Um alelo por linha: tamanho do fragmento (pb) ou identificador/sequ\u00eancia do alelo. Deixar vazio (uma linha por amostra) se nenhum alelo foi detetado"),
    desc_fr = c(
      "Code du patient (le m\u00eame que dans le fichier clinique)",
      "Jour du pr\u00e9l\u00e8vement (0 pour le jour 0)",
      "Densit\u00e9 parasitaire par qPCR (parasites/\u00b5L), facultatif ; 0 si PCR n\u00e9gative",
      "Marqueur ou famille all\u00e9lique des marqueurs de taille de fragment (par exemple K1, MAD20, RO33, FC27, IC) ; vide pour les autres loci",
      "Locus ou cible d'amplicon (par exemple msp1, msp2, POLYA, ou le nom de la cible d'un panel d'amplicons)",
      "Un all\u00e8le par ligne : taille du fragment (pb) ou identifiant/s\u00e9quence de l'all\u00e8le. Laisser vide (une ligne par \u00e9chantillon) si aucun all\u00e8le n'a \u00e9t\u00e9 d\u00e9tect\u00e9"),
    stringsAsFactors = FALSE
  )
}

#' Day 7 drug concentration column dictionary
#' @export
concentration_dictionary <- function() {
  data.frame(
    key = c("id", "d7_conc", "blq"),
    en  = c("id", "d7_concentration", "below_loq"),
    pt  = c("codigo", "concentracao_d7", "abaixo_lq"),
    fr  = c("code", "concentration_j7", "inferieur_lq"),
    type = c("character", "numeric", "logical"),
    required = c(TRUE, TRUE, FALSE),
    desc_en = c("Patient code", "Day 7 plasma concentration of the partner drug (e.g. lumefantrine, \u00b5g/mL)",
                "TRUE if below the limit of quantification"),
    desc_pt = c("C\u00f3digo do paciente", "Concentra\u00e7\u00e3o plasm\u00e1tica do f\u00e1rmaco parceiro no dia 7 (por exemplo, lumefantrina, \u00b5g/mL)",
                "TRUE se abaixo do limite de quantifica\u00e7\u00e3o"),
    desc_fr = c("Code du patient", "Concentration plasmatique du m\u00e9dicament partenaire au jour 7 (par exemple, lum\u00e9fantrine, \u00b5g/mL)",
                "TRUE si inf\u00e9rieure \u00e0 la limite de quantification"),
    stringsAsFactors = FALSE
  )
}

# ---------------------------------------------------------------------------
# Drugs and dosing bands (artemisinin component, mg per dose)
# ---------------------------------------------------------------------------

#' Default drug table
#' @export
default_drugs <- function() {
  data.frame(
    drug = c("AL", "ASAQ", "DHAP", "ASPY"),
    name = c("Artemether-lumefantrine", "Artesunate-amodiaquine",
             "Dihydroartemisinin-piperaquine", "Artesunate-pyronaridine"),
    follow_up_days = c(28, 28, 42, 42),
    artemisinin = c("artemether", "artesunate", "dihydroartemisinin", "artesunate"),
    doses_per_day = c(2, 1, 1, 1),
    stringsAsFactors = FALSE
  )
}

#' Default weight bands (mg of the artemisinin component per dose)
#'
#' Standard label dosing. Lower bound inclusive, upper bound exclusive.
#' @export
default_dosing_bands <- function() {
  b <- function(drug, lo, hi, mg) data.frame(drug = drug, min_kg = lo, max_kg = hi,
                                             mg_per_dose = mg, stringsAsFactors = FALSE)
  rbind(
    b("AL",   c(5, 15, 25, 35),               c(15, 25, 35, Inf),             c(20, 40, 60, 80)),
    b("DHAP", c(5, 8, 11, 17, 25, 36, 60, 80), c(8, 11, 17, 25, 36, 60, 80, Inf), c(20, 30, 40, 60, 80, 120, 160, 200)),
    b("ASAQ", c(4.5, 9, 18, 36),              c(9, 18, 36, Inf),              c(25, 50, 100, 200)),
    b("ASPY", c(5, 8, 15, 20, 24, 45, 65),    c(8, 15, 20, 24, 45, 65, Inf),  c(20, 40, 60, 60, 120, 180, 240))
  )
}

# ---------------------------------------------------------------------------
# Genotyping markers
# ---------------------------------------------------------------------------

#' Default marker table
#'
#' `locus` groups msp1 (K1, MAD20, RO33) and msp2 (FC27, IC/3D7) families;
#' `binning_method` is "msp_glurp" or "microsatellite" (fragment sizes, bp)
#' or "exact" (categorical alleles, e.g. amplicon sequencing haplotypes);
#' `tolerance_bp` is the maximum size difference for two fragments to be the
#' same allele (defaults follow MalReBay's repeat lengths). Other panels are
#' declared in the Markers sheet of the genotype file.
#' @export
default_markers <- function() {
  data.frame(
    marker = c("K1", "MAD20", "RO33", "FC27", "IC", "3D7", "glurp", "POLYA",
               "TA1", "PFPK2", "2490", "313", "383", "TA109"),
    locus  = c("msp1", "msp1", "msp1", "msp2", "msp2", "msp2", "glurp", "POLYA",
               "TA1", "PFPK2", "2490", "313", "383", "TA109"),
    binning_method = c(rep("msp_glurp", 7), rep("microsatellite", 7)),
    tolerance_bp = c(2, 2, 2, 2, 2, 2, 2, 3, 3, 3, 3, 2, 2, 3),
    stringsAsFactors = FALSE
  )
}

# Pretty arm labels
drug_label <- function(drug, drugs = default_drugs()) {
  nm <- drugs$name[match(drug, drugs$drug)]
  ifelse(is.na(nm), drug, paste0(nm, " (", drug, ")"))
}
