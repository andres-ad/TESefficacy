# Input templates (xlsx) in English, Portuguese or French.

.instructions <- function(type, lang) {
  en <- list(
    clinical = c(
      "One row per patient. Do not rename columns (the order does not matter); leave optional columns empty or delete them if not collected.",
      "Visits: d<day> are scheduled visits (d0, d1, d2, d3, d7, ... d42 in the template) and u<n> unscheduled visits (u1, u2, u3). Other visits can be added with the same naming (e.g. day_d63, parasitemia_d63, fever_d63 for 63-day follow-up; day_u4, parasitemia_u4, ... for more unscheduled visits). Delete the d35/d42 columns or leave them empty if follow-up is 28 days.",
      "For scheduled visits, the 'day' column may be left empty (the nominal day is used). For unscheduled visits, 'day' is required.",
      "Parasitaemia: asexual P. falciparum per \u00b5L. Write 0 for a negative slide. Leave empty if the visit did not happen or no slide was read.",
      "Fever: 1 = axillary temperature >= 37.5 \u00b0C, 0 = no fever. If fever is empty and temperature is given, fever is derived from temperature.",
      "Exclusion code: leave empty for patients who were not excluded. WTH = withdrawal of consent; VIO = protocol violation (incomplete treatment, other antimalarial, intercurrent illness, danger signs without parasitaemia); SPP = non-falciparum species during follow-up; LFU = lost to follow-up.",
      "Do NOT enter the final WHO classification: the application derives ETF, LCF, LPF, ACPR and LFU from the visit data.",
      "Drug: use the codes in the drug table (AL, ASAQ, DHAP, ASPY by default). Other drugs can be added to the drug table.",
      "Example rows are fictitious: delete them before entering data."),
    genotypes = c(
      "Long format: one row per allele (id, day, marker, locus, allele). A sample with several alleles at a locus has several rows. A sample in which nothing was detected has one row with marker, locus and allele empty.",
      "locus: the locus or amplicon target. marker: the allelic family of fragment-size markers (K1, MAD20, RO33 for msp1; FC27, IC or 3D7 for msp2); leave it empty for other loci (glurp, POLYA, microsatellites, amplicon targets).",
      "Capillary electrophoresis / gel: alleles are fragment sizes (bp). The Markers sheet gives the tolerance (bp) within which two fragments are the same allele; edit it to describe your panel.",
      "Amplicon sequencing or any categorical genotype: alleles are identifiers or sequences, compared exactly. Loci with non-numeric alleles are detected automatically. Output of amplicon pipelines (allele_data.txt or allele_data_collapsed.txt) can be uploaded directly in the application with a sample sheet instead of this template.",
      "pcr_density (optional): qPCR parasite density per \u00b5L, repeated on the rows of the sample or given on one of them; 0 if PCR negative.",
      "Wide files (one row per sample with <marker>_<n> allele columns, e.g. K1_1, K1_2, POLYA_1) are also accepted and converted.",
      "Example rows are fictitious: delete them before entering data."),
    concentration = c(
      "One row per patient with a day 7 drug concentration (e.g. lumefantrine in AL arms, piperaquine in DHAP arms).",
      "The drug arms, analyte name, unit and threshold are set in the application (default: lumefantrine in AL, \u00b5g/mL, 0.2).",
      "For values below the limit of quantification, write the value reported by the laboratory (or 0) and TRUE in below_loq."),
    ampseq_samples = c(
      "Sample sheet for amplicon sequencing allele files (allele_data.txt or allele_data_collapsed.txt): one row per sequenced sample.",
      "sample_name must be written exactly as in the allele file. Samples of the allele file that are not in this sheet (e.g. controls) are ignored.",
      "Several sample names for the same patient and day (replicates) are combined.",
      "Example rows are fictitious: delete them before entering data."),
    drugs = c(
      "Drug table: one row per drug, with the follow-up length (28 or 42 days) and the number of doses per day.",
      "Dosing bands: mg of the artemisinin component per dose, by weight band (lower bound inclusive, upper bound exclusive). Use Inf for no upper limit.")
  )
  pt <- list(
    clinical = c(
      "Uma linha por paciente. N\u00e3o mude o nome das colunas (a ordem n\u00e3o importa); deixe vazias ou elimine as colunas opcionais n\u00e3o recolhidas.",
      "Visitas: d<dia> s\u00e3o visitas programadas (d0, d1, d2, d3, d7, ... d42 no modelo) e u<n> visitas n\u00e3o programadas (u1, u2, u3). Podem acrescentar-se outras visitas com a mesma nomenclatura (por exemplo dia_d63, parasitemia_d63, febre_d63 para seguimento de 63 dias; dia_u4, parasitemia_u4, ... para mais visitas n\u00e3o programadas). Elimine as colunas d35/d42 ou deixe-as vazias se o seguimento for de 28 dias.",
      "Nas visitas programadas, a coluna 'dia' pode ficar vazia (usa-se o dia nominal). Nas visitas n\u00e3o programadas, 'dia' \u00e9 obrigat\u00f3rio.",
      "Parasitemia: P. falciparum assexuados por \u00b5L. Escreva 0 se a l\u00e2mina for negativa. Deixe vazio se a visita n\u00e3o ocorreu ou a l\u00e2mina n\u00e3o foi lida.",
      "Febre: 1 = temperatura axilar >= 37,5 \u00b0C, 0 = sem febre. Se febre estiver vazia e houver temperatura, a febre \u00e9 calculada a partir da temperatura.",
      "C\u00f3digo de exclus\u00e3o: deixe vazio se o paciente n\u00e3o foi exclu\u00eddo. WTH = retirada do consentimento; VIO = viola\u00e7\u00e3o do protocolo (tratamento incompleto, outro antimal\u00e1rico, doen\u00e7a intercorrente, sinais de perigo sem parasitemia); SPP = esp\u00e9cie n\u00e3o falciparum durante o seguimento; LFU = perdido no seguimento.",
      "N\u00c3O introduza a classifica\u00e7\u00e3o final da OMS: a aplica\u00e7\u00e3o calcula ETF, LCF, LPF, ACPR e LFU a partir dos dados das visitas.",
      "F\u00e1rmaco: use os c\u00f3digos da tabela de f\u00e1rmacos (AL, ASAQ, DHAP, ASPY por defeito). Podem acrescentar-se outros f\u00e1rmacos \u00e0 tabela.",
      "As linhas de exemplo s\u00e3o fict\u00edcias: elimine-as antes de introduzir os dados."),
    genotypes = c(
      "Formato longo: uma linha por alelo (codigo, dia, marcador, loco, alelo). Uma amostra com v\u00e1rios alelos num loco tem v\u00e1rias linhas. Uma amostra em que nada foi detectado tem uma linha com marcador, loco e alelo vazios.",
      "loco: o loco ou alvo de amplic\u00e3o. marcador: a fam\u00edlia al\u00e9lica dos marcadores de tamanho de fragmento (K1, MAD20, RO33 para msp1; FC27, IC ou 3D7 para msp2); deixe vazio para os outros loci (glurp, POLYA, microssat\u00e9lites, alvos de amplic\u00f5es).",
      "Electroforese capilar / gel: os alelos s\u00e3o tamanhos de fragmento (pb). A folha Marcadores indica a toler\u00e2ncia (pb) dentro da qual dois fragmentos s\u00e3o o mesmo alelo; edite-a para descrever o seu painel.",
      "Sequencia\u00e7\u00e3o de amplic\u00f5es ou qualquer gen\u00f3tipo categ\u00f3rico: os alelos s\u00e3o identificadores ou sequ\u00eancias, comparados exactamente. Os loci com alelos n\u00e3o num\u00e9ricos s\u00e3o detectados automaticamente. Os resultados das pipelines de amplic\u00f5es (allele_data.txt ou allele_data_collapsed.txt) podem ser carregados directamente na aplica\u00e7\u00e3o com uma folha de amostras, em vez deste modelo.",
      "densidade_qpcr (opcional): densidade parasit\u00e1ria por qPCR por \u00b5L, repetida nas linhas da amostra ou indicada numa delas; 0 se PCR negativo.",
      "Tamb\u00e9m s\u00e3o aceites ficheiros largos (uma linha por amostra com colunas de alelos <marcador>_<n>, por exemplo K1_1, K1_2, POLYA_1), que s\u00e3o convertidos.",
      "As linhas de exemplo s\u00e3o fict\u00edcias: elimine-as antes de introduzir os dados."),
    concentration = c(
      "Uma linha por paciente com concentra\u00e7\u00e3o do f\u00e1rmaco no dia 7 (por exemplo, lumefantrina nos bra\u00e7os AL, piperaquina nos bra\u00e7os DHAP).",
      "Os bra\u00e7os, o nome do analito, a unidade e o limiar definem-se na aplica\u00e7\u00e3o (por defeito: lumefantrina em AL, \u00b5g/mL, 0,2).",
      "Para valores abaixo do limite de quantifica\u00e7\u00e3o, escreva o valor indicado pelo laborat\u00f3rio (ou 0) e TRUE em abaixo_lq."),
    ampseq_samples = c(
      "Folha de amostras para os ficheiros de alelos de sequencia\u00e7\u00e3o de amplic\u00f5es (allele_data.txt ou allele_data_collapsed.txt): uma linha por amostra sequenciada.",
      "nome_amostra deve ser escrito exactamente como no ficheiro de alelos. As amostras do ficheiro de alelos que n\u00e3o est\u00e3o nesta folha (por exemplo controlos) s\u00e3o ignoradas.",
      "V\u00e1rios nomes de amostra para o mesmo paciente e dia (r\u00e9plicas) s\u00e3o combinados.",
      "As linhas de exemplo s\u00e3o fict\u00edcias: elimine-as antes de introduzir os dados."),
    drugs = c(
      "Tabela de f\u00e1rmacos: uma linha por f\u00e1rmaco, com a dura\u00e7\u00e3o do seguimento (28 ou 42 dias) e o n\u00famero de doses por dia.",
      "Faixas de dose: mg do componente artemisinina por dose, por faixa de peso (limite inferior inclu\u00eddo, superior exclu\u00eddo). Use Inf quando n\u00e3o h\u00e1 limite superior.")
  )
  fr <- list(
    clinical = c(
      "Une ligne par patient. Ne renommez pas les colonnes (l'ordre n'a pas d'importance) ; laissez vides ou supprimez les colonnes facultatives non recueillies.",
      "Visites : d<jour> sont les visites programm\u00e9es (d0, d1, d2, d3, d7, ... d42 dans le mod\u00e8le) et u<n> les visites non programm\u00e9es (u1, u2, u3). D'autres visites peuvent \u00eatre ajout\u00e9es avec la m\u00eame nomenclature (par exemple jour_d63, parasitemie_d63, fievre_d63 pour un suivi de 63 jours ; jour_u4, parasitemie_u4, ... pour d'autres visites non programm\u00e9es). Supprimez les colonnes d35/d42 ou laissez-les vides si le suivi est de 28 jours.",
      "Pour les visites programm\u00e9es, la colonne 'jour' peut rester vide (le jour nominal est utilis\u00e9). Pour les visites non programm\u00e9es, 'jour' est obligatoire.",
      "Parasit\u00e9mie : P. falciparum asexu\u00e9s par \u00b5L. \u00c9crivez 0 si la lame est n\u00e9gative. Laissez vide si la visite n'a pas eu lieu ou si aucune lame n'a \u00e9t\u00e9 lue.",
      "Fi\u00e8vre : 1 = temp\u00e9rature axillaire >= 37,5 \u00b0C, 0 = pas de fi\u00e8vre. Si fi\u00e8vre est vide et que la temp\u00e9rature est renseign\u00e9e, la fi\u00e8vre est d\u00e9duite de la temp\u00e9rature.",
      "Code d'exclusion : laissez vide pour les patients non exclus. WTH = retrait du consentement ; VIO = violation du protocole (traitement incomplet, autre antipaludique, maladie intercurrente, signes de danger sans parasit\u00e9mie) ; SPP = esp\u00e8ce non falciparum pendant le suivi ; LFU = perdu de vue.",
      "N'introduisez PAS la classification finale de l'OMS : l'application d\u00e9duit ETF, LCF, LPF, ACPR et LFU des donn\u00e9es des visites.",
      "M\u00e9dicament : utilisez les codes de la table des m\u00e9dicaments (AL, ASAQ, DHAP, ASPY par d\u00e9faut). D'autres m\u00e9dicaments peuvent \u00eatre ajout\u00e9s \u00e0 la table.",
      "Les lignes d'exemple sont fictives : supprimez-les avant de saisir les donn\u00e9es."),
    genotypes = c(
      "Format long : une ligne par all\u00e8le (code, jour, marqueur, locus, allele). Un \u00e9chantillon avec plusieurs all\u00e8les \u00e0 un locus a plusieurs lignes. Un \u00e9chantillon dans lequel rien n'a \u00e9t\u00e9 d\u00e9tect\u00e9 a une ligne avec marqueur, locus et allele vides.",
      "locus : le locus ou la cible d'amplicon. marqueur : la famille all\u00e9lique des marqueurs de taille de fragment (K1, MAD20, RO33 pour msp1 ; FC27, IC ou 3D7 pour msp2) ; laissez vide pour les autres loci (glurp, POLYA, microsatellites, cibles d'amplicons).",
      "\u00c9lectrophor\u00e8se capillaire / gel : les all\u00e8les sont des tailles de fragment (pb). La feuille Marqueurs indique la tol\u00e9rance (pb) dans laquelle deux fragments sont le m\u00eame all\u00e8le ; modifiez-la pour d\u00e9crire votre panel.",
      "S\u00e9quen\u00e7age d'amplicons ou tout g\u00e9notype cat\u00e9goriel : les all\u00e8les sont des identifiants ou des s\u00e9quences, compar\u00e9s exactement. Les loci \u00e0 all\u00e8les non num\u00e9riques sont d\u00e9tect\u00e9s automatiquement. Les r\u00e9sultats des pipelines d'amplicons (allele_data.txt ou allele_data_collapsed.txt) peuvent \u00eatre charg\u00e9s directement dans l'application avec une feuille d'\u00e9chantillons, \u00e0 la place de ce mod\u00e8le.",
      "densite_qpcr (facultatif) : densit\u00e9 parasitaire par qPCR par \u00b5L, r\u00e9p\u00e9t\u00e9e sur les lignes de l'\u00e9chantillon ou indiqu\u00e9e sur l'une d'elles ; 0 si PCR n\u00e9gative.",
      "Les fichiers larges (une ligne par \u00e9chantillon avec des colonnes d'all\u00e8les <marqueur>_<n>, par exemple K1_1, K1_2, POLYA_1) sont aussi accept\u00e9s et convertis.",
      "Les lignes d'exemple sont fictives : supprimez-les avant de saisir les donn\u00e9es."),
    concentration = c(
      "Une ligne par patient avec une concentration du m\u00e9dicament au jour 7 (par exemple, lum\u00e9fantrine dans les bras AL, pip\u00e9raquine dans les bras DHAP).",
      "Les bras, le nom de l'analyte, l'unit\u00e9 et le seuil se d\u00e9finissent dans l'application (par d\u00e9faut : lum\u00e9fantrine dans AL, \u00b5g/mL, 0,2).",
      "Pour les valeurs inf\u00e9rieures \u00e0 la limite de quantification, \u00e9crivez la valeur rendue par le laboratoire (ou 0) et TRUE dans inferieur_lq."),
    ampseq_samples = c(
      "Feuille d'\u00e9chantillons pour les fichiers d'all\u00e8les de s\u00e9quen\u00e7age d'amplicons (allele_data.txt ou allele_data_collapsed.txt) : une ligne par \u00e9chantillon s\u00e9quenc\u00e9.",
      "nom_echantillon doit \u00eatre \u00e9crit exactement comme dans le fichier d'all\u00e8les. Les \u00e9chantillons du fichier d'all\u00e8les absents de cette feuille (par exemple des contr\u00f4les) sont ignor\u00e9s.",
      "Plusieurs noms d'\u00e9chantillon pour le m\u00eame patient et le m\u00eame jour (r\u00e9plicats) sont combin\u00e9s.",
      "Les lignes d'exemple sont fictives : supprimez-les avant de saisir les donn\u00e9es."),
    drugs = c(
      "Table des m\u00e9dicaments : une ligne par m\u00e9dicament, avec la dur\u00e9e du suivi (28 ou 42 jours) et le nombre de doses par jour.",
      "Tranches de dose : mg du d\u00e9riv\u00e9 de l'art\u00e9misinine par dose, par tranche de poids (borne inf\u00e9rieure incluse, borne sup\u00e9rieure exclue). Utilisez Inf s'il n'y a pas de limite sup\u00e9rieure.")
  )
  list(en = en, pt = pt, fr = fr)[[lang]][[type]]
}

# Sheet names and labels of the templates
.tpl_labels <- function(lang) {
  list(
    en = list(data = "Data", dict = "Dictionary", ins = "Instructions", codes = "Exclusion_codes", markers = "Markers",
              bands = "Dosing_bands", yes = "yes", no = "no", dict_cols = c("column", "type", "required", "description")),
    pt = list(data = "Dados", dict = "Dicionario", ins = "Instrucoes", codes = "Codigos_exclusao", markers = "Marcadores",
              bands = "Faixas_dose", yes = "sim", no = "n\u00e3o", dict_cols = c("coluna", "tipo", "obrigatoria", "descricao")),
    fr = list(data = "Donn\u00e9es", dict = "Dictionnaire", ins = "Instructions", codes = "Codes_exclusion", markers = "Marqueurs",
              bands = "Tranches_dose", yes = "oui", no = "non", dict_cols = c("colonne", "type", "obligatoire", "description"))
  )[[lang]]
}

.example_clinical <- function() {
  d <- clinical_dictionary()
  ex <- as.data.frame(matrix(NA, nrow = 2, ncol = nrow(d), dimnames = list(NULL, d$key)))
  ex$id <- c("EX-001", "EX-002"); ex$site <- c("Site A", "Site A"); ex$drug <- c("AL", "AL")
  ex$enrol_date <- c("2024-01-15", "2024-01-16"); ex$age_years <- c(4.5, 7.2)
  ex$sex <- c("F", "M"); ex$weight_kg <- c(15.2, 21.0)
  days <- c(d0 = 0, d1 = 1, d2 = 2, d3 = 3, d7 = 7, d14 = 14, d21 = 21, d28 = 28)
  for (v in names(days)) {
    ex[[paste0("day_", v)]] <- days[[v]]
    ex[[paste0("fever_", v)]] <- 0
  }
  ex$fever_d0 <- c(1, 1)
  ex[1, paste0("parasitemia_", names(days))] <- c(45200, 3100, 120, 0, 0, 0, 0, 0)
  ex[2, paste0("parasitemia_", names(days))] <- c(12850, 900, 0, 0, 0, 0, 2400, NA)
  ex$fever_d21[2] <- 1
  ex$day_d28[2] <- NA; ex$fever_d28[2] <- NA
  ex$hb_d0 <- c(9.8, 10.4)
  ex
}

.example_genotypes <- function() {
  data.frame(id = "EX-002",
             day = c(0, 0, 0, 0, 0, 21, 21, 21, 21, 21),
             pcr_density = c(15320.5, NA, NA, NA, NA, 2210.8, NA, NA, NA, NA),
             marker = c("K1", "RO33", "IC", "IC", NA, "MAD20", "RO33", "FC27", "IC", NA),
             locus = c("msp1", "msp1", "msp2", "msp2", "POLYA", "msp1", "msp1", "msp2", "msp2", "POLYA"),
             allele = c(201, 126, 528, 545, 159, 219, 126, 372, 561, 153), stringsAsFactors = FALSE)
}

.example_ampseq_samples <- function() {
  data.frame(sample_name = c("EX-002-D0_S1", "EX-002-D21_S2"), id = "EX-002", day = c(0, 21),
             pcr_density = c(15320.5, 2210.8), stringsAsFactors = FALSE)
}

.example_conc <- function() {
  data.frame(id = c("EX-001", "EX-002"), d7_conc = c(0.412, 0.098), blq = c(FALSE, FALSE))
}

.rename_to_lang <- function(df, dict, lang) {
  hdr <- dict[[lang]][match(names(df), dict$key)]
  names(df) <- ifelse(is.na(hdr), names(df), hdr)
  df
}

.write_template <- function(path, data, dict, instructions, lang, extra_sheets = list()) {
  wb <- openxlsx::createWorkbook()
  hs <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#1a1a1a", fontColour = "white")
  lb <- .tpl_labels(lang)
  sheet_data <- lb$data
  openxlsx::addWorksheet(wb, sheet_data)
  openxlsx::writeData(wb, sheet_data, data, headerStyle = hs)
  openxlsx::freezePane(wb, sheet_data, firstRow = TRUE, firstCol = TRUE)
  openxlsx::setColWidths(wb, sheet_data, cols = seq_len(ncol(data)), widths = "auto")
  for (nm in names(extra_sheets)) {
    openxlsx::addWorksheet(wb, nm)
    openxlsx::writeData(wb, nm, extra_sheets[[nm]], headerStyle = hs)
    openxlsx::setColWidths(wb, nm, cols = seq_len(ncol(extra_sheets[[nm]])), widths = "auto")
  }
  if (!is.null(dict)) {
    sheet_dict <- lb$dict
    dd <- data.frame(
      column = dict[[lang]], type = dict$type,
      required = ifelse(dict$required, lb$yes, lb$no),
      description = dict[[paste0("desc_", lang)]], stringsAsFactors = FALSE)
    names(dd) <- lb$dict_cols
    openxlsx::addWorksheet(wb, sheet_dict)
    openxlsx::writeData(wb, sheet_dict, dd, headerStyle = hs)
    openxlsx::setColWidths(wb, sheet_dict, cols = 1:4, widths = c(28, 12, 12, 100))
  }
  sheet_ins <- lb$ins
  openxlsx::addWorksheet(wb, sheet_ins)
  openxlsx::writeData(wb, sheet_ins, data.frame(x = instructions), colNames = FALSE)
  openxlsx::setColWidths(wb, sheet_ins, cols = 1, widths = 140)
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}

#' Write an input template
#'
#' @param type one of "clinical", "genotypes", "concentration", "drugs"
#' @param path output .xlsx path
#' @param lang "en", "pt" or "fr"
#' @export
write_template <- function(type = c("clinical", "genotypes", "concentration", "drugs", "ampseq_samples"),
                           path, lang = c("en", "pt", "fr")) {
  type <- match.arg(type); lang <- match.arg(lang)
  lb <- .tpl_labels(lang)
  ins <- .instructions(type, lang)
  if (type == "clinical") {
    dict <- clinical_dictionary()
    ex <- .rename_to_lang(.example_clinical(), dict, lang)
    codes <- tes_exclusion_codes()
    codes <- data.frame(code = codes$code, description = codes[[lang]])
    # optional site information (rows of Table 2): one row per site, column names in English
    st <- unique(.example_clinical()$site)
    sites <- data.frame(site = st, transmission_stratum = rep(c("Low", "Moderate"), length.out = length(st)),
                        incidence_per_1000 = rep(NA_real_, length(st)), age_eligibility = rep("6\u201359 months", length(st)),
                        incidence_note = rep(NA_character_, length(st)))
    extra <- setNames(list(codes, sites), c(lb$codes, if (lang == "pt") "Locais" else "Sites"))
    .write_template(path, ex, dict, ins, lang, extra)
  } else if (type == "genotypes") {
    dict <- genotype_dictionary()
    ex <- .rename_to_lang(.example_genotypes(), dict, lang)
    mk <- default_markers()
    .write_template(path, ex, dict, ins, lang,
                    setNames(list(mk), lb$markers))
  } else if (type == "ampseq_samples") {
    dict <- ampseq_sample_dictionary()
    ex <- .rename_to_lang(.example_ampseq_samples(), dict, lang)
    .write_template(path, ex, dict, ins, lang)
  } else if (type == "concentration") {
    dict <- concentration_dictionary()
    ex <- .rename_to_lang(.example_conc(), dict, lang)
    .write_template(path, ex, dict, ins, lang)
  } else {
    .write_template(path, default_drugs(), NULL, ins, lang,
                    setNames(list(default_dosing_bands()), lb$bands))
  }
}
