# Input templates (xlsx) in English or Portuguese.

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
      "One row per sample (day 0 and day of recurrence).",
      "Allele columns: <marker>_<n>, one allele per cell, as many columns (_1, _2, ...) as alleles detected. Add or delete columns as needed.",
      "Capillary electrophoresis / gel: alleles are fragment sizes (bp). Recognised markers: K1, MAD20, RO33 (msp1), FC27, IC or 3D7 (msp2), glurp, POLYA and the microsatellites of the Markers sheet.",
      "Amplicon sequencing or any categorical genotype: alleles are identifiers (haplotype IDs or sequences) compared exactly. Add the loci to the Markers sheet with binning_method = exact (loci with non-numeric alleles are detected as exact automatically).",
      "Markers sheet: marker, locus (markers of the same locus are pooled, e.g. the msp1 families), binning_method (msp_glurp, microsatellite or exact) and tolerance_bp (maximum size difference for two fragments to be the same allele). Edit it to describe your panel.",
      "Leave allele cells empty when no fragment was detected. If the sample was PCR negative, write 0 in pcr_density.",
      "lab_2of3 / lab_3of3 are optional laboratory calls (R, NI, IND) used only to check concordance.",
      "Example rows are fictitious: delete them before entering data."),
    concentration = c(
      "One row per patient with a day 7 drug concentration (e.g. lumefantrine in AL arms, piperaquine in DHAP arms).",
      "The drug arms, analyte name, unit and threshold are set in the application (default: lumefantrine in AL, \u00b5g/mL, 0.2).",
      "For values below the limit of quantification, write the value reported by the laboratory (or 0) and TRUE in below_loq."),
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
      "Uma linha por amostra (dia 0 e dia da recorr\u00eancia).",
      "Colunas de alelos: <marcador>_<n>, um alelo por c\u00e9lula, tantas colunas (_1, _2, ...) quantos alelos detetados. Acrescente ou elimine colunas se necess\u00e1rio.",
      "Eletroforese capilar / gel: os alelos s\u00e3o tamanhos de fragmento (pb). Marcadores reconhecidos: K1, MAD20, RO33 (msp1), FC27, IC ou 3D7 (msp2), glurp, POLYA e os microssat\u00e9lites da folha Marcadores.",
      "Sequencia\u00e7\u00e3o de amplic\u00f5es ou qualquer gen\u00f3tipo categ\u00f3rico: os alelos s\u00e3o identificadores (IDs de hapl\u00f3tipo ou sequ\u00eancias) comparados exatamente. Acrescente os locos \u00e0 folha Marcadores com binning_method = exact (os locos com alelos n\u00e3o num\u00e9ricos s\u00e3o detetados automaticamente como exact).",
      "Folha Marcadores: marker, locus (marcadores do mesmo locus s\u00e3o agrupados, por exemplo as fam\u00edlias de msp1), binning_method (msp_glurp, microsatellite ou exact) e tolerance_bp (diferen\u00e7a m\u00e1xima de tamanho para dois fragmentos serem o mesmo alelo). Edite-a para descrever o seu painel.",
      "Deixe as c\u00e9lulas vazias quando n\u00e3o for detetado nenhum fragmento. Se a amostra for PCR negativa, escreva 0 em densidade_qpcr.",
      "lab_2de3 / lab_3de3 s\u00e3o resultados opcionais do laborat\u00f3rio (R, NI, IND), usados s\u00f3 para verificar a concord\u00e2ncia.",
      "As linhas de exemplo s\u00e3o fict\u00edcias: elimine-as antes de introduzir os dados."),
    concentration = c(
      "Uma linha por paciente com concentra\u00e7\u00e3o do f\u00e1rmaco no dia 7 (por exemplo, lumefantrina nos bra\u00e7os AL, piperaquina nos bra\u00e7os DHAP).",
      "Os bra\u00e7os, o nome do analito, a unidade e o limiar definem-se na aplica\u00e7\u00e3o (por defeito: lumefantrina em AL, \u00b5g/mL, 0,2).",
      "Para valores abaixo do limite de quantifica\u00e7\u00e3o, escreva o valor indicado pelo laborat\u00f3rio (ou 0) e TRUE em abaixo_lq."),
    drugs = c(
      "Tabela de f\u00e1rmacos: uma linha por f\u00e1rmaco, com a dura\u00e7\u00e3o do seguimento (28 ou 42 dias) e o n\u00famero de doses por dia.",
      "Faixas de dose: mg do componente artemisinina por dose, por faixa de peso (limite inferior inclu\u00eddo, superior exclu\u00eddo). Use Inf quando n\u00e3o h\u00e1 limite superior.")
  )
  if (lang == "pt") pt[[type]] else en[[type]]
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
  data.frame(id = c("EX-002", "EX-002"), day = c(0, 21), pcr_density = c(15320.5, 2210.8),
             lab_2of3 = c("NI", NA), lab_3of3 = c("NI", NA),
             K1_1 = c(201, NA), K1_2 = c(NA, NA), MAD20_1 = c(NA, 219), MAD20_2 = c(NA, NA),
             RO33_1 = c(126, 126), RO33_2 = c(NA, NA),
             FC27_1 = c(NA, 372), FC27_2 = c(NA, NA), IC_1 = c(528, 561), IC_2 = c(NA, NA),
             POLYA_1 = c(159, 153), POLYA_2 = c(NA, NA), stringsAsFactors = FALSE)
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
  sheet_data <- if (lang == "pt") "Dados" else "Data"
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
    sheet_dict <- if (lang == "pt") "Dicionario" else "Dictionary"
    dd <- data.frame(
      column = dict[[lang]], type = dict$type,
      required = ifelse(dict$required, ifelse(lang == "pt", "sim", "yes"), ifelse(lang == "pt", "n\u00e3o", "no")),
      description = if (lang == "pt") dict$desc_pt else dict$desc_en, stringsAsFactors = FALSE)
    if (lang == "pt") names(dd) <- c("coluna", "tipo", "obrigatoria", "descricao")
    openxlsx::addWorksheet(wb, sheet_dict)
    openxlsx::writeData(wb, sheet_dict, dd, headerStyle = hs)
    openxlsx::setColWidths(wb, sheet_dict, cols = 1:4, widths = c(28, 12, 12, 100))
  }
  sheet_ins <- if (lang == "pt") "Instrucoes" else "Instructions"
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
#' @param lang "en" or "pt"
#' @export
write_template <- function(type = c("clinical", "genotypes", "concentration", "drugs"),
                           path, lang = c("en", "pt")) {
  type <- match.arg(type); lang <- match.arg(lang)
  ins <- .instructions(type, lang)
  if (type == "clinical") {
    dict <- clinical_dictionary()
    ex <- .rename_to_lang(.example_clinical(), dict, lang)
    codes <- tes_exclusion_codes()
    codes <- data.frame(code = codes$code, description = codes[[lang]])
    extra <- setNames(list(codes), if (lang == "pt") "Codigos_exclusao" else "Exclusion_codes")
    .write_template(path, ex, dict, ins, lang, extra)
  } else if (type == "genotypes") {
    dict <- genotype_dictionary()
    ex <- .rename_to_lang(.example_genotypes(), dict, lang)
    mk <- default_markers()
    .write_template(path, ex, dict, ins, lang,
                    setNames(list(mk), if (lang == "pt") "Marcadores" else "Markers"))
  } else if (type == "concentration") {
    dict <- concentration_dictionary()
    ex <- .rename_to_lang(.example_conc(), dict, lang)
    .write_template(path, ex, dict, ins, lang)
  } else {
    .write_template(path, default_drugs(), NULL, ins, lang,
                    setNames(list(default_dosing_bands()),
                             if (lang == "pt") "Faixas_dose" else "Dosing_bands"))
  }
}
