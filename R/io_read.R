# Reading and validating input files.

.msgs <- list(
  missing_col   = c(en = "Required column missing: %s",
                    pt = "Coluna obrigat\u00f3ria em falta: %s",
                    fr = "Colonne obligatoire manquante : %s"),
  excl_failure_first = c(en = "Exclusion %s, but failure criteria were met before it: classified as %s (day %s)",
                         pt = "Exclus\u00e3o %s, mas os crit\u00e9rios de falha foram cumpridos antes: classificado como %s (dia %s)",
                         fr = "Exclusion %s, mais les crit\u00e8res d'\u00e9chec ont \u00e9t\u00e9 remplis avant : class\u00e9 %s (jour %s)"),
  excl_failure_review = c(en = "Exclusion %s without exclusion day, and failure criteria are met in the visit data: kept as excluded; give the exclusion day to decide which came first",
                          pt = "Exclus\u00e3o %s sem dia de exclus\u00e3o, e os dados das visitas cumprem crit\u00e9rios de falha: mantido como exclu\u00eddo; indique o dia de exclus\u00e3o para decidir o que ocorreu primeiro",
                          fr = "Exclusion %s sans jour d'exclusion, et les donn\u00e9es des visites remplissent des crit\u00e8res d'\u00e9chec : maintenu exclu ; indiquez le jour d'exclusion pour d\u00e9cider ce qui est survenu en premier"),
  dup_id        = c(en = "Duplicated patient code: %s",
                    pt = "C\u00f3digo de paciente duplicado: %s",
                    fr = "Code patient en double : %s"),
  unknown_drug  = c(en = "Drug '%s' is not in the drug table",
                    pt = "O f\u00e1rmaco '%s' n\u00e3o existe na tabela de f\u00e1rmacos",
                    fr = "Le m\u00e9dicament '%s' ne figure pas dans la table des m\u00e9dicaments"),
  bad_sex       = c(en = "Sex '%s' is not F or M; set to missing",
                    pt = "Sexo '%s' n\u00e3o \u00e9 F nem M; considerado em falta",
                    fr = "Le sexe '%s' n'est ni F ni M ; consid\u00e9r\u00e9 comme manquant"),
  bad_binary    = c(en = "Value '%s' should be 0 or 1; set to missing",
                    pt = "O valor '%s' deve ser 0 ou 1; considerado em falta",
                    fr = "La valeur '%s' doit \u00eatre 0 ou 1 ; consid\u00e9r\u00e9e comme manquante"),
  bad_number    = c(en = "Value '%s' is not a number; set to missing",
                    pt = "O valor '%s' n\u00e3o \u00e9 um n\u00famero; considerado em falta",
                    fr = "La valeur '%s' n'est pas un nombre ; consid\u00e9r\u00e9e comme manquante"),
  negative      = c(en = "Negative value %s; set to missing",
                    pt = "Valor negativo %s; considerado em falta",
                    fr = "Valeur n\u00e9gative %s ; consid\u00e9r\u00e9e comme manquante"),
  bad_excl      = c(en = "Exclusion code '%s' not recognised (use WTH, VIO, SPP, LFU or leave empty)",
                    pt = "C\u00f3digo de exclus\u00e3o '%s' n\u00e3o reconhecido (use WTH, VIO, SPP, LFU ou deixe vazio)",
                    fr = "Code d'exclusion '%s' non reconnu (utiliser WTH, VIO, SPP, LFU ou laisser vide)"),
  unsched_noday = c(en = "Unscheduled visit %s has results but no day; the visit is ignored",
                    pt = "A visita n\u00e3o programada %s tem resultados mas n\u00e3o tem dia; a visita \u00e9 ignorada",
                    fr = "La visite non programm\u00e9e %s a des r\u00e9sultats mais pas de jour ; la visite est ignor\u00e9e"),
  day_order     = c(en = "Visit days are not increasing (%s)",
                    pt = "Os dias das visitas n\u00e3o s\u00e3o crescentes (%s)",
                    fr = "Les jours des visites ne sont pas croissants (%s)"),
  no_end_visit  = c(en = "Drug %s has %s days of follow-up but there is no visit column %s; add the columns for that visit",
                    pt = "O f\u00e1rmaco %s tem %s dias de seguimento mas n\u00e3o existe a coluna da visita %s; acrescente as colunas dessa visita",
                    fr = "Le m\u00e9dicament %s a %s jours de suivi mais il n'y a pas de colonne pour la visite %s ; ajoutez les colonnes de cette visite"),
  positivity_only = c(en = "Some parasitaemias are recorded as positive without density: density-based ETF criteria (day 2 > day 0, day 3 >= 25%% of day 0) cannot be evaluated for them",
                      pt = "Algumas parasitemias est\u00e3o registadas como positivas sem densidade: os crit\u00e9rios de ETF baseados na densidade (dia 2 > dia 0, dia 3 >= 25%% do dia 0) n\u00e3o podem ser avaliados",
                      fr = "Certaines parasit\u00e9mies sont enregistr\u00e9es comme positives sans densit\u00e9 : les crit\u00e8res d'ETF fond\u00e9s sur la densit\u00e9 (jour 2 > jour 0, jour 3 >= 25%% du jour 0) ne peuvent pas \u00eatre \u00e9valu\u00e9s pour elles"),
  no_fever      = c(en = "No fever or temperature data: late failures cannot be classified as LCF (all are LPF) and the secondary outcome is not informative",
                    pt = "Sem dados de febre ou temperatura: as fal\u00eancias tardias n\u00e3o podem ser classificadas como LCF (todas s\u00e3o LPF) e o desfecho secund\u00e1rio n\u00e3o \u00e9 informativo",
                    fr = "Pas de donn\u00e9es de fi\u00e8vre ni de temp\u00e9rature : les \u00e9checs tardifs ne peuvent pas \u00eatre class\u00e9s comme LCF (tous sont LPF) et le crit\u00e8re secondaire n'est pas informatif"),
  no_optional   = c(en = "Column %s is empty or missing: the corresponding baseline results are not computed",
                    pt = "A coluna %s est\u00e1 vazia ou em falta: os resultados basais correspondentes n\u00e3o s\u00e3o calculados",
                    fr = "La colonne %s est vide ou manquante : les r\u00e9sultats initiaux correspondants ne sont pas calcul\u00e9s"),
  outlier_waz   = c(en = "Implausible weight %s kg (weight-for-age z-score %s at %s years; limits %s to %s): excluded from baseline tables, z-score and dose",
                    pt = "Peso implaus\u00edvel %s kg (z-score peso-para-idade %s aos %s anos; limites %s a %s): exclu\u00eddo das tabelas basais, do z-score e da dose",
                    fr = "Poids invraisemblable %s kg (z-score poids-pour-\u00e2ge %s \u00e0 %s ans ; limites %s \u00e0 %s) : exclu des tableaux initiaux, du z-score et de la dose"),
  outlier_weight = c(en = "Implausible weight %s kg at %s years (outside %s-%s kg): excluded from baseline tables and dose",
                     pt = "Peso implaus\u00edvel %s kg aos %s anos (fora de %s-%s kg): exclu\u00eddo das tabelas basais e da dose",
                     fr = "Poids invraisemblable %s kg \u00e0 %s ans (hors de %s-%s kg) : exclu des tableaux initiaux et de la dose"),
  outlier_hb    = c(en = "Implausible haemoglobin %s g/dL (outside %s-%s): excluded from baseline tables",
                    pt = "Hemoglobina implaus\u00edvel %s g/dL (fora de %s-%s): exclu\u00edda das tabelas basais",
                    fr = "H\u00e9moglobine invraisemblable %s g/dL (hors de %s-%s) : exclue des tableaux initiaux"),
  no_d0_para    = c(en = "No day 0 parasitaemia",
                    pt = "Sem parasitemia no dia 0",
                    fr = "Pas de parasit\u00e9mie au jour 0"),
  unknown_lang  = c(en = "Could not recognise the column names (neither the English, the Portuguese nor the French template)",
                    pt = "N\u00e3o foi poss\u00edvel reconhecer os nomes das colunas (nem do modelo em ingl\u00eas, nem em portugu\u00eas, nem em franc\u00eas)",
                    fr = "Impossible de reconna\u00eetre les noms de colonnes (ni le mod\u00e8le anglais, ni le portugais, ni le fran\u00e7ais)"),
  geno_unknown_id = c(en = "Genotyped patient %s is not in the clinical file",
                      pt = "O paciente genotipado %s n\u00e3o existe no ficheiro cl\u00ednico",
                      fr = "Le patient g\u00e9notyp\u00e9 %s ne figure pas dans le fichier clinique"),
  geno_dup      = c(en = "Duplicated sample (patient %s, day %s); the first one is used",
                    pt = "Amostra duplicada (paciente %s, dia %s); usa-se a primeira",
                    fr = "\u00c9chantillon en double (patient %s, jour %s) ; le premier est utilis\u00e9"),
  geno_no_d0    = c(en = "Patient %s has a recurrence sample but no day 0 sample",
                    pt = "O paciente %s tem amostra da recorr\u00eancia mas n\u00e3o do dia 0",
                    fr = "Le patient %s a un \u00e9chantillon de r\u00e9currence mais pas d'\u00e9chantillon du jour 0"),
  geno_bad_allele = c(en = "Allele '%s' in column %s is not a number (fragment-size marker); ignored. Declare the marker as 'exact' in the Markers sheet if alleles are categorical",
                      pt = "O alelo '%s' na coluna %s n\u00e3o \u00e9 um n\u00famero (marcador de tamanho de fragmento); ignorado. Declare o marcador como 'exact' na folha Marcadores se os alelos forem categ\u00f3ricos",
                      fr = "L'all\u00e8le '%s' de la colonne %s n'est pas un nombre (marqueur de taille de fragment) ; ignor\u00e9. D\u00e9clarez le marqueur comme 'exact' dans la feuille Marqueurs si les all\u00e8les sont cat\u00e9goriels"),
  geno_exact_marker = c(en = "Marker %s has non-numeric alleles: treated as a categorical marker (exact matching, e.g. amplicon sequencing)",
                        pt = "O marcador %s tem alelos n\u00e3o num\u00e9ricos: tratado como marcador categ\u00f3rico (correspond\u00eancia exata, por exemplo sequencia\u00e7\u00e3o de amplic\u00f5es)",
                        fr = "Le marqueur %s a des all\u00e8les non num\u00e9riques : trait\u00e9 comme marqueur cat\u00e9goriel (correspondance exacte, par exemple s\u00e9quen\u00e7age d'amplicons)"),
  geno_exact_markers = c(en = "%d loci have non-numeric alleles and are treated as categorical (exact matching, e.g. amplicon sequencing)",
                         pt = "%d loci t\u00eam alelos n\u00e3o num\u00e9ricos e s\u00e3o tratados como categ\u00f3ricos (correspond\u00eancia exata, por exemplo sequencia\u00e7\u00e3o de amplic\u00f5es)",
                         fr = "%d loci ont des all\u00e8les non num\u00e9riques et sont trait\u00e9s comme cat\u00e9goriels (correspondance exacte, par exemple s\u00e9quen\u00e7age d'amplicons)"),
  geno_unknown_numeric = c(en = "Loci with numeric alleles not in the marker table (ignored; add them to the Markers sheet with a tolerance): %s",
                           pt = "Loci com alelos num\u00e9ricos que n\u00e3o est\u00e3o na tabela de marcadores (ignorados; adicione-os \u00e0 folha Marcadores com uma toler\u00e2ncia): %s",
                           fr = "Loci \u00e0 all\u00e8les num\u00e9riques absents de la table des marqueurs (ignor\u00e9s ; ajoutez-les \u00e0 la feuille Marqueurs avec une tol\u00e9rance) : %s"),
  amp_no_sheet = c(en = "Amplicon sequencing allele file: a sample sheet (sample_name, id, day) is needed to link samples to patients and days",
                   pt = "Ficheiro de alelos de sequencia\u00e7\u00e3o de amplic\u00f5es: \u00e9 necess\u00e1ria uma folha de amostras (sample_name, id, day) para ligar as amostras aos pacientes e dias",
                   fr = "Fichier d'all\u00e8les de s\u00e9quen\u00e7age d'amplicons : une feuille d'\u00e9chantillons (sample_name, id, day) est n\u00e9cessaire pour relier les \u00e9chantillons aux patients et aux jours"),
  amp_bad_col = c(en = "Allele column '%s' is not in the allele file; available: %s",
                  pt = "A coluna de alelos '%s' n\u00e3o existe no ficheiro de alelos; dispon\u00edveis: %s",
                  fr = "La colonne d'all\u00e8les '%s' ne figure pas dans le fichier d'all\u00e8les ; disponibles : %s"),
  amp_unmapped = c(en = "%d samples in the allele file are not in the sample sheet (ignored, e.g. controls): %s",
                   pt = "%d amostras do ficheiro de alelos n\u00e3o est\u00e3o na folha de amostras (ignoradas, por exemplo controlos): %s",
                   fr = "%d \u00e9chantillons du fichier d'all\u00e8les ne figurent pas dans la feuille d'\u00e9chantillons (ignor\u00e9s, par exemple des contr\u00f4les) : %s"),
  amp_no_alleles = c(en = "Sample %s (patient %s, day %s) is in the sample sheet but has no alleles in the allele file",
                     pt = "A amostra %s (paciente %s, dia %s) est\u00e1 na folha de amostras mas n\u00e3o tem alelos no ficheiro de alelos",
                     fr = "L'\u00e9chantillon %s (patient %s, jour %s) figure dans la feuille d'\u00e9chantillons mais n'a pas d'all\u00e8les dans le fichier d'all\u00e8les"),
  amp_replicates = c(en = "Patient %s, day %s has several samples (%s): their alleles are combined",
                     pt = "O paciente %s, dia %s tem v\u00e1rias amostras (%s): os seus alelos s\u00e3o combinados",
                     fr = "Le patient %s, jour %s a plusieurs \u00e9chantillons (%s) : leurs all\u00e8les sont combin\u00e9s"),
  geno_unknown_marker = c(en = "Columns not recognised as markers (ignored): %s",
                          pt = "Colunas n\u00e3o reconhecidas como marcadores (ignoradas): %s",
                          fr = "Colonnes non reconnues comme marqueurs (ignor\u00e9es) : %s"),
  conc_unknown_id = c(en = "Patient %s in the concentration file is not in the clinical file",
                      pt = "O paciente %s do ficheiro de concentra\u00e7\u00f5es n\u00e3o existe no ficheiro cl\u00ednico",
                      fr = "Le patient %s du fichier de concentrations ne figure pas dans le fichier clinique"),
  geno_sizes_binned = c(en = "%s: sizes are binned (whole numbers on %s distinct alleles): match counting uses a tolerance of %s bp",
                        pt = "%s: tamanhos agrupados em alelos (n\u00fameros inteiros, %s alelos distintos): a contagem de correspond\u00eancias usa uma toler\u00e2ncia de %s pb",
                        fr = "%s : tailles regroup\u00e9es en all\u00e8les (nombres entiers, %s all\u00e8les distincts) : le comptage des correspondances utilise une tol\u00e9rance de %s pb"),
  geno_sizes_raw = c(en = "%s: raw fragment sizes (%s distinct values): match counting uses a tolerance of %s bp",
                     pt = "%s: tamanhos de fragmento brutos (%s valores distintos): a contagem de correspond\u00eancias usa uma toler\u00e2ncia de %s pb",
                     fr = "%s : tailles de fragment brutes (%s valeurs distinctes) : le comptage des correspondances utilise une tol\u00e9rance de %s pb"),
  geno_off_grid = c(en = "%s of %s fragment sizes are off the 3 bp allele grid of their allelic family (alleles of a family are separated by multiples of 3 bp; grid offset estimated per family); check them against the raw fragment-analysis export (allele_grid_check(), snap_alleles()): %s",
                    pt = "%s de %s tamanhos de fragmento est\u00e3o fora da grelha de alelos de 3 pb da sua fam\u00edlia al\u00e9lica (os alelos de uma fam\u00edlia est\u00e3o separados por m\u00faltiplos de 3 pb; desvio da grelha estimado por fam\u00edlia); verifique-os na exporta\u00e7\u00e3o bruta da an\u00e1lise de fragmentos (allele_grid_check(), snap_alleles()): %s",
                    fr = "%s des %s tailles de fragment sont hors de la grille d'all\u00e8les de 3 pb de leur famille all\u00e9lique (les all\u00e8les d'une famille sont s\u00e9par\u00e9s par des multiples de 3 pb ; d\u00e9calage de la grille estim\u00e9 par famille) ; les v\u00e9rifier dans l'export brut de l'analyse de fragments (allele_grid_check(), snap_alleles()) : %s"),
  geno_snapped = c(en = "%s fragment size(s) within the binning window of a known allele were moved to it (snapping): %s",
                   pt = "%s tamanho(s) de fragmento dentro da janela de um alelo conhecido foram deslocados para ele: %s",
                   fr = "%s taille(s) de fragment dans la fen\u00eatre d'un all\u00e8le connu ont \u00e9t\u00e9 ramen\u00e9es \u00e0 cet all\u00e8le : %s"),
  conc_zero = c(en = "%s concentration(s) of zero or below: treated as below the limit of quantification (BLQ)",
                pt = "%s concentra\u00e7\u00e3o(\u00f5es) iguais a zero ou inferiores: tratadas como abaixo do limite de quantifica\u00e7\u00e3o (BLQ)",
                fr = "%s concentration(s) nulle(s) ou n\u00e9gative(s) : trait\u00e9es comme inf\u00e9rieures \u00e0 la limite de quantification (BLQ)"),
  conc_min_ties = c(en = "Lowest concentration (%s) shared by %s participants: check whether these are imputed or BLQ values",
                    pt = "A concentra\u00e7\u00e3o mais baixa (%s) \u00e9 partilhada por %s participantes: verifique se s\u00e3o valores imputados ou BLQ",
                    fr = "La concentration la plus basse (%s) est partag\u00e9e par %s participants : v\u00e9rifier s'il s'agit de valeurs imput\u00e9es ou BLQ"),
  conc_below_lloq = c(en = "%s concentration(s) below the LLOQ (%s); %s flagged BLQ in the file",
                      pt = "%s concentra\u00e7\u00e3o(\u00f5es) abaixo do LLOQ (%s); %s marcadas como BLQ no ficheiro",
                      fr = "%s concentration(s) inf\u00e9rieure(s) \u00e0 la LLOQ (%s) ; %s signal\u00e9e(s) BLQ dans le fichier"),
  conc_half_lloq = c(en = "%s concentration(s) close to LLOQ/2 (%s): probably already imputed by the laboratory (they are not imputed again)",
                     pt = "%s concentra\u00e7\u00e3o(\u00f5es) pr\u00f3ximas de LLOQ/2 (%s): provavelmente j\u00e1 imputadas pelo laborat\u00f3rio (n\u00e3o s\u00e3o imputadas de novo)",
                     fr = "%s concentration(s) proche(s) de LLOQ/2 (%s) : probablement d\u00e9j\u00e0 imput\u00e9es par le laboratoire (elles ne sont pas imput\u00e9es \u00e0 nouveau)")
)

.tpl_langs <- c("en", "pt", "fr")
.data_sheets <- c("Data", "Dados", "Donn\u00e9es", "Donnees")

.msg <- function(key, lang = "en", ...) {
  m <- .msgs[[key]]
  tmpl <- if (!is.na(lang) && lang %in% names(m)) m[[lang]] else m[["en"]]
  sprintf(tmpl, ...)
}

.new_issues <- function() {
  data.frame(level = character(), file = character(), row = integer(), id = character(),
             column = character(), message = character(), stringsAsFactors = FALSE)
}

.add_issue <- function(issues, level, file, row = NA_integer_, id = NA_character_,
                       column = NA_character_, message) {
  rbind(issues, data.frame(level = level, file = file, row = as.integer(row), id = as.character(id),
                           column = as.character(column), message = message,
                           stringsAsFactors = FALSE))
}

# Read the first data sheet of an xlsx (or a csv) as character columns.
.read_any <- function(path, sheet = NULL) {
  ext <- tolower(tools::file_ext(path))
  if (ext %in% c("csv", "txt", "tsv")) {
    first <- readLines(path, n = 1, warn = FALSE)
    sep <- if (ext == "tsv" || grepl("\t", first)) "\t" else if (grepl(";", first) && !grepl(",", first)) ";" else ","
    df <- utils::read.csv(path, sep = sep, colClasses = "character", check.names = FALSE,
                          na.strings = c("", "NA"), encoding = "UTF-8", strip.white = TRUE)
  } else {
    sheets <- readxl::excel_sheets(path)
    if (is.null(sheet)) {
      sheet <- if (any(sheets %in% .data_sheets)) sheets[sheets %in% .data_sheets][1] else sheets[1]
    }
    df <- as.data.frame(readxl::read_excel(path, sheet = sheet, col_types = "text",
                                           na = c("", "NA")))
  }
  names(df) <- trimws(names(df))
  df[] <- lapply(df, function(x) { x <- trimws(as.character(x)); x[x %in% c("", "NA", "N/A", "na")] <- NA; x })
  df
}

# Detect template language from headers and rename to internal keys.
.standardise_names <- function(df, dict) {
  h <- tolower(names(df))
  langs <- intersect(.tpl_langs, names(dict))
  n <- c(vapply(langs, function(l) sum(h %in% tolower(dict[[l]])), numeric(1)), key = sum(h %in% tolower(dict$key)))
  lang <- names(n)[which.max(n)]
  if (max(n) == 0) return(list(df = df, lang = NA_character_))
  ref <- if (lang == "key") dict$key else dict[[lang]]
  idx <- match(h, tolower(ref))
  names(df)[!is.na(idx)] <- dict$key[idx[!is.na(idx)]]
  list(df = df, lang = if (lang == "key") "en" else lang)
}

.num <- function(x) suppressWarnings(as.numeric(gsub(",", ".", x)))

.as_date <- function(x) {
  out <- rep(as.Date(NA), length(x))
  num <- suppressWarnings(as.numeric(x))
  is_serial <- !is.na(num) & num > 20000 & num < 80000
  out[is_serial] <- as.Date(num[is_serial], origin = "1899-12-30")
  rest <- !is_serial & !is.na(x)
  if (any(rest)) {
    for (fmt in c("%Y-%m-%d", "%d/%m/%Y", "%m/%d/%Y", "%d-%m-%Y")) {
      p <- as.Date(x[rest], format = fmt)
      fill <- is.na(out[rest]) & !is.na(p)
      out[rest][fill] <- p[fill]
    }
  }
  out
}

#' Read and validate the clinical file
#'
#' @param path xlsx or csv in the clinical template format (EN or PT headers)
#' @param drugs drug table (see [default_drugs()])
#' @param lang language for messages ("en"/"pt"); NULL = template language
#' @return list(data, issues, lang)
#' @export
read_clinical <- function(path, drugs = default_drugs(), lang = NULL) {
  raw <- .read_any(path)
  clinical_from_df(raw, drugs = drugs, lang = lang, file = basename(path))
}

#' Standardise and validate a clinical data frame already in memory
#' @export
clinical_from_df <- function(raw, drugs = default_drugs(), lang = NULL, file = "clinical") {
  # visits present in the file (any language): <variable>_d<day> or <variable>_u<n>
  vv <- .clin_visit_vars()
  pref <- unique(tolower(c(vv$var, unlist(vv[.tpl_langs]))))
  h <- tolower(names(raw))
  m <- regmatches(h, regexec(paste0("^(", paste(pref, collapse = "|"), ")_([du][0-9]+)$"), h))
  ids <- vapply(m, function(z) if (length(z) == 3) z[3] else NA_character_, character(1))
  vis_ids <- tes_visits(c(default_visit_ids(), ids[!is.na(ids)]))$visit
  dict <- clinical_dictionary(vis_ids)
  st <- .standardise_names(raw, dict)
  df <- st$df
  mlang <- if (is.null(lang)) ifelse(is.na(st$lang), "en", st$lang) else lang
  issues <- .new_issues()
  if (is.na(st$lang)) {
    issues <- .add_issue(issues, "error", file, message = .msg("unknown_lang", mlang))
    return(list(data = NULL, issues = issues, lang = mlang))
  }
  req <- dict$key[dict$required]
  miss <- setdiff(req, names(df))
  for (m in miss) {
    issues <- .add_issue(issues, "error", file, column = dict[[mlang]][dict$key == m],
                         message = .msg("missing_col", mlang, dict[[mlang]][dict$key == m]))
  }
  if (length(miss)) return(list(data = NULL, issues = issues, lang = mlang))

  # add absent optional columns
  for (k in setdiff(dict$key, names(df))) df[[k]] <- NA_character_
  df <- df[, c(dict$key, setdiff(names(df), dict$key)), drop = FALSE]
  df <- df[!is.na(df$id), , drop = FALSE]
  hdr <- function(k) dict[[mlang]][match(k, dict$key)]

  # duplicates
  dups <- unique(df$id[duplicated(df$id)])
  for (d in dups) issues <- .add_issue(issues, "error", file, row = which(df$id == d)[2] + 1, id = d,
                                       column = hdr("id"), message = .msg("dup_id", mlang, d))

  # drugs
  bad_drug <- which(!df$drug %in% drugs$drug)
  for (i in bad_drug) issues <- .add_issue(issues, "error", file, i + 1, df$id[i], hdr("drug"),
                                           .msg("unknown_drug", mlang, df$drug[i]))

  # sex
  sx <- toupper(substr(df$sex, 1, 1))
  sx[sx %in% c("H")] <- "M"   # homem
  bad_sex <- which(!is.na(df$sex) & !sx %in% c("F", "M"))
  for (i in bad_sex) issues <- .add_issue(issues, "warning", file, i + 1, df$id[i], hdr("sex"),
                                          .msg("bad_sex", mlang, df$sex[i]))
  sx[!sx %in% c("F", "M")] <- NA
  df$sex <- sx

  # exclusion codes
  ex <- toupper(df$exclusion_code)
  bad_ex <- which(!is.na(ex) & !ex %in% tes_exclusion_codes()$code)
  for (i in bad_ex) issues <- .add_issue(issues, "error", file, i + 1, df$id[i], hdr("exclusion_code"),
                                         .msg("bad_excl", mlang, df$exclusion_code[i]))
  df$exclusion_code <- ex

  # site optional: single-site studies
  if (all(is.na(df$site))) df$site <- "All"
  df$site[is.na(df$site)] <- "Unknown"
  # parasitaemia recorded as positivity only (pos/neg)
  pos_words <- c("pos", "positive", "positivo", "positiva", "+", "yes", "sim", "si")
  neg_words <- c("neg", "negative", "negativo", "negativa", "-", "no", "n\u00e3o", "nao")
  pos_flag <- list()
  for (v in vis_ids) {
    k <- paste0("parasitemia_", v)
    x <- tolower(trimws(as.character(df[[k]])))
    pos_flag[[v]] <- x %in% pos_words
    df[[k]][x %in% neg_words] <- "0"
    df[[k]][pos_flag[[v]]] <- NA
  }
  if (any(unlist(pos_flag))) issues <- .add_issue(issues, "info", file, message = .msg("positivity_only", mlang))

  # numeric columns
  num_keys <- dict$key[dict$type == "numeric"]
  for (k in num_keys) {
    x <- df[[k]]
    v <- .num(x)
    bad <- which(!is.na(x) & is.na(v))
    for (i in bad) issues <- .add_issue(issues, "warning", file, i + 1, df$id[i], hdr(k),
                                        .msg("bad_number", mlang, x[i]))
    neg <- which(!is.na(v) & v < 0)
    for (i in neg) issues <- .add_issue(issues, "warning", file, i + 1, df$id[i], hdr(k),
                                        .msg("negative", mlang, v[i]))
    v[!is.na(v) & v < 0] <- NA
    df[[k]] <- v
  }
  # binary columns
  for (k in dict$key[dict$var %in% c("fever", "danger")]) {
    v <- df[[k]]
    bad <- which(!is.na(v) & !v %in% c(0, 1))
    for (i in bad) issues <- .add_issue(issues, "warning", file, i + 1, df$id[i], hdr(k),
                                        .msg("bad_binary", mlang, v[i]))
    v[!v %in% c(0, 1)] <- NA
    df[[k]] <- v
  }
  df$enrol_date <- .as_date(df$enrol_date)

  for (v in vis_ids) {
    p <- df[[paste0("parasitemia_", v)]]
    df[[paste0("positive_", v)]] <- pos_flag[[v]] | (!is.na(p) & p > 0)
  }
  # derive fever from temperature when fever missing
  vis <- tes_visits(vis_ids)
  for (v in vis$visit) {
    f <- paste0("fever_", v); t <- paste0("temperature_", v)
    fill <- is.na(df[[f]]) & !is.na(df[[t]])
    df[[f]][fill] <- as.numeric(df[[t]][fill] >= 37.5)
  }

  # unscheduled visits with results but no day
  for (v in vis$visit[!vis$scheduled]) {
    has <- !is.na(df[[paste0("parasitemia_", v)]]) | !is.na(df[[paste0("fever_", v)]])
    noday <- which(has & is.na(df[[paste0("day_", v)]]))
    for (i in noday) issues <- .add_issue(issues, "warning", file, i + 1, df$id[i], hdr(paste0("day_", v)),
                                          .msg("unsched_noday", mlang, v))
  }
  # day order on scheduled visits
  sch <- vis$visit[vis$scheduled]
  dm <- as.matrix(df[, paste0("day_", sch)])
  for (i in seq_len(nrow(dm))) {
    d <- dm[i, ]; d <- d[!is.na(d)]
    if (length(d) > 1 && any(diff(d) <= 0)) {
      issues <- .add_issue(issues, "warning", file, i + 1, df$id[i], NA,
                           .msg("day_order", mlang, paste(d, collapse = ", ")))
    }
  }
  # informative notes on missing optional data
  fev_cols <- paste0(rep(c("fever_", "temperature_"), each = length(vis_ids)), vis_ids)
  if (all(is.na(unlist(df[, intersect(fev_cols, names(df))])))) {
    issues <- .add_issue(issues, "info", file, message = .msg("no_fever", mlang))
  }
  for (k in c("age_years", "sex", "weight_kg")) if (all(is.na(df[[k]]))) {
    issues <- .add_issue(issues, "info", file, column = hdr(k), message = .msg("no_optional", mlang, hdr(k)))
  }
  # every drug's last day of follow-up must be a scheduled visit
  for (d in intersect(unique(df$drug), drugs$drug)) {
    fu <- drugs$follow_up_days[drugs$drug == d]
    if (!paste0("d", fu) %in% sch) {
      issues <- .add_issue(issues, "error", file, NA, NA, paste0("parasitemia_d", fu),
                           .msg("no_end_visit", mlang, d, fu, paste0("d", fu)))
    }
  }
  no_d0 <- which(is.na(df$parasitemia_d0))
  for (i in no_d0) issues <- .add_issue(issues, "warning", file, i + 1, df$id[i], hdr("parasitemia_d0"),
                                        .msg("no_d0_para", mlang))

  list(data = df, issues = issues, lang = mlang)
}

#' Read and validate the genotyping file
#'
#' @param path xlsx/csv in the genotype template format
#' @param markers marker table (see [default_markers()])
#' @param clinical_ids optional vector of valid patient codes
#' @return list(samples, alleles, issues, lang)
#' @export
read_genotypes <- function(path, markers = default_markers(), clinical_ids = NULL, lang = NULL) {
  raw <- .read_any(path)
  markers <- merge_markers(markers, read_markers_sheet(path))
  genotypes_from_df(raw, markers, clinical_ids, lang, file = basename(path))
}

#' Read the optional Markers sheet of a genotype workbook
#'
#' Columns: marker, locus, binning_method ("msp_glurp", "microsatellite" or
#' "exact"), tolerance_bp. Returns NULL if there is no such sheet.
#' @export
read_markers_sheet <- function(path) {
  if (!tolower(tools::file_ext(path)) %in% c("xlsx", "xls")) return(NULL)
  sh <- readxl::excel_sheets(path)
  sh <- sh[tolower(sh) %in% c("markers", "marcadores", "marqueurs")]
  if (!length(sh)) return(NULL)
  m <- as.data.frame(readxl::read_excel(path, sheet = sh[1], col_types = "text"))
  names(m) <- tolower(trimws(names(m)))
  names(m)[names(m) %in% c("marcador", "marqueur")] <- "marker"
  names(m)[names(m) %in% c("loco")] <- "locus"
  names(m)[names(m) %in% c("metodo", "metodo_binning", "methode")] <- "binning_method"
  names(m)[names(m) %in% c("tolerancia_pb", "tolerance", "tolerance_pb")] <- "tolerance_bp"
  if (!"marker" %in% names(m)) return(NULL)
  m$marker <- trimws(m$marker)
  if (!"locus" %in% names(m)) m$locus <- m$marker
  if (!"binning_method" %in% names(m)) m$binning_method <- "exact"
  if (!"tolerance_bp" %in% names(m)) m$tolerance_bp <- NA
  m$locus[is.na(m$locus)] <- m$marker[is.na(m$locus)]
  m$binning_method <- tolower(trimws(m$binning_method))
  m$tolerance_bp <- .num(m$tolerance_bp)
  m <- m[!is.na(m$marker), c("marker", "locus", "binning_method", "tolerance_bp")]
  m
}

#' Combine marker tables (rows of `extra` replace rows of `base` with the same marker)
#' @export
merge_markers <- function(base, extra) {
  if (is.null(extra) || !nrow(extra)) return(base)
  rbind(base[!toupper(base$marker) %in% toupper(extra$marker), ], extra)
}

#' Standardise and validate a genotype data frame already in memory
#' @export
genotypes_from_df <- function(raw, markers = default_markers(), clinical_ids = NULL,
                              lang = NULL, file = "genotypes") {
  dict <- genotype_dictionary()
  # laboratory 2/3 and 3/3 calls of older templates are ignored
  raw <- raw[, !grepl("^lab[_ ]?[23]\\s*(of|de|_)\\s*3$", trimws(tolower(names(raw)))), drop = FALSE]
  names(raw)[tolower(names(raw)) %in% c("target_name", "target", "alvo", "cible")] <- "locus"
  st <- .standardise_names(raw, dict)
  df <- st$df
  mlang <- if (is.null(lang)) ifelse(is.na(st$lang), "en", st$lang) else lang
  issues <- .new_issues()
  for (m in setdiff(dict$key[dict$required], names(df))) {
    issues <- .add_issue(issues, "error", file, column = m, message = .msg("missing_col", mlang, m))
  }
  if (any(issues$level == "error")) return(list(samples = NULL, alleles = NULL, issues = issues, lang = mlang))
  is_long <- all(c("locus", "allele") %in% names(df))
  for (k in setdiff(dict$key, names(df))) df[[k]] <- NA_character_
  df <- df[!is.na(df$id), , drop = FALSE]
  df$day <- .num(df$day)
  df$pcr_density <- .num(df$pcr_density)
  mk_upper <- toupper(markers$marker)

  if (is_long) {
    # ---- long format: one row per allele (id, day, [marker], locus, allele)
    smp <- df[!duplicated(paste(df$id, df$day)), c("id", "day"), drop = FALSE]
    smp$pcr_density <- vapply(seq_len(nrow(smp)), function(i) {
      x <- df$pcr_density[df$id == smp$id[i] & df$day == smp$day[i]]; x <- x[!is.na(x)]
      if (length(x)) x[1] else NA_real_ }, numeric(1))
    a <- df[!is.na(df$allele) & !is.na(df$locus), , drop = FALSE]
    mname <- ifelse(!is.na(a$marker), a$marker, a$locus)
    known <- toupper(mname) %in% mk_upper
    # loci not in the marker table: categorical alleles become exact markers
    newm <- unique(mname[!known])
    num_new <- vapply(newm, function(m) !anyNA(.num(a$allele[mname == m])), logical(1))
    if (any(!num_new)) {
      nm <- newm[!num_new]
      markers <- rbind(markers, data.frame(marker = nm, locus = a$locus[match(nm, mname)],
                                           binning_method = "exact", tolerance_bp = NA))
      issues <- .add_issue(issues, "info", file, column = "locus", message = .msg("geno_exact_markers", mlang, length(nm)))
    }
    if (any(num_new)) issues <- .add_issue(issues, "warning", file, column = "locus",
                                           message = .msg("geno_unknown_numeric", mlang, paste(newm[num_new], collapse = ", ")))
    mk_upper <- toupper(markers$marker)
    ok <- toupper(mname) %in% mk_upper
    long <- data.frame(id = a$id[ok], day = a$day[ok], column = "allele",
                       marker = markers$marker[match(toupper(mname[ok]), mk_upper)],
                       value = a$allele[ok], stringsAsFactors = FALSE)
    df <- smp
  } else {
    # ---- wide format: one row per sample, <marker>_<n> allele columns
    key <- paste(df$id, df$day)
    for (k in unique(key[duplicated(key)])) {
      i <- which(key == k)[2]
      issues <- .add_issue(issues, "warning", file, i + 1, df$id[i], NA, .msg("geno_dup", mlang, df$id[i], df$day[i]))
    }
    df <- df[!duplicated(key), , drop = FALSE]
    acols <- setdiff(names(df), dict$key)
    pat <- "(_allele)?_[0-9]+$"
    base <- sub(pat, "", acols)
    is_allele_col <- grepl(pat, acols)
    # markers not in the marker table: categorical (non-numeric) alleles are
    # added as "exact" markers; numeric ones need a Markers sheet (tolerance)
    newm <- character()
    for (b in setdiff(unique(base[is_allele_col]), markers$marker[toupper(markers$marker) %in% toupper(base)])) {
      if (toupper(b) %in% toupper(markers$marker)) next
      vals <- unlist(df[, acols[base == b], drop = FALSE]); vals <- vals[!is.na(vals)]
      if (length(vals) && any(is.na(.num(vals)))) newm <- c(newm, b)
    }
    if (length(newm)) {
      markers <- rbind(markers, data.frame(marker = newm, locus = newm, binning_method = "exact", tolerance_bp = NA))
      issues <- .add_issue(issues, "info", file, message = if (length(newm) <= 5)
        paste(vapply(newm, function(b) .msg("geno_exact_marker", mlang, b), ""), collapse = " ") else
        .msg("geno_exact_markers", mlang, length(newm)))
    }
    mk_upper <- toupper(markers$marker)
    is_marker <- is_allele_col & toupper(base) %in% mk_upper
    if (any(!is_marker)) {
      issues <- .add_issue(issues, "warning", file, message = .msg("geno_unknown_marker", mlang,
                                                                    paste(acols[!is_marker], collapse = ", ")))
    }
    acols <- acols[is_marker]
    long <- do.call(rbind, lapply(acols, function(cn) {
      data.frame(id = df$id, day = df$day, column = cn,
                 marker = markers$marker[match(toupper(sub(pat, "", cn)), mk_upper)],
                 value = df[[cn]], stringsAsFactors = FALSE)
    }))
  }
  if (is.null(long)) long <- data.frame(id = character(), day = numeric(), column = character(),
                                        marker = character(), value = character())
  long <- long[!is.na(long$value), , drop = FALSE]
  long$method <- markers$binning_method[match(long$marker, markers$marker)]
  exact <- long$method %in% "exact"
  long$size <- ifelse(exact, NA_real_, .num(long$value))
  long$allele <- ifelse(exact, trimws(long$value), as.character(long$size))
  bad <- which(!exact & is.na(long$size))
  for (i in bad) issues <- .add_issue(issues, "warning", file, NA, long$id[i], long$column[i],
                                      .msg("geno_bad_allele", mlang, long$value[i], long$column[i]))
  long <- long[exact | (!is.na(long$size) & long$size > 0), , drop = FALSE]
  long$locus <- markers$locus[match(long$marker, markers$marker)]
  long <- unique(long[, c("id", "day", "marker", "locus", "allele", "size")])

  samples <- df[, c("id", "day", "pcr_density")]
  cnt <- table(factor(paste(long$id, long$day), levels = unique(paste(samples$id, samples$day))))
  samples$n_alleles <- as.integer(cnt[paste(samples$id, samples$day)])

  if (!is.null(clinical_ids)) {
    for (u in setdiff(unique(samples$id), clinical_ids)) {
      issues <- .add_issue(issues, "warning", file, NA, u, NA, .msg("geno_unknown_id", mlang, u))
    }
  }
  rec_ids <- unique(samples$id[samples$day > 0])
  for (u in setdiff(rec_ids, samples$id[samples$day == 0])) {
    issues <- .add_issue(issues, "warning", file, NA, u, NA, .msg("geno_no_d0", mlang, u))
  }
  list(samples = samples, alleles = long, markers = markers, issues = issues, lang = mlang)
}

#' Sample sheet columns for amplicon sequencing allele files
#' @export
ampseq_sample_dictionary <- function() {
  data.frame(
    key = c("sample_name", "id", "day", "pcr_density"),
    en  = c("sample_name", "id", "day", "pcr_density"),
    pt  = c("nome_amostra", "codigo", "dia", "densidade_qpcr"),
    fr  = c("nom_echantillon", "code", "jour", "densite_qpcr"),
    type = c("character", "character", "numeric", "numeric"),
    required = c(TRUE, TRUE, TRUE, FALSE),
    desc_en = c("Sample name exactly as in the allele file (sample_name column)", "Patient code (same as clinical file)",
                "Day the sample was collected (0 for day 0)", "Parasite density by qPCR (parasites/\u00b5L), optional; 0 if PCR negative"),
    desc_pt = c("Nome da amostra exatamente como no ficheiro de alelos (coluna sample_name)", "C\u00f3digo do paciente (o mesmo do ficheiro cl\u00ednico)",
                "Dia da colheita da amostra (0 para o dia 0)", "Densidade parasit\u00e1ria por qPCR (parasitas/\u00b5L), opcional; 0 se PCR negativo"),
    desc_fr = c("Nom de l'\u00e9chantillon exactement comme dans le fichier d'all\u00e8les (colonne sample_name)", "Code du patient (le m\u00eame que dans le fichier clinique)",
                "Jour du pr\u00e9l\u00e8vement (0 pour le jour 0)", "Densit\u00e9 parasitaire par qPCR (parasites/\u00b5L), facultatif ; 0 si PCR n\u00e9gative"),
    stringsAsFactors = FALSE)
}

#' Is a data frame an amplicon sequencing allele table (allele_data.txt)?
#' @export
is_ampseq_alleles <- function(df) all(c("sample_name", "target_name") %in% tolower(names(df)))

#' Convert amplicon sequencing allele tables to the long genotype format
#'
#' `alleles` is an allele table with one row per sample, target and allele
#' (e.g. allele_data.txt or allele_data_collapsed.txt: sample_name,
#' target_name, asv, asv_masked, pseudocigar_masked, reads, ...). `samples`
#' links sample names to patients and days (sample_name, id, day,
#' pcr_density). Targets are the loci; `allele_col` chooses the allele
#' representation (pseudocigar_masked by default; empty pseudoCIGARs are the
#' reference allele). Replicate samples of the same patient and day are
#' combined. Returns list(data = long genotype data frame, issues).
#' @export
ampseq_to_long <- function(alleles, samples, allele_col = "pseudocigar_masked", min_reads = 0,
                           lang = "en", file = "alleles") {
  issues <- .new_issues()
  names(alleles) <- tolower(names(alleles))
  if (!allele_col %in% names(alleles)) {
    issues <- .add_issue(issues, "error", file, column = allele_col,
                         message = .msg("amp_bad_col", lang, allele_col, paste(setdiff(names(alleles), c("sample_name", "target_name", "reads", "pool")), collapse = ", ")))
    return(list(data = NULL, issues = issues))
  }
  sd <- .standardise_names(samples, ampseq_sample_dictionary())$df
  for (m in setdiff(c("sample_name", "id", "day"), names(sd)))
    issues <- .add_issue(issues, "error", "samples", column = m, message = .msg("missing_col", lang, m))
  if (any(issues$level == "error")) return(list(data = NULL, issues = issues))
  if (!"pcr_density" %in% names(sd)) sd$pcr_density <- NA
  sd <- sd[!is.na(sd$sample_name) & !is.na(sd$id), , drop = FALSE]
  sd$day <- .num(sd$day); sd$pcr_density <- .num(sd$pcr_density)
  a <- alleles
  if ("reads" %in% names(a) && min_reads > 0) a <- a[is.na(.num(a$reads)) | .num(a$reads) >= min_reads, , drop = FALSE]
  v <- a[[allele_col]]
  if (grepl("pseudocigar", allele_col)) v[is.na(v) | v %in% c("", ".")] <- "."   # reference allele
  a$allele <- v
  unm <- setdiff(unique(a$sample_name), sd$sample_name)
  if (length(unm)) issues <- .add_issue(issues, "warning", file, message = .msg("amp_unmapped", lang, length(unm),
                                        paste(utils::head(unm, 10), collapse = ", ")))
  for (i in which(!sd$sample_name %in% a$sample_name))
    issues <- .add_issue(issues, "info", file, NA, sd$id[i], NA, .msg("amp_no_alleles", lang, sd$sample_name[i], sd$id[i], sd$day[i]))
  key <- paste(sd$id, sd$day)
  for (k in unique(key[duplicated(key)])) {
    j <- which(key == k)
    issues <- .add_issue(issues, "info", "samples", NA, sd$id[j[1]], NA,
                         .msg("amp_replicates", lang, sd$id[j[1]], sd$day[j[1]], paste(sd$sample_name[j], collapse = ", ")))
  }
  m <- match(a$sample_name, sd$sample_name)
  keep <- !is.na(m) & !is.na(a$allele)
  a <- a[keep, , drop = FALSE]; m <- m[keep]
  long <- unique(data.frame(id = sd$id[m], day = sd$day[m], locus = a$target_name, allele = a$allele, stringsAsFactors = FALSE))
  long$pcr_density <- NA_real_
  # samples without alleles keep one empty row, so that they count as typed but negative
  empty <- sd[!key %in% paste(long$id, long$day) & !duplicated(key), , drop = FALSE]
  if (nrow(empty)) long <- rbind(long, data.frame(id = empty$id, day = empty$day, locus = NA, allele = NA, pcr_density = NA_real_))
  dens <- tapply(sd$pcr_density, key, function(z) if (all(is.na(z))) NA_real_ else max(z, na.rm = TRUE))
  long$pcr_density <- as.numeric(dens[paste(long$id, long$day)])
  list(data = long, issues = issues)
}

#' Read amplicon sequencing allele data with its sample sheet
#' @export
read_ampseq <- function(allele_path, samples_path, allele_col = "pseudocigar_masked", markers = default_markers(),
                        clinical_ids = NULL, min_reads = 0, lang = "en") {
  conv <- ampseq_to_long(.read_any(allele_path), .read_any(samples_path), allele_col, min_reads, lang,
                         file = basename(allele_path))
  if (is.null(conv$data)) return(list(samples = NULL, alleles = NULL, issues = conv$issues, lang = lang))
  g <- genotypes_from_df(conv$data, markers, clinical_ids, lang, file = basename(allele_path))
  g$issues <- rbind(conv$issues, g$issues)
  g
}

#' Read the day 7 drug concentration file
#' @export
read_concentration <- function(path, clinical_ids = NULL, lang = NULL) {
  concentration_from_df(.read_any(path), clinical_ids, lang, file = basename(path))
}

#' Standardise and validate a concentration data frame already in memory
#' @export
concentration_from_df <- function(raw, clinical_ids = NULL, lang = NULL, file = "concentration") {
  dict <- concentration_dictionary()
  st <- .standardise_names(raw, dict)
  df <- st$df
  mlang <- if (is.null(lang)) ifelse(is.na(st$lang), "en", st$lang) else lang
  issues <- .new_issues()
  for (m in setdiff(dict$key[dict$required], names(df))) {
    issues <- .add_issue(issues, "error", file, column = m, message = .msg("missing_col", mlang, m))
  }
  if (nrow(issues)) return(list(data = NULL, issues = issues, lang = mlang))
  if (!"blq" %in% names(df)) df$blq <- NA
  df <- data.frame(id = df$id, d7_conc = .num(df$d7_conc),
                   blq = toupper(df$blq) %in% c("TRUE", "1", "YES", "SIM", "T", "VERDADEIRO"),
                   stringsAsFactors = FALSE)
  df <- df[!is.na(df$id) & !is.na(df$d7_conc), ]
  if (!is.null(clinical_ids)) {
    for (u in setdiff(df$id, clinical_ids)) issues <- .add_issue(issues, "warning", file, NA, u, NA,
                                                                 .msg("conc_unknown_id", mlang, u))
  }
  list(data = df, issues = issues, lang = mlang)
}

# Data checks of low concentrations (zeros, ties at the minimum, BLQ, values near LLOQ/2)
.conc_issues <- function(conc, lloq = NA, lang = "en", file = "concentration") {
  issues <- .new_issues()
  if (is.null(conc) || !nrow(conc)) return(issues)
  v <- conc$d7_conc
  nz <- sum(v <= 0, na.rm = TRUE)
  if (nz) issues <- .add_issue(issues, "info", file, message = .msg("conc_zero", lang, nz))
  mn <- min(v, na.rm = TRUE); nt <- sum(abs(v - mn) < 1e-12, na.rm = TRUE)
  if (nt > 1) issues <- .add_issue(issues, "info", file, message = .msg("conc_min_ties", lang, format(mn), nt))
  if (!is.null(lloq) && !is.na(lloq)) {
    nb <- sum(v < lloq - 1e-12, na.rm = TRUE)
    if (nb || any(conc$blq)) issues <- .add_issue(issues, "info", file, message = .msg("conc_below_lloq", lang, nb, lloq, sum(conc$blq)))
    nh <- sum(abs(v - lloq / 2) <= 0.001, na.rm = TRUE)
    if (nh) issues <- .add_issue(issues, "info", file, message = .msg("conc_half_lloq", lang, nh, signif(lloq / 2, 3)))
  }
  issues
}

#' Read a drug table (template "drugs"); returns list(drugs, bands)
#' @export
read_drugs <- function(path) {
  sheets <- readxl::excel_sheets(path)
  d <- as.data.frame(readxl::read_excel(path, sheet = sheets[sheets %in% .data_sheets][1]))
  b <- as.data.frame(readxl::read_excel(path, sheet = sheets[sheets %in% c("Dosing_bands", "Faixas_dose", "Tranches_dose")][1]))
  d$follow_up_days <- as.numeric(d$follow_up_days)
  d$doses_per_day <- as.numeric(d$doses_per_day)
  b$min_kg <- as.numeric(b$min_kg); b$max_kg <- as.numeric(b$max_kg)
  b$mg_per_dose <- as.numeric(b$mg_per_dose)
  list(drugs = d, bands = b)
}
