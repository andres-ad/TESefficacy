# Text formatting shared by the exports: italics (gene names; n, N and p) and
# abbreviation lists for table footnotes and figure legends.

# Gene names and the statistical symbols n, N and p are set in italics
.ital_regex <- "(?<![A-Za-z0-9_])(msp1|msp2|glurp|pfmdr1|mdr1|pfcrt|crt|pfk13|k13|kelch13|n|N|p)(?![A-Za-z0-9_])"

# Split a string into list(txt, ital) pieces
.split_ital <- function(x) {
  if (is.na(x) || !nzchar(x)) return(data.frame(txt = if (is.na(x)) "" else x, ital = FALSE, stringsAsFactors = FALSE))
  m <- gregexpr(.ital_regex, x, perl = TRUE)[[1]]
  if (m[1] == -1) return(data.frame(txt = x, ital = FALSE, stringsAsFactors = FALSE))
  st <- as.integer(m); en <- st + attr(m, "match.length") - 1L
  out <- list(); pos <- 1L
  for (k in seq_along(st)) {
    if (st[k] > pos) out[[length(out) + 1]] <- data.frame(txt = substr(x, pos, st[k] - 1L), ital = FALSE)
    out[[length(out) + 1]] <- data.frame(txt = substr(x, st[k], en[k]), ital = TRUE)
    pos <- en[k] + 1L
  }
  if (pos <= nchar(x)) out[[length(out) + 1]] <- data.frame(txt = substr(x, pos, nchar(x)), ital = FALSE)
  do.call(rbind, out)
}

# Italicise gene names and n, N, p in every cell of a flextable. Call before
# the text styles (bold, size, colour) are set: the new chunks inherit them.
.italicize_ft <- function(ft, parts = c("header", "body", "footer")) {
  for (part in parts) {
    nr <- flextable::nrow_part(ft, part)
    if (!nr) next
    dat <- ft[[part]]$content$content$data
    keys <- ft$col_keys
    for (i in seq_len(nr)) for (j in seq_along(keys)) {
      ch <- dat[[i, j]]
      if (is.null(ch) || !nrow(ch)) next
      # cells already composed of several chunks (e.g. formatted labels) are left as they are
      if (nrow(ch) > 1 || any(!is.na(ch$italic))) next
      txt <- ch$txt[1]
      if (is.na(txt) || !grepl(.ital_regex, txt, perl = TRUE)) next
      sp <- .split_ital(txt)
      chunks <- lapply(seq_len(nrow(sp)), function(k) if (sp$ital[k]) flextable::as_i(sp$txt[k]) else flextable::as_chunk(sp$txt[k]))
      ft <- flextable::compose(ft, i = i, j = keys[j], part = part, value = do.call(flextable::as_paragraph, chunks))
    }
  }
  ft
}

# officer text chunks of a string, with italics
.ftext_ital <- function(x, prop) {
  sp <- .split_ital(x)
  lapply(seq_len(nrow(sp)), function(k) officer::ftext(sp$txt[k], if (sp$ital[k]) stats::update(prop, italic = TRUE) else prop))
}

# ---- abbreviations -------------------------------------------------------------

.abbrev_dict <- function(lang = "en", drugs = default_drugs()) {
  en <- c(ACPR = "adequate clinical and parasitological response", ETF = "early treatment failure",
          LCF = "late clinical failure", LPF = "late parasitological failure", LTF = "late treatment failure",
          qPCR = "quantitative polymerase chain reaction", PCR = "polymerase chain reaction",
          WHO = "World Health Organization", CI = "confidence interval", IQR = "interquartile range",
          OR = "odds ratio", GMR = "geometric mean ratio", WAZ = "weight-for-age z-score",
          LLOQ = "lower limit of quantification", BLQ = "below the limit of quantification",
          COI = "complexity of infection", `P(R)` = "posterior probability of recrudescence",
          He = "expected heterozygosity", ESS = "effective sample size", MCMC = "Markov chain Monte Carlo",
          GVIF = "generalised variance inflation factor", KM = "Kaplan-Meier",
          LFU = "lost to follow-up", WTH = "withdrawal of consent", VIO = "protocol violation", SPP = "non-falciparum species",
          NI = "new infection", IND = "indeterminate")
  pt <- c(RPCA = "resposta clínica e parasitológica adequada", FTP = "falha terapêutica precoce",
          FCT = "falha clínica tardia", FPT = "falha parasitológica tardia", FTT = "falha terapêutica tardia",
          qPCR = "reacção em cadeia da polimerase quantitativa", PCR = "reacção em cadeia da polimerase",
          OMS = "Organização Mundial da Saúde", IC95 = "intervalo de confiança de 95%", IIQ = "intervalo interquartílico",
          OR = "odds ratio", RMG = "razão de médias geométricas", LLOQ = "limite inferior de quantificação",
          LIQ = "limite inferior de quantificação", BLQ = "abaixo do limite de quantificação",
          COI = "complexidade da infecção", `P(R)` = "probabilidade a posteriori de recrudescência",
          He = "heterozigosidade esperada", ESS = "tamanho efectivo da amostra", MCMC = "Monte Carlo via cadeias de Markov",
          GVIF = "factor de inflação da variância generalizado", KM = "Kaplan-Meier",
          LFU = "perdido no seguimento", WTH = "retirada do consentimento", VIO = "violação do protocolo",
          SPP = "espécie não falciparum", NI = "nova infecção", IND = "indeterminado")
  d <- if (identical(lang, "pt")) pt else en
  dn <- stats::setNames(tolower(drugs$name), drugs$drug)
  if (identical(lang, "pt")) dn <- tr(dn, "pt")
  c(d, dn)
}

#' Abbreviation line for a footnote or legend
#'
#' Lists, in order of first appearance, the abbreviations used in `texts` that
#' are not already defined there ("ACPR: ..." or "ACPR, ...").
#' @return a string ("Abbreviations: ACPR, adequate ...; ...") or NULL
#' @keywords internal
.abbrev_line <- function(texts, lang = "en", drugs = default_drugs(), defined = character()) {
  txt <- paste(unlist(texts), collapse = " \n ")
  if (!nzchar(txt)) return(NULL)
  dict <- .abbrev_dict(lang, drugs)
  pos <- vapply(names(dict), function(k) {
    pat <- if (k == "IC95") "IC ?95" else if (k == "P(R)") "P\\(R\\)" else paste0("(?<![A-Za-z0-9])", k, "(?![A-Za-z0-9])")
    m <- regexpr(pat, txt, perl = TRUE)
    if (m == -1) NA_integer_ else as.integer(m)
  }, integer(1))
  keep <- names(dict)[!is.na(pos)]
  if ("qPCR" %in% keep) pos["PCR"] <- min(pos["PCR"], pos["qPCR"], na.rm = TRUE)
  keep <- keep[order(pos[keep])]
  already <- vapply(keep, function(k) grepl(paste0("(^|[ (;])", if (k == "P(R)") "P\\(R\\)" else k, "(: | = |, [a-z])"), paste(defined, collapse = " "), perl = TRUE), logical(1))
  keep <- keep[!already]
  if (!length(keep)) return(NULL)
  lab <- ifelse(keep == "IC95", "IC95%", keep)
  paste0(if (identical(lang, "pt")) "Abreviaturas: " else "Abbreviations: ", paste(paste0(lab, ", ", dict[keep]), collapse = "; "), ".")
}

# Add the abbreviation line to a report table (title, data and footnotes are scanned)
.add_abbrev <- function(tab, lang = "en", drugs = default_drugs()) {
  if (is.null(tab)) return(tab)
  d <- tab$data
  txt <- c(tab$title, names(d), unlist(lapply(d, as.character)), tab$footnote)
  a <- .abbrev_line(txt, lang, drugs, defined = tab$footnote)
  if (!is.null(a)) tab$footnote <- c(tab$footnote, a)
  tab
}
