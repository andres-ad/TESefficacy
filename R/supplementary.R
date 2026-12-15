# Supplementary File (Word and PDF) generated from the analysis that was run:
# methods and settings in prose and tables, data checks, recurrence
# classification, efficacy by classification method, Kaplan-Meier curves and
# day 7 drug concentration. Tables are numbered S1, S2, ... and figures S1, S2, ...

#' Sections that can be included in the Supplementary File
#' @export
supplementary_sections <- function() c("methods", "data", "recurrence", "efficacy", "km", "concentration", "diversity", "main")

#' Write the Supplementary File of an analysis
#'
#' @param res results of [finalize_tes()] (as in the app)
#' @param path output file (.docx or .pdf)
#' @param format "docx" or "pdf" (default: from the file extension)
#' @param title optional study title, printed under "Supplementary File"
#' @param sections any of [supplementary_sections()]: "methods" (methods and
#'   settings), "data" (data checks and plausibility), "recurrence" (recurrence
#'   classification), "efficacy" (efficacy by method and forest plots), "km"
#'   (Kaplan-Meier curves), "concentration" (day 7 drug concentration),
#'   "diversity" (marker diversity, Table S4 and Figure S1) and
#'   "main" (participants, baseline, early response and outcomes, i.e. the
#'   tables usually in the main text; off by default)
#' @param orientation "auto" (landscape when there are more than 6 study arms),
#'   "portrait" or "landscape"
#' @param land_tables put the wide tables (S2 genotyping by participant, S3
#'   agreement, S5 per protocol, S6 Kaplan-Meier) on landscape pages of a
#'   portrait document
#' @export
supplementary_file <- function(res, path, format = NULL, title = NULL,
                               sections = setdiff(supplementary_sections(), "main"),
                               orientation = c("auto", "portrait", "landscape"), land_tables = TRUE) {
  if (is.null(format)) format <- tolower(tools::file_ext(path))
  format <- match.arg(format, c("docx", "pdf"))
  orientation <- match.arg(orientation)
  arms <- arm_order(res$who, res$drugs)
  land <- orientation == "landscape" || (orientation == "auto" && nrow(arms) > 6)
  pg <- if (land) list(w = 11.69, h = 8.27) else list(w = 8.27, h = 11.69)   # A4
  pg$mar <- 0.885
  pg$cw <- pg$w - 2 * pg$mar   # 6.5 in in portrait
  blocks <- .supp_blocks(res, sections, title, pg$cw)
  # wide tables (S2, S3, S5, S6) on landscape pages when the document is portrait
  if (!land_tables || land) for (i in seq_along(blocks)) if (identical(blocks[[i]]$type, "table")) blocks[[i]]$landscape <- FALSE
  # a heading followed directly by a landscape table goes on the landscape page with it
  for (i in rev(seq_len(length(blocks) - 1))) if (blocks[[i]]$type %in% c("h1", "h2") && isTRUE(blocks[[i + 1]]$landscape)) blocks[[i]]$landscape <- TRUE
  if (format == "docx") .supp_docx(blocks, path, pg, arms) else .supp_pdf(blocks, path, pg, arms, res$settings$output_lang)
  invisible(path)
}

# ---- content ------------------------------------------------------------------

# Supplementary tables and figures with fixed numbers (results); all other
# tables and figures (methods, settings, data checks, diagnostics) are numbered
# SM1, SM2, ... in order of appearance.
.adj_method_name <- function(a, S) switch(a, none = S("none", "nenhuma"), holm = "Holm", BH = "Benjamini-Hochberg", bonferroni = "Bonferroni", a)

# Multiple-testing correction of the comparisons by genotyped outcome, in the text
.fill_adj <- function(x, s, L) {
  a <- if (is.null(s$conc_outcome_adjust)) "BH" else s$conc_outcome_adjust
  pt <- identical(L, "pt")
  nm <- c(holm = "Holm", BH = "Benjamini-Hochberg", bonferroni = "Bonferroni")
  adj <- if (a == "none") (if (pt) "sem correc\u00e7\u00e3o para testes m\u00faltiplos" else "without correction for multiple testing") else
    paste0(if (pt) "com ajuste de " else "with ", nm[[a]], if (pt) "" else " adjustment")
  lab <- if (a == "none") (if (pt) "n\u00e3o ajustados" else "unadjusted") else paste0(if (pt) "ajustados por " else "", nm[[a]], if (pt) "" else "-adjusted")
  gsub("%LAB%", lab, gsub("%ADJ%", adj, x, fixed = TRUE), fixed = TRUE)
}

# Numbers follow the order of first citation in the manuscript
.supp_numbers <- function() list(
  tables = c(t4b = "S1", t8 = "S2", t9 = "S3", t12 = "S4", t5 = "S5", t6 = "S6", t10f = "S7", t10e = "S8", t11 = "S9"),
  figures = c(pies = "S1", km_uncorrected = "S2", km_corrected = "S3", forest = "S4", conc_geno = "S5"),
  landscape = c("t8", "t9", "t5", "t6"))

.strip_plot_titles <- function(p) {
  if (is.null(p)) return(p)
  if (inherits(p, "patchwork")) {
    for (k in c("title", "subtitle", "caption")) p$patches$annotation[k] <- list(NULL)
    return(p)
  }
  p + ggplot2::labs(title = NULL, caption = NULL)
}

.supp_blocks <- function(res, sections, title, cw, cw_land = cw) {
  s <- res$settings
  L <- if (is.null(s$output_lang)) "en" else s$output_lang
  S <- function(en, pt) if (identical(L, "pt")) pt else en
  lab <- method_labels(res)
  n_methods <- length(res$methods)
  num <- .supp_numbers()
  B <- list()
  nsm <- 0; nfsm <- 0; tab_map <- character()
  add <- function(...) B[[length(B) + 1]] <<- list(...)
  h1 <- function(x) add(type = "h1", text = x)
  h2 <- function(x) add(type = "h2", text = x)
  p <- function(...) add(type = "p", text = paste0(...))
  word_t <- S("Table", "Tabela"); word_f <- S("Figure", "Figura")
  tbl <- function(tab, id = tab$id, long = FALSE) {
    if (is.null(tab) || is.null(tab$data) || !nrow(tab$data)) return(invisible())
    n <- if (!is.null(id) && id %in% names(num$tables)) num$tables[[id]] else { nsm <<- nsm + 1; paste0("SM", nsm) }
    m <- regmatches(tab$title, regexec("^(Table|Tabela) ([0-9]+[a-z]?)\\. (.*)$", tab$title))[[1]]
    body <- if (length(m) == 4) m[4] else tab$title
    if (length(m) == 4) tab_map[paste(m[2], m[3])] <<- paste0(word_t, " ", n)
    tab$title <- paste0(word_t, " ", n, ". ", body)
    tab$separators <- long
    tab <- .add_abbrev(tab, L, res$drugs)
    add(type = "table", tab = tab, landscape = !is.null(id) && id %in% num$landscape, number = n)
  }
  fig <- function(plot, w, h, title, legend = NULL, id = NULL, suffix = "") {
    if (is.null(plot)) return(invisible())
    n <- if (!is.null(id) && id %in% names(num$figures)) paste0(num$figures[[id]], suffix) else { nfsm <<- nfsm + 1; paste0("SM", nfsm) }
    sc <- min(1, cw / w)
    ab <- .abbrev_line(c(title, legend), L, res$drugs, defined = legend)
    add(type = "figure", plot = .strip_plot_titles(plot), width = w * sc, height = h * sc, nat_width = w, nat_height = h,
        label = paste0(word_f, " ", n, ". "), caption = paste(c(paste0(title, "."), legend, ab), collapse = " "))
  }
  st <- function(title, data, footnote = NULL) {
    data[] <- lapply(data, function(x) { x <- as.character(x); x[is.na(x)] <- "–"; x })
    list(id = NULL, title = title, data = data, footnote = footnote, plain = TRUE)
  }
  yn <- function(x) if (isTRUE(x)) S("yes", "sim") else S("no", "não")

  # ---- title
  add(type = "title", text = S("Supplementary File", "Ficheiro suplementar"),
      subtitle = if (!is.null(title) && nzchar(title)) title else NULL,
      date = paste0(format(Sys.Date(), "%Y-%m-%d"), " · TESefficacy ", utils::packageVersion("TESefficacy")))
  p(S("This file was generated by the TESefficacy application from the analysis that was run. It documents the methods and settings of the analysis and gives the results that support the main tables: ",
      "Este ficheiro foi gerado pela aplicação TESefficacy a partir da análise efectuada. Documenta os métodos e parâmetros da análise e apresenta os resultados que sustentam as tabelas principais: "),
    nrow(res$who), S(" participants in ", " participantes em "), length(unique(res$who$arm)),
    S(" study arms (", " braços do estudo ("), paste(unique(res$who$site), collapse = ", "), ").")

  drugs_used <- res$drugs[res$drugs$drug %in% unique(res$who$drug), , drop = FALSE]
  geno <- !is.null(res$recurrences) && nrow(res$recurrences) > 0 && n_methods > 0
  rule <- attr(res$match, "rule"); th <- attr(res$match, "thresholds")
  have_conc <- any(grepl("^t10", names(res$tables)))
  prob_methods <- intersect(c("malrebay", "aster"), names(res$methods))
  # the methods tables are numbered first: SM1 drugs, SM2 settings, SM3 markers, SM4 software
  ref_set <- paste0(word_t, " SM2"); ref_mk <- paste0(word_t, " SM3")

  # ---- 1. methods and settings
  if ("methods" %in% sections) {
    h1(S("Methods and settings of the analysis", "Métodos e parâmetros da análise"))
    h2(S("Classification of outcomes", "Classificação dos desfechos"))
    p(S("Treatment outcomes were classified from the visit data according to the WHO criteria (2009): early treatment failure (ETF), late clinical failure (LCF), late parasitological failure (LPF) and adequate clinical and parasitological response (ACPR); follow-up by drug in Table SM1. Patients who withdrew consent (WTH), had a protocol violation (VIO), a non-falciparum infection (SPP) or were lost to follow-up (LFU) did not reach a WHO outcome, unless treatment failure was observed before the exclusion.",
        "Os desfechos terapêuticos foram classificados a partir dos dados das visitas segundo os critérios da OMS (2009): falha terapêutica precoce (FTP), falha clínica tardia (FCT), falha parasitológica tardia (FPT) e resposta clínica e parasitológica adequada (RPCA); seguimento por fármaco na Tabela SM1. Os pacientes que retiraram o consentimento (WTH), tiveram uma violação do protocolo (VIO), uma infecção não falciparum (SPP) ou foram perdidos no seguimento (LFU) não atingiram um desfecho da OMS, salvo se a falha terapêutica foi observada antes da exclusão."))
    p(S(paste0("Baseline weight-for-age z-scores (WAZ) were computed with the WHO Child Growth Standards (under 5 years) and the WHO 2007 growth reference (5 to 10 years). Values outside the plausibility limits (", ref_set, ") were excluded from the baseline tables and from the dose calculation; the outcome classification is not affected."),
        paste0("Os z-scores peso-para-idade (WAZ) basais foram calculados com os padrões de crescimento infantil da OMS (menos de 5 anos) e a referência de crescimento da OMS de 2007 (5 a 10 anos). Os valores fora dos limites de plausibilidade (", ref_set, ") foram excluídos das tabelas basais e do cálculo da dose; a classificação dos desfechos não é afectada.")))
    h2(S("Efficacy", "Eficácia"))
    p(S("Efficacy was estimated by per-protocol and Kaplan-Meier analysis, without PCR correction (uncorrected) and with PCR correction by each recurrence classification method. Late failures before the early failure day (",
        "A eficácia foi estimada por análise por protocolo e de Kaplan-Meier, sem correcção por PCR (não corrigida) e com correcção por PCR com cada método de classificação das recorrências. As falhas tardias antes do dia de falha precoce ("),
      ref_set,
      S(") were counted as failures without genotyping. In the PCR-corrected analyses, new infections were excluded from the per-protocol analysis and censored on the day of recurrence in the Kaplan-Meier analysis; indeterminate recurrences were excluded from the per-protocol analysis and ",
        ") foram contadas como falhas sem genotipagem. Nas análises corrigidas por PCR, as novas infecções foram excluídas da análise por protocolo e censuradas no dia da recorrência na análise de Kaplan-Meier; as recorrências indeterminadas foram excluídas da análise por protocolo e "),
      if (identical(s$ind, "censor")) S("censored on the day of recurrence in", "censuradas no dia da recorrência na") else S("also excluded from", "também excluídas da"),
      S(" the Kaplan-Meier analysis. In the Kaplan-Meier analysis (WHO 2009, Appendix 9), patients with ACPR were censored on the last day of follow-up; patients lost to follow-up, withdrawn (WTH) or with a protocol violation (VIO) on the last scheduled visit attended (on or before the exclusion day, when given); and patients with a non-falciparum infection (SPP) on the day it was detected.",
        " análise de Kaplan-Meier. Na análise de Kaplan-Meier (OMS 2009, Anexo 9), os pacientes com RPCA foram censurados no último dia do seguimento; os pacientes perdidos no seguimento, retirados (WTH) ou com violação do protocolo (VIO) na última visita programada a que compareceram (até ao dia de exclusão, quando indicado); e os pacientes com infecção não falciparum (SPP) no dia em que foi detectada."),
      if (!is.null(res$efficacy$secondary)) S(" Secondary outcome: only ETF and LCF are failures; LPF are excluded from the per-protocol analysis and censored on the day of recurrence in the Kaplan-Meier analysis.",
                                             " Desfecho secundário: só FTP e FCT são falhas; as FPT são excluídas da análise por protocolo e censuradas no dia da recorrência na análise de Kaplan-Meier.") else "")
    p(S("Confidence intervals (CI), deterministic classifications: per protocol, exact Clopper-Pearson 95% CI; Kaplan-Meier, Greenwood variance with the log-log transformation. When no failures occurred, the Kaplan-Meier estimate is 100% and the lower bound is the exact 95% Clopper-Pearson bound for the number of participants still at risk at the end of follow-up (n), 0.025^(1/n).",
        "Intervalos de confiança (IC), classificações determinísticas: por protocolo, IC95% exacto de Clopper-Pearson; Kaplan-Meier, variância de Greenwood com a transformação log-log. Sem falhas, a estimativa de Kaplan-Meier é 100% e o limite inferior é o limite exacto de Clopper-Pearson a 95% para o número de participantes ainda em risco no fim do seguimento (n), 0,025^(1/n)."))
    if (length(prob_methods))
      p(S("Probabilistic classifications (MalReBay, ASTER) were propagated to efficacy in three steps. (1) A set of classifications of all recurrences was drawn ",
          "As classificações probabilísticas (MalReBay, ASTER) foram propagadas para a eficácia em três passos. (1) Foi sorteado "),
        s$n_draws,
        S(" times: for ASTER, each recurrence independently as recrudescence with its posterior probability of recrudescence, P(R); for MalReBay, one draw of the posterior distribution per set, which keeps the dependence between recurrences. (2) Per-protocol and Kaplan-Meier efficacy were computed for each set; the point estimate is their mean. (3) For each set, one value was drawn from a Jeffreys beta distribution of the estimate (per protocol: participants with and without failure; Kaplan-Meier: an effective sample size S(1 − S)/SE², with S the estimate and SE its Greenwood standard error); the 95% interval is the 2.5th to 97.5th percentiles of these values, combining classification and sampling uncertainty. Numbers of participants and failures are means over the sets.",
          " conjuntos de classificações de todas as recorrências: no ASTER, cada recorrência independentemente como recrudescência com a sua probabilidade a posteriori de recrudescência, P(R); no MalReBay, uma amostra da distribuição a posteriori por conjunto, que mantém a dependência entre recorrências. (2) A eficácia por protocolo e de Kaplan-Meier foi calculada em cada conjunto; a estimativa pontual é a sua média. (3) Em cada conjunto foi sorteado um valor de uma distribuição beta de Jeffreys da estimativa (por protocolo: participantes com e sem falha; Kaplan-Meier: um tamanho efectivo da amostra S(1 − S)/EP², sendo S a estimativa e EP o seu erro-padrão de Greenwood); o intervalo de 95% vai do percentil 2,5 ao 97,5 destes valores e combina a incerteza da classificação e da amostragem. Os números de participantes e de falhas são médias entre conjuntos."))
    if (geno) {
      h2(S("Classification of recurrences", "Classificação das recorrências"))
      mk <- res$markers
      frag <- mk$binning_method != "exact" & mk$marker %in% unique(res$geno$alleles$marker)
      tol_used <- .match_tol(mk)[frag]
      ck <- attr(mk, "check")
      if (identical(rule, "percent")) {
        p(S("Match counting: per-locus comparison of the day 0 and recurrence alleles at ", "Contagem de correspondências: comparação por locus dos alelos do dia 0 e da recorrência em "),
          th[["n_loci"]], S(" loci (exact allele matching). Recrudescence when at least ", " loci (correspondência exacta dos alelos). Recrudescência quando pelo menos "),
          th[["loose"]], "% (", lab[["who_2of3"]], S(") or ", ") ou "), th[["strict"]], "% (", lab[["who_3of3"]],
          S(") of the loci typed in both samples share an allele; otherwise new infection; indeterminate when fewer than ",
            ") dos loci tipados nas duas amostras partilham um alelo; caso contrário, nova infecção; indeterminado quando menos de "),
          th[["min_typed"]], S("% of the loci were typed in both samples.", "% dos loci foram tipados nas duas amostras."))
      } else {
        nl <- length(attr(res$match, "loci")); kk <- round(0.7 * nl)
        p(S("Match counting: per-locus comparison of the day 0 and recurrence alleles at ", "Contagem de correspondências: comparação por locus dos alelos do dia 0 e da recorrência em "),
          paste(attr(res$match, "loci"), collapse = ", "),
          S(" (msp1 and msp2 families pooled per locus). ", " (famílias de msp1 e msp2 agrupadas por locus). "),
          lab[["who_2of3"]], S(": recrudescence when at least ", ": recrudescência quando pelo menos "), kk, S(" of the ", " dos "), nl,
          S(" loci share an allele and new infection when more than ", " loci partilham um alelo e nova infecção quando mais de "), nl - kk,
          S(" loci do not; ", " loci não partilham; "), lab[["who_3of3"]],
          S(": recrudescence when all loci share an allele and new infection when any typed locus does not. Otherwise the recurrence is indeterminate (loci not typed in one of the samples). A locus is scored when both samples have at least one allele.",
            ": recrudescência quando todos os loci partilham um alelo e nova infecção quando algum locus tipado não partilha. Caso contrário, a recorrência é indeterminada (loci não tipados numa das amostras). Um locus é avaliado quando as duas amostras têm pelo menos um alelo."))
      }
      if (any(frag)) {
        binned <- !is.null(ck) && all(ck$sizes == "binned")
        p(S("Allele definitions. ", "Definição dos alelos. "),
          if (!is.null(ck)) (if (binned) S("The fragment sizes in the genotype file are binned to known alleles (whole numbers; adjacent alleles about one repeat unit apart). ",
                                            "Os tamanhos de fragmento do ficheiro de genótipos estão agrupados em alelos conhecidos (números inteiros; alelos adjacentes separados por cerca de uma unidade de repetição). ")
                             else S("The fragment sizes in the genotype file are raw sizes for at least one marker (", "Os tamanhos de fragmento do ficheiro de genótipos são tamanhos brutos para pelo menos um marcador (")) else "",
          if (!is.null(ck) && !binned) paste0(paste(ck$marker[ck$sizes == "raw"], collapse = ", "), "). ") else "",
          if (isTRUE(s$snap_alleles)) paste0(S("Sizes off the allele grid but within the binning window of a known allele were moved to that allele before all analyses (n = ",
                                               "Os tamanhos fora da grelha de alelos mas dentro da janela de um alelo conhecido foram deslocados para esse alelo antes de todas as an\u00e1lises (n = "),
                                             if (is.null(attr(res$geno, "snapped"))) 0 else nrow(attr(res$geno, "snapped")), "; ", ref_set, "). ") else "",
          S("Match counting compares the sizes directly, without binning: two fragments of the same marker are the same allele when ",
            "A contagem de correspondências compara os tamanhos directamente, sem agrupamento: dois fragmentos do mesmo marcador são o mesmo alelo quando "),
          if (all(tol_used %in% 0)) S("their sizes are identical", "os tamanhos são idênticos") else S("their sizes differ by no more than the matching tolerance", "os tamanhos diferem no máximo pela tolerância de correspondência"),
          " (", ref_mk, S("). The default tolerances (2 bp for msp1, msp2 and glurp, 3 bp for poly-α and trinucleotide microsatellites) are the repeat lengths used by MalReBay; MalReBay bins the raw sizes itself with these repeat lengths.",
                         "). As tolerâncias por defeito (2 pb para msp1, msp2 e glurp, 3 pb para poli-α e microssatélites de trinucleótidos) são os comprimentos de repetição usados pelo MalReBay; o MalReBay agrupa ele próprio os tamanhos brutos com estes comprimentos de repetição."),
          if (!is.null(res$aster) || !is.null(res$tables$t12))
            paste0(S(" For ASTER and for marker diversity, TESefficacy groups the sizes of each marker into alleles within the matching tolerance (",
                     " Para o ASTER e para a diversidade dos marcadores, o TESefficacy agrupa os tamanhos de cada marcador em alelos dentro da tolerância de correspondência ("),
                   if (identical(s$aster_binning, "chained")) S("chained binning: a new allele starts at every gap larger than the tolerance, so an allele can span more than the tolerance",
                                                               "agrupamento encadeado: um novo alelo começa em cada intervalo maior do que a tolerância, pelo que um alelo pode abranger mais do que a tolerância")
                   else S("pairwise binning: an allele takes the sizes within the tolerance of its smallest size, so no two sizes of an allele differ by more than the tolerance",
                          "agrupamento por pares: um alelo inclui os tamanhos dentro da tolerância do seu menor tamanho, pelo que dois tamanhos do mesmo alelo nunca diferem mais do que a tolerância"),
                   if (!is.null(res$aster$binning$widest)) paste0(S("; widest allele ", "; alelo mais largo "), max(res$aster$binning$widest$width), S(" bp", " pb")) else "",
                   ").") else "")
      }
      grp <- switch(s$group, site = S("per site", "por local"), arm = S("per study arm", "por braço do estudo"), S("pooled over the study", "para todo o estudo"))
      if (!is.null(res$malrebay)) p(S("Bayesian classification: MalReBay (Stan implementation of the algorithm of Plucinski et al.), with allele frequencies estimated ",
                                      "Classificação bayesiana: MalReBay (implementação em Stan do algoritmo de Plucinski et al.), com frequências alélicas estimadas "),
                                    grp, S("; Markov chain Monte Carlo settings in ", "; parâmetros do Monte Carlo via cadeias de Markov na "), ref_set,
                                    S(" and convergence in Table <<conv>>.", " e convergência na Tabela <<conv>>."))
      if (!is.null(res$aster)) p(S("ASTER (asterTES): likelihood of the day 0 and recurrence genotypes under recrudescence and new infection, with complexity of infection (COI, ",
                                   "ASTER (asterTES): verosimilhança dos genótipos do dia 0 e da recorrência sob recrudescência e nova infecção, com complexidade da infecção (COI, "),
                                 if (identical(s$aster_coi, "highest")) S("highest", "maior") else S("second-highest", "segundo maior"),
                                 S(" number of alleles across loci), allele frequencies (", " número de alelos entre loci), frequências alélicas ("),
                                 if (identical(s$aster_freq, "detection")) S("detection-based", "baseadas nas detecções") else S("maximum likelihood accounting for COI", "máxima verosimilhança tendo em conta a COI"),
                                 S(") and background relatedness estimated with dcifer ", ") e parentesco de fundo estimados com dcifer "),
                                 grp, S(", an allele detection probability that depends on parasite density (qPCR, or microscopy when qPCR is missing) and a prior probability of recrudescence (",
                                        ", uma probabilidade de detecção dos alelos que depende da densidade parasitária (qPCR, ou microscopia na falta de qPCR) e uma probabilidade a priori de recrudescência ("),
                                 if (identical(s$aster_posterior, "empirical")) S("updated per study arm by empirical Bayes", "actualizada por braço do estudo por Bayes empírico") else S("fixed", "fixa"),
                                 S("); values of these settings in ", "); valores destes parâmetros na "), ref_set, ".")
      p(S("Primary classification method (outcome tables and analyses by genotyped outcome): ", "Método de classificação principal (tabelas de desfechos e análises por desfecho genotipado): "),
        if (s$primary_method %in% names(lab)) lab[[s$primary_method]] else s$primary_method, ".")
    }
    if (have_conc) {
      h2(S("Day 7 drug concentration", "Concentração do fármaco no dia 7"))
      covs <- c(dose = S("dose (mg/kg/day)", "dose (mg/kg/dia)"), waz = S("weight-for-age z-score", "z-score peso-para-idade"), age = S("age", "idade"), sex = S("sex", "sexo"))
      ad <- if (is.null(s$conc_adjust)) c(unc = "full", cor = "single", new = "single") else s$conc_adjust
      lloq <- s$conc_lloq; blq <- if (is.null(s$conc_blq)) "auto" else s$conc_blq
      if (blq == "auto") blq <- if (is.na(lloq)) "none" else "impute"
      p(S("Day 7 ", "As concentrações de "), tr(s$conc_name, L), S(" concentrations in the ", " no dia 7 nos braços "), paste(s$conc_drug, collapse = ", "),
        S(" arms were compared by outcome", " foram comparadas por desfecho"),
        if (!is.na(s$conc_threshold)) S(" and with the threshold given in ", " e com o limiar indicado na ") else "", if (!is.na(s$conc_threshold)) ref_set else "",
        S(". Values below the lower limit of quantification (LLOQ; values flagged by the laboratory and concentrations of zero) were ",
          ". Os valores abaixo do limite inferior de quantificação (LLOQ; valores assinalados pelo laboratório e concentrações iguais a zero) foram "),
        switch(blq, impute = S("set to LLOQ/2 (values already at LLOQ/2 were not imputed again)", "substituídos por LLOQ/2 (os valores já iguais a LLOQ/2 não foram imputados de novo)"),
               exclude = S("excluded", "excluídos"),
               upper = S("set to the LLOQ", "substituídos pelo LLOQ"),
               lower = S("set to a near-zero lower bound", "substituídos por um limite inferior próximo de zero"),
               S("kept as reported; rank-based comparisons include them and concentrations of zero are excluded from the log-scale models",
                 "mantidos como reportados; as comparações baseadas em postos incluem-nos e as concentrações iguais a zero são excluídas dos modelos em escala logarítmica")), ". ",
        S("Treatment failure was modelled with Firth's penalised logistic regression of the log2 concentration (odds ratio per halving). ",
          "A falha terapêutica foi modelada com regressão logística penalizada de Firth do log2 da concentração (odds ratio por redução para metade). "),
        S("Uncorrected failure: crude model and a model adjusted for site (categorical) and ", "Falha não corrigida: modelo bruto e modelo ajustado para o local (categórico) e "),
        if (length(s$conc_covariates)) paste(covs[s$conc_covariates], collapse = ", ") else S("no covariates", "nenhuma covariável"),
        S(" (continuous, linear terms). ", " (termos contínuos, lineares). "),
        if (any(ad[c("cor", "new")] == "single")) S("PCR-corrected failure and new infection, with fewer events: crude model as the main estimate, and models adjusted for one covariate at a time (site, dose, weight-for-age z-score, age), reporting each odds ratio and their range; events per variable are given with each model. ",
                                                     "Falha corrigida por PCR e nova infecção, com menos eventos: modelo bruto como estimativa principal e modelos ajustados para uma covariável de cada vez (local, dose, z-score peso-para-idade, idade), apresentando cada odds ratio e o seu intervalo; o número de eventos por variável é dado com cada modelo. ") else "",
        .fill_adj(S("Concentrations by genotyped outcome (ACPR, recrudescence, new infection) were compared within each site with Wilcoxon rank-sum tests (one-sided for recrudescence, lower concentrations; two-sided for ACPR vs new infection) %ADJ%, and across sites with a linear regression of the log concentration on outcome adjusted for site. Determinants of the concentration were assessed with multivariable linear regression of the log concentration on ",
          "As concentrações por desfecho genotipado (RPCA, recrudescência, nova infecção) foram comparadas em cada local com testes de Wilcoxon (unilaterais para a recrudescência, concentrações mais baixas; bilaterais para RPCA vs nova infecção) %ADJ%, e entre locais com uma regressão linear do logaritmo da concentração sobre o desfecho ajustada para o local. Os determinantes da concentração foram avaliados com regressão linear multivariável do logaritmo da concentração sobre "), s, L),
        if (length(s$conc_covariates)) paste(covs[s$conc_covariates], collapse = ", ") else S("no covariates", "nenhuma covariável"),
        if (identical(s$conc_mvr_pop, "all")) S(", adjusted for outcome, in all participants.", ", ajustada para o desfecho, em todos os participantes.") else S(", in participants with ACPR.", ", nos participantes com RPCA."))
    }
    tbl(st(S("Drugs and follow-up", "Fármacos e seguimento"),
           setNames(data.frame(drugs_used$drug, drugs_used$name, drugs_used$follow_up_days, drugs_used$artemisinin, drugs_used$doses_per_day),
                    c(S("Code", "Código"), S("Drug", "Fármaco"), S("Follow-up (days)", "Seguimento (dias)"),
                      S("Artemisinin component", "Componente artemisinina"), S("Doses per day", "Doses por dia"))),
           S("Dose per kg was computed from the day 0 weight and the protocol weight bands.", "A dose por kg foi calculada a partir do peso no dia 0 e das faixas de peso do protocolo.")))
    bd <- res$bands
    if (!is.null(bd) && nrow(bd <- bd[bd$drug %in% drugs_used$drug, , drop = FALSE])) {
      bd <- bd[order(match(bd$drug, drugs_used$drug), bd$min_kg), , drop = FALSE]
      dpd <- drugs_used$doses_per_day[match(bd$drug, drugs_used$drug)]
      kg <- function(x) format(x, trim = TRUE, drop0trailing = TRUE)
      band <- ifelse(is.infinite(bd$max_kg), paste0("≥ ", kg(bd$min_kg)), paste0(kg(bd$min_kg), S(" to < ", " a < "), kg(bd$max_kg)))
      day_mg <- bd$mg_per_dose * dpd
      rng <- ifelse(is.infinite(bd$max_kg), paste0("≤ ", .f(day_mg / bd$min_kg, 1)),
                    paste0(.f(day_mg / bd$max_kg, 1), "–", .f(day_mg / bd$min_kg, 1)))
      tbl(st(S("Dosing weight bands (artemisinin component)", "Faixas de peso para a dosagem (componente artemisinina)"),
             setNames(data.frame(bd$drug, band, kg(bd$mg_per_dose), dpd, kg(day_mg), rng, stringsAsFactors = FALSE),
                      c(S("Code", "Código"), S("Weight (kg)", "Peso (kg)"), S("mg per dose", "mg por dose"), S("Doses per day", "Doses por dia"),
                        S("mg per day", "mg por dia"), S("mg/kg/day across the band", "mg/kg/dia na faixa"))),
             S("Lower limit inclusive, upper limit exclusive. mg/kg/day across the band: daily dose divided by the upper and lower weight limits of the band.",
               "Limite inferior incluído, limite superior excluído. mg/kg/dia na faixa: dose diária dividida pelos limites de peso superior e inferior da faixa.")))
    }
    tbl(st(S("Analysis settings", "Parâmetros da análise"), .supp_settings(res, S)))
    if (geno && !is.null(res$markers)) {
      mk <- res$markers
      used <- if (!is.null(res$geno$alleles)) unique(c(res$geno$alleles$marker, res$geno$alleles$locus)) else mk$marker
      mk <- mk[mk$marker %in% used | mk$locus %in% used, , drop = FALSE]
      if (nrow(mk)) {
        meth <- c(msp_glurp = S("fragment size (msp1/msp2/glurp)", "tamanho de fragmento (msp1/msp2/glurp)"),
                  microsatellite = S("fragment size (microsatellite)", "tamanho de fragmento (microssatélite)"), exact = S("categorical (exact)", "categórico (exacto)"))
        ck <- attr(res$markers, "check")
        szs <- if (!is.null(ck)) ck$sizes[match(mk$marker, ck$marker)] else rep(NA, nrow(mk))
        szs <- ifelse(is.na(szs), "–", ifelse(szs == "binned", S("binned", "agrupados"), S("raw", "brutos")))
        tolm <- .match_tol(mk)
        tbl(st(S("Genotyping markers", "Marcadores de genotipagem"),
               setNames(data.frame(mk$marker, mk$locus, ifelse(mk$binning_method %in% names(meth), meth[mk$binning_method], mk$binning_method),
                                   szs, ifelse(is.na(mk$tolerance_bp), "–", mk$tolerance_bp), ifelse(is.na(tolm), "–", tolm)),
                        c(S("Marker", "Marcador"), "Locus", S("Allele type", "Tipo de alelo"), S("Sizes in the file", "Tamanhos no ficheiro"),
                          S("Repeat length (bp)", "Comprimento de repetição (pb)"), S("Matching tolerance (bp)", "Tolerância de correspondência (pb)"))),
               c(S("Matching tolerance: largest size difference for two fragments of the same marker to be the same allele in match counting (0: identical sizes, used for sizes binned to known alleles). Repeat length: MalReBay repeat length (default tolerance).",
                   "Tolerância de correspondência: maior diferença de tamanho para que dois fragmentos do mesmo marcador sejam o mesmo alelo na contagem de correspondências (0: tamanhos idênticos, usado para tamanhos agrupados em alelos conhecidos). Comprimento de repetição: comprimento de repetição do MalReBay (tolerância por defeito)."),
                 S("Sizes in the file: binned when all sizes are whole numbers and few distinct sizes are closer than the repeat length.",
                   "Tamanhos no ficheiro: agrupados quando todos os tamanhos são inteiros e poucos tamanhos distintos estão mais próximos do que o comprimento de repetição."))))
      }
    }
    tbl(st(S("Software", "Software"), .supp_versions(S)))
  }

  # ---- 2. data checks
  if ("data" %in% sections) {
    h1(S("Data checks", "Verificação dos dados"))
    iss <- res$issues
    lv <- c(error = S("Errors", "Erros"), warning = S("Warnings", "Avisos"), info = S("Information", "Informação"))
    if (!is.null(iss) && nrow(iss)) {
      cnt <- as.data.frame.matrix(table(iss$file, factor(iss$level, levels = names(lv))))
      names(cnt) <- lv[names(cnt)]
      cnt <- cbind(setNames(data.frame(rownames(cnt)), S("File", "Ficheiro")), cnt)
      p(S("The input files were checked when they were loaded. ", "Os ficheiros de entrada foram verificados quando foram carregados. "),
        sum(iss$level == "error"), S(" error(s), ", " erro(s), "), sum(iss$level == "warning"), S(" warning(s) and ", " aviso(s) e "),
        sum(iss$level == "info"), S(" informative message(s).", " mensagem(ns) informativa(s)."))
      tbl(st(S("Data checks by file", "Verificação dos dados por ficheiro"), cnt))
      w <- iss[iss$level %in% c("error", "warning"), , drop = FALSE]
      if (nrow(w)) {
        nmax <- 150
        fn <- if (nrow(w) > nmax) paste0(S("First ", "Primeiras "), nmax, S(" of ", " de "), nrow(w), S(" messages; all are in the Excel export (sheet data_issues).", " mensagens; todas estão na exportação em Excel (folha data_issues).")) else NULL
        w <- utils::head(w, nmax)
        w$level <- c(error = S("Error", "Erro"), warning = S("Warning", "Aviso"))[w$level]
        tbl(st(S("Errors and warnings of the data checks", "Erros e avisos da verificação dos dados"),
               setNames(w[, c("level", "file", "row", "id", "column", "message")],
                        c(S("Level", "Nível"), S("File", "Ficheiro"), S("Row", "Linha"), S("Patient", "Paciente"), S("Column", "Coluna"), S("Message", "Mensagem"))), fn), long = TRUE)
      }
      inf <- iss[iss$level == "info" & iss$file %in% c("genotypes", "concentration"), , drop = FALSE]
      if (nrow(inf)) tbl(st(S("Genotype and concentration checks", "Verificações dos genótipos e das concentrações"),
                            setNames(inf[, c("file", "column", "message")], c(S("File", "Ficheiro"), S("Marker", "Marcador"), S("Message", "Mensagem")))))
    } else {
      p(S("The input files were checked when they were loaded; no errors or warnings were found.", "Os ficheiros de entrada foram verificados quando foram carregados; não foram encontrados erros nem avisos."))
    }
    os <- outlier_summary(res$base, s$limits)
    os$variable <- tr(os$variable, L)
    names(os) <- c(S("Variable", "Variável"), S("Lower limit", "Limite inferior"), S("Upper limit", "Limite superior"), S("Checked", "Verificados"),
                   S("Excluded (low)", "Excluídos (baixos)"), S("Excluded (high)", "Excluídos (altos)"), S("Observed range", "Intervalo observado"),
                   S("Percentiles 1–99", "Percentis 1–99"))[seq_along(os)]
    tbl(st(S("Plausibility checks of baseline values", "Verificação da plausibilidade dos valores basais"), os,
           S("Values outside the limits were excluded from the baseline tables (and weight from the dose calculation).",
             "Os valores fora dos limites foram excluídos das tabelas basais (e o peso do cálculo da dose).")))
    fig(plot_outliers(res$base, s$limits, L), 10, 3.5,
        S("Plausibility checks of baseline values", "Verificação da plausibilidade dos valores basais"),
        S("Baseline weight-for-age z-score, weight (10 years or older) and haemoglobin, with the plausibility limits (dashed lines).",
          "Z-score peso-para-idade, peso (10 anos ou mais) e hemoglobina basais, com os limites de plausibilidade (linhas tracejadas)."))
  }

  # ---- 3. recurrence classification
  if ("recurrence" %in% sections && geno) {
    h1(S("Classification of recurrences", "Classificação das recorrências"))
    tbl(res$tables$t4b)
    tbl(res$tables$t8, long = TRUE)
    tbl(res$tables$t9)
    if (n_methods > 1)
      fig(plot_method_heatmap(res), 7, max(4, 1.2 + 0.16 * nrow(res$recurrences)),
          S("Classification of each late treatment failure by method", "Classificação de cada falha terapêutica tardia por método"),
          S("Rows: recurrences grouped by study arm. Deterministic methods: R (recrudescence, 1), NI (new infection, 0), IND (indeterminate, grey). Probabilistic methods: posterior probability of recrudescence, P(R).",
            "Linhas: recorrências agrupadas por braço do estudo. Métodos determinísticos: R (recrudescência, 1), NI (nova infecção, 0), IND (indeterminado, cinzento). Métodos probabilísticos: probabilidade a posteriori de recrudescência, P(R)."))
    if (!is.null(res$malrebay$convergence)) {
      cv <- as.data.frame(res$malrebay$convergence)
      for (k in names(cv)) if (is.numeric(cv[[k]])) cv[[k]] <- formatC(cv[[k]], format = "fg", digits = 4)
      nm <- c(Site = S("Group", "Grupo"), Gelman_Rubin_Rhat = "Gelman-Rubin R-hat", Rank_Rhat = "Rank R-hat",
              ESS_Bulk = "ESS (bulk)", ESS_Tail = "ESS (tail)", Effective_Sample_Size = "ESS")
      names(cv) <- ifelse(names(cv) %in% names(nm), nm[names(cv)], names(cv))
      tbl(st(S("MalReBay convergence diagnostics", "Diagnósticos de convergência do MalReBay"), cv,
             S("R-hat close to 1 (below 1.01) and effective sample sizes above 400 indicate that the chains mixed well and that the posterior probabilities are reliable.",
               "R-hat próximo de 1 (abaixo de 1,01) e tamanhos efectivos de amostra acima de 400 indicam que as cadeias se misturaram bem e que as probabilidades a posteriori são fiáveis.")))
      conv_no <- paste0("SM", nsm)
      for (i in seq_along(B)) if (identical(B[[i]]$type, "p")) B[[i]]$text <- sub("<<conv>>", conv_no, B[[i]]$text, fixed = TRUE)
    }
    if (!is.null(res$aster$params)) {
      ap <- aster_params_table(res$aster)
      ap$mean_coi_day0 <- round(ap$mean_coi_day0, 2); ap$background_relatedness <- round(ap$background_relatedness, 3)
      ap$relatedness_estimated <- vapply(ap$relatedness_estimated, yn, "")
      names(ap) <- c(S("Group", "Grupo"), S("Day 0 samples", "Amostras do dia 0"), S("New infections added", "Novas infecções acrescentadas"),
                     "Loci", S("Mean COI (day 0)", "COI média (dia 0)"), S("Background relatedness", "Parentesco de fundo"),
                     S("Relatedness estimated", "Parentesco estimado"))
      wb <- res$aster$binning$widest
      tbl(st(S("ASTER parameters by allele-frequency group", "Parâmetros do ASTER por grupo de frequências alélicas"), ap,
             c(S("COI: complexity of infection. New infections added: recurrences that were clearly new infections, added to the day 0 samples to estimate allele frequencies.",
                 "COI: complexidade da infecção. Novas infecções acrescentadas: recorrências claramente novas infecções, acrescentadas às amostras do dia 0 para estimar as frequências alélicas."),
               if (!is.null(wb)) paste0(S("Widest allele bin by marker (bp): ", "Alelo mais largo por marcador (pb): "),
                                        paste(paste0(wb$marker, " ", wb$width), collapse = "; "), "."))))
    }
  }
  for (i in seq_along(B)) if (identical(B[[i]]$type, "p")) B[[i]]$text <- sub(S(" and convergence in Table <<conv>>.", " e convergência na Tabela <<conv>>."), ".", B[[i]]$text, fixed = TRUE)

  # ---- 3b. marker diversity (cited with the recurrences in the manuscript)
  if ("diversity" %in% sections && !is.null(res$tables$t12)) {
    h1(S("Diversity of the genotyping markers", "Diversidade dos marcadores de genotipagem"))
    tbl(res$tables$t12)
    dv <- marker_diversity(res)
    wh <- if (is.null(dv)) c(6, 6) else .pies_size(dv)
    fig(plot_allele_pies(res), wh[1], wh[2],
        S("Allele frequencies of the genotyping markers in day 0 samples, by site and allelic family", "Frequ\u00eancias al\u00e9licas dos marcadores de genotipagem nas amostras do dia 0, por local e fam\u00edlia al\u00e9lica"),
        S(paste0("Rows: each marker and, for msp1 and msp2, each allelic family; columns: sites and all sites. Slices are alleles, sized by their frequency (estimated as in Table ", num$tables[["t12"]], "). msp1 and msp2: one colour per allelic family, darker for larger fragments, the same allele with the same colour in every pie; other markers: colours by fragment size. n: day 0 samples typed; He: expected heterozygosity corrected for sample size."),
          paste0("Linhas: cada marcador e, para msp1 e msp2, cada fam\u00edlia al\u00e9lica; colunas: locais e todos os locais. As fatias s\u00e3o alelos, com tamanho proporcional \u00e0 sua frequ\u00eancia (estimada como na Tabela ", num$tables[["t12"]], "). msp1 e msp2: uma cor por fam\u00edlia al\u00e9lica, mais escura para fragmentos maiores, o mesmo alelo com a mesma cor em todos os gr\u00e1ficos; outros marcadores: cores por tamanho do fragmento. n: amostras do dia 0 tipadas; He: heterozigosidade esperada corrigida para o tamanho da amostra.")),
        id = "pies")
  }

  # ---- 4. efficacy by method
  if ("efficacy" %in% sections) {
    h1(S("Efficacy by recurrence classification method", "Eficácia por método de classificação das recorrências"))
    tbl(res$tables$t5); tbl(res$tables$t6); tbl(res$tables$t7)
  }
  nar <- S("Number at risk: participants still in follow-up and free of the event at the start of each day shown.",
           "Número em risco: participantes ainda em seguimento e sem o evento no início de cada dia indicado.")
  if ("km" %in% sections) {
    kh <- .km_height(res)
    fig(plot_km(res, "uncorrected"), 9, kh, S("Kaplan-Meier curves without PCR correction (uncorrected)", "Curvas de Kaplan-Meier sem correcção por PCR (não corrigidas)"),
        c(S("Probability of remaining free of treatment failure by site and drug. Dotted lines: 95% CI (log-log); not shown for arms without failures.", "Probabilidade de permanecer sem falha terapêutica por local e fármaco. Linhas ponteadas: IC95% (log-log); n\u00e3o apresentado nos bra\u00e7os sem falhas."), nar),
        id = "km_uncorrected")
    mm <- names(res$methods)
    for (k in seq_along(mm))
      fig(plot_km(res, mm[k]), 9, kh, paste0(S("Kaplan-Meier curves corrected by PCR: ", "Curvas de Kaplan-Meier corrigidas por PCR: "), res$methods[[mm[k]]]$label),
          c(S("Probability of remaining free of recrudescence by site and drug. Dotted lines: 95% CI (log-log); not shown for arms without failures.", "Probabilidade de permanecer sem recrudescência por local e fármaco. Linhas ponteadas: IC95% (log-log); n\u00e3o apresentado nos bra\u00e7os sem falhas."),
            if (mm[k] %in% prob_methods) paste0(S("Recurrences shown as recrudescence when P(R) >= ", "Recorrências apresentadas como recrudescência quando P(R) >= "), s$prob_threshold, ".") else NULL, nar),
          id = "km_corrected", suffix = if (length(mm) > 1) letters[k] else "")
  }
  if ("efficacy" %in% sections && n_methods) {
    fk <- .strip_plot_titles(plot_forest(res, "KM")) + ggplot2::labs(subtitle = "Kaplan-Meier")
    fp <- .strip_plot_titles(plot_forest(res, "PP")) + ggplot2::labs(subtitle = S("Per protocol", "Por protocolo"))
    fig(patchwork::wrap_plots(fk, fp, ncol = 2, guides = "collect") & ggplot2::theme(legend.position = "bottom"), 10, 6,
        S("PCR-corrected efficacy by recurrence classification method", "Eficácia corrigida por PCR por método de classificação das recorrências"),
        S("Kaplan-Meier (left) and per-protocol (right) efficacy with 95% CI, by site and drug. Dashed line: 90%.",
          "Eficácia de Kaplan-Meier (esquerda) e por protocolo (direita) com IC95%, por local e fármaco. Linha tracejada: 90%."), id = "forest")
  }

  # ---- 5. day 7 concentration
  if ("concentration" %in% sections && have_conc) {
    h1(S("Day 7 drug concentration", "Concentração do fármaco no dia 7"))
    for (id in intersect(c("t10a", "t10b", "t10c", "t10d", "t10f", "t10e", "t10g", "t11"), names(res$tables))) tbl(res$tables[[id]])
    cn <- tr(s$conc_name, L)
    thr_txt <- if (!is.na(s$conc_threshold)) paste0(S(" Dashed line: ", " Linha tracejada: "), s$conc_threshold, " ", s$conc_unit, ".") else ""
    fig(plot_concentration(res, "outcome"), 6, 4.5, paste0(S("Day 7 ", "Concentração de "), cn, S(" by outcome", " no dia 7 por desfecho")),
        paste0(S("Boxes: median and IQR; points: participants.", "Caixas: mediana e IIQ; pontos: participantes."), thr_txt))
    fig(plot_concentration(res, "outcome_geno"), 9, 4.5, paste0(S("Day 7 ", "Concentração de "), cn, S(" by genotyped outcome", " no dia 7 por desfecho genotipado")),
        paste0(.fill_adj(S("ACPR, recrudescence and new infection (primary classification), all sites and by site. Boxes: median and IQR; points: participants. Brackets: %LAB% p-values (one-sided for recrudescence; all sites: regression adjusted for site).",
                 "RPCA, recrudescência e nova infecção (classificação principal), todos os locais e por local. Caixas: mediana e IIQ; pontos: participantes. Parênteses: valores de p %LAB% (unilaterais para a recrudescência; todos os locais: regressão ajustada para o local)."), s, L), thr_txt), id = "conc_geno")
    fig(plot_concentration(res, "site"), 6, 4.5, paste0(S("Day 7 ", "Concentração de "), cn, S(" among participants with ACPR, by site", " no dia 7 nos participantes com RPCA, por local")),
        paste0(S("Boxes: median and IQR; points: participants.", "Caixas: mediana e IIQ; pontos: participantes."), thr_txt))
    fig(plot_conc_failure(res), 8, 5, paste0(S("Treatment failure and day 7 ", "Falha terapêutica e concentração de "), cn, S(": crude and adjusted models", " no dia 7: modelos brutos e ajustados")),
        S("Firth's penalised logistic regression; odds ratio (OR) per halving of the concentration with 95% CI, log scale.",
          "Regressão logística penalizada de Firth; odds ratio (OR) por redução para metade da concentração com IC95%, escala logarítmica."))
  }


  # ---- main tables (optional)
  if ("main" %in% sections) {
    h1(S("Participants, baseline characteristics and outcomes", "Participantes, características basais e desfechos"))
    for (id in c("t1", "t2", "t3", "t4")) tbl(res$tables[[id]], id = NULL)
  }

  # cross-references between renumbered report tables (e.g. "Table 4b" in a footnote)
  if (length(tab_map)) for (i in seq_along(B)) if (identical(B[[i]]$type, "table") && length(B[[i]]$tab$footnote)) {
    for (k in names(tab_map)) B[[i]]$tab$footnote <- gsub(paste0("\\b", k, "\\b"), tab_map[[k]], B[[i]]$tab$footnote)
  }
  B
}

# Settings of the analysis, one row per setting (localised)
.supp_settings <- function(res, S) {
  s <- res$settings
  lab <- method_labels(res)
  rows <- list()
  r <- function(a, b) rows[[length(rows) + 1]] <<- c(a, as.character(b))
  r(S("Early failure day (failures before it are not genotyped)", "Dia de falha precoce (falhas anteriores n\u00e3o s\u00e3o genotipadas)"), s$early_day)
  r(S("Indeterminate recurrences in the Kaplan-Meier analysis", "Recorr\u00eancias indeterminadas na an\u00e1lise de Kaplan-Meier"),
    if (identical(s$ind, "censor")) S("censored on the day of recurrence", "censuradas no dia da recorr\u00eancia") else S("excluded", "exclu\u00eddas"))
  r(S("Primary classification method", "M\u00e9todo de classifica\u00e7\u00e3o principal"), if (s$primary_method %in% names(lab)) lab[[s$primary_method]] else s$primary_method)
  if (!is.null(res$geno)) {
    am <- if (is.null(s$allele_matching)) "auto" else s$allele_matching
    r(S("Allele matching in match counting", "Correspond\u00eancia dos alelos na contagem de correspond\u00eancias"),
      switch(am, exact = S("exact (identical sizes)", "exacta (tamanhos id\u00eanticos)"), tolerance = S("within the marker tolerance", "dentro da toler\u00e2ncia do marcador"),
             S("automatic: exact for binned sizes, tolerance for raw sizes", "autom\u00e1tica: exacta para tamanhos agrupados, toler\u00e2ncia para tamanhos brutos")))
    sn <- attr(res$geno, "snapped")
    r(S("Sizes off the allele grid moved to the known allele", "Tamanhos fora da grelha deslocados para o alelo conhecido"),
      if (isTRUE(s$snap_alleles)) paste0(S("yes, within ", "sim, a menos de "), s$snap_window, S(" bp of the ", " pb da grelha de "), s$snap_step,
                                         S(" bp grid (n = ", " pb (n = "), if (is.null(sn)) 0 else nrow(sn), ")") else S("no", "n\u00e3o"))
  }
  r(S("Allele frequencies estimated", "Frequ\u00eancias al\u00e9licas estimadas"),
    switch(s$group, site = S("per site", "por local"), arm = S("per study arm", "por bra\u00e7o"), S("pooled", "agrupadas")))
  if (identical(attr(res$match, "rule"), "percent")) {
    th <- attr(res$match, "thresholds")
    r(S("Match counting, panels with many loci: loose / strict / minimum typed", "Contagem de correspond\u00eancias, pain\u00e9is com muitos loci: ampla / estrita / m\u00ednimo tipado"),
      paste0(th[["loose"]], "% / ", th[["strict"]], "% / ", th[["min_typed"]], "%"))
  }
  if (!is.null(s$amp_allele_col) && !is.null(res$geno) && identical(attr(res$match, "rule"), "percent"))
    r(S("Amplicon sequencing allele column", "Coluna de alelos da sequencia\u00e7\u00e3o de amplic\u00f5es"), s$amp_allele_col)
  r(S("Monte Carlo draws (probabilistic methods)", "Sorteios de Monte Carlo (m\u00e9todos probabil\u00edsticos)"), s$n_draws)
  if (!identical(s$t2_tests, "none")) {
    cmp <- if (is.null(s$t2_compare)) c("sites", "arms") else s$t2_compare
    r(S("Table 2 tests", "Testes da Tabela 2"),
      paste0(paste(c(if ("sites" %in% cmp) S("between sites", "entre locais"),
                     if ("sites_drug" %in% cmp) paste0(S("between sites, ", "entre locais, bra\u00e7os "), if (is.null(s$t2_site_drug)) "AL" else s$t2_site_drug, S(" arms only", " apenas")),
                     if ("arms" %in% cmp) S("between the arms of each site", "entre os bra\u00e7os de cada local")), collapse = S(" and ", " e ")),
             "; ", S("correction for multiple testing: ", "correc\u00e7\u00e3o para testes m\u00faltiplos: "), .adj_method_name(if (is.null(s$p_adjust)) "none" else s$p_adjust, S)))
  }
  if (!is.null(res$malrebay)) r(S("MalReBay: adapt_delta", "MalReBay: adapt_delta"), if (is.null(s$mcmc$adapt_delta)) "\u2013" else s$mcmc$adapt_delta)
  r(S("Probability threshold to show a recurrence as recrudescence", "Limiar de probabilidade para apresentar uma recorr\u00eancia como recrudesc\u00eancia"), s$prob_threshold)
  if (!is.null(res$malrebay)) {
    r(S("MalReBay: chains / iterations / burn-in / seed", "MalReBay: cadeias / itera\u00e7\u00f5es / aquecimento / semente"),
      paste(s$mcmc$n_chains, s$mcmc$iter, s$mcmc$burn_in_frac, s$mcmc$random_seed, sep = " / "))
  } else r("MalReBay", S("not run", "n\u00e3o executado"))
  if (!is.null(res$aster)) {
    r(S("ASTER: density breaks (parasites/\u00b5L)", "ASTER: limites de densidade (parasitas/\u00b5L)"), paste(s$pdet$breaks, collapse = ", "))
    r(S("ASTER: probability of missing an allele", "ASTER: probabilidade de n\u00e3o detectar um alelo"), paste(s$pdet$pmiss, collapse = ", "))
    r(S("ASTER: prior / posterior", "ASTER: prior / posterior"),
      paste0(s$aster_prior, " / ", if (identical(s$aster_posterior, "empirical")) S("empirical Bayes", "Bayes emp\u00edrico") else S("fixed prior", "prior fixo")))
    r(S("ASTER: new infections added to allele frequencies", "ASTER: novas infec\u00e7\u00f5es acrescentadas \u00e0s frequ\u00eancias al\u00e9licas"),
      switch(s$aster_add_new, always = S("always", "sempre"), never = S("never", "nunca"),
             paste0(S("automatic (groups with fewer than ", "autom\u00e1tico (grupos com menos de "), s$aster_min_d0, S(" day 0 samples)", " amostras do dia 0)"))))
    r(S("ASTER: allele frequencies", "ASTER: frequ\u00eancias al\u00e9licas"),
      if (identical(s$aster_freq, "detection")) S("detection-based", "baseadas nas detec\u00e7\u00f5es") else S("maximum likelihood accounting for COI (dcifer)", "m\u00e1xima verosimilhan\u00e7a tendo em conta a COI (dcifer)"))
    r(S("ASTER: complexity of infection", "ASTER: complexidade da infec\u00e7\u00e3o"),
      if (identical(s$aster_coi, "highest")) S("highest allele count across loci", "maior n\u00famero de alelos entre loci") else S("second-highest allele count across loci", "segundo maior n\u00famero de alelos entre loci"))
    r(S("ASTER and diversity: allele bins", "ASTER e diversidade: agrupamento dos alelos"),
      if (identical(s$aster_binning, "chained")) S("chained", "encadeado") else S("pairwise (never wider than the tolerance)", "por pares (nunca mais largo do que a toler\u00e2ncia)"))
  } else r("ASTER", S("not run", "n\u00e3o executado"))
  if (!is.null(res$malrebay)) r(S("MalReBay: allele frequencies and multiplicity of infection", "MalReBay: frequ\u00eancias al\u00e9licas e multiplicidade da infec\u00e7\u00e3o"),
                                S("estimated within the model", "estimadas no modelo"))
  if (!is.null(res$tables$t12)) {
    df <- if (is.null(s$diversity_freq)) "detection" else s$diversity_freq
    r(S("Marker diversity: allele frequencies", "Diversidade dos marcadores: frequ\u00eancias al\u00e9licas"),
      if (df == "mle") paste0(S("maximum likelihood accounting for COI (dcifer); COI: ", "m\u00e1xima verosimilhan\u00e7a tendo em conta a COI (dcifer); COI: "),
                              if (identical(s$diversity_coi, "highest")) S("highest allele count", "maior n\u00famero de alelos") else S("second-highest allele count", "segundo maior n\u00famero de alelos"))
      else S("detection-based (detections of the allele / all allele detections)", "baseadas nas detec\u00e7\u00f5es (detec\u00e7\u00f5es do alelo / todas as detec\u00e7\u00f5es)"))
  }
  l <- s$limits
  r(S("Plausibility: weight-for-age z-score (under 10 years)", "Plausibilidade: z-score peso-para-idade (menos de 10 anos)"), paste0(l$waz_min, S(" to ", " a "), l$waz_max))
  r(S("Plausibility: weight, 10 years or older (kg)", "Plausibilidade: peso, 10 anos ou mais (kg)"), paste0(l$weight_min_over10, S(" to ", " a "), l$weight_max_over10))
  r(S("Plausibility: haemoglobin (g/dL)", "Plausibilidade: hemoglobina (g/dL)"), paste0(l$hb_min, S(" to ", " a "), l$hb_max))
  if (any(grepl("^t10", names(res$tables)))) {
    r(S("Day 7 concentration: arms / analyte / unit", "Concentra\u00e7\u00e3o no dia 7: bra\u00e7os / analito / unidade"),
      paste(paste(s$conc_drug, collapse = ", "), tr(s$conc_name, if (identical(S("en", "pt"), "pt")) "pt" else "en"), s$conc_unit, sep = " / "))
    r(S("Day 7 concentration: threshold / LLOQ", "Concentra\u00e7\u00e3o no dia 7: limiar / LLOQ"),
      paste(ifelse(is.na(s$conc_threshold), "\u2013", s$conc_threshold), ifelse(is.na(s$conc_lloq), "\u2013", s$conc_lloq), sep = " / "))
    r(S("Concentration by genotyped outcome: correction for multiple testing (within each site)", "Concentra\u00e7\u00e3o por desfecho genotipado: correc\u00e7\u00e3o para testes m\u00faltiplos (em cada local)"),
      .adj_method_name(if (is.null(s$conc_outcome_adjust)) "BH" else s$conc_outcome_adjust, S))
    blq <- if (is.null(s$conc_blq)) "auto" else s$conc_blq
    if (blq == "auto") blq <- if (is.na(s$conc_lloq)) "none" else "impute"
    r(S("Day 7 concentration: values below the LLOQ", "Concentra\u00e7\u00e3o no dia 7: valores abaixo do LLOQ"),
      switch(blq, impute = S("set to LLOQ/2", "substitu\u00eddos por LLOQ/2"), exclude = S("excluded", "exclu\u00eddos"),
             upper = S("set to the LLOQ", "substitu\u00eddos pelo LLOQ"), lower = S("set to a near-zero lower bound", "substitu\u00eddos por um limite inferior pr\u00f3ximo de zero"),
             S("as reported (zeros excluded from log-scale models)", "como reportados (zeros exclu\u00eddos dos modelos em escala logar\u00edtmica)")))
    ad <- if (is.null(s$conc_adjust)) c(unc = "full", cor = "single", new = "single") else s$conc_adjust
    lab_ad <- function(x) switch(x, full = S("all covariates", "todas as covari\u00e1veis"), single = S("one covariate at a time", "uma covari\u00e1vel de cada vez"), S("crude only", "s\u00f3 bruto"))
    r(S("Firth models, adjustment: uncorrected / PCR-corrected failure / new infection", "Modelos de Firth, ajuste: falha n\u00e3o corrigida / corrigida por PCR / nova infec\u00e7\u00e3o"),
      paste(lab_ad(ad[["unc"]]), lab_ad(ad[["cor"]]), lab_ad(ad[["new"]]), sep = " / "))
    r(S("Covariates", "Covari\u00e1veis"), if (length(s$conc_covariates)) paste(s$conc_covariates, collapse = ", ") else "\u2013")
  }
  d <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  names(d) <- c(S("Setting", "Par\u00e2metro"), S("Value", "Valor"))
  d
}

.supp_versions <- function(S) {
  v <- classifier_versions()
  d <- data.frame(a = c("R", "TESefficacy", "survival", v$package),
                  b = c(paste(R.version$major, R.version$minor, sep = "."), as.character(utils::packageVersion("TESefficacy")),
                        as.character(utils::packageVersion("survival")),
                        ifelse(v$installed, paste0(v$version, ifelse(is.na(v$commit), "", paste0(" (commit ", substr(v$commit, 1, 7), ")"))),
                               S("not installed", "n\u00e3o instalado"))),
                  stringsAsFactors = FALSE)
  names(d) <- c(S("Software", "Software"), S("Version", "Vers\u00e3o"))
  d
}

# ---- Word ---------------------------------------------------------------------

.supp_docx <- function(blocks, path, pg, arms) {
  doc <- officer::read_docx()
  base_land <- pg$w > pg$h
  dims <- function(land) if (land) list(w = max(pg$w, pg$h), h = min(pg$w, pg$h)) else list(w = min(pg$w, pg$h), h = max(pg$w, pg$h))
  mk_sec <- function(land) {
    d <- dims(land)
    officer::prop_section(page_size = officer::page_size(width = d$w, height = d$h, orient = if (land) "landscape" else "portrait"),
                          page_margins = officer::page_mar(top = pg$mar, bottom = pg$mar, left = pg$mar, right = pg$mar, header = 0.4, footer = 0.4),
                          type = "nextPage")
  }
  fpt <- function(size, bold = FALSE, italic = FALSE) officer::fp_text(font.size = size, bold = bold, italic = italic, font.family = "Arial")
  par <- function(chunks, before = 0, after = 6, align = "left")
    do.call(officer::fpar, c(chunks, list(fp_p = officer::fp_par(padding.top = before, padding.bottom = after, text.align = align, line_spacing = 1))))
  first_h1 <- TRUE; fresh <- TRUE; cur_land <- base_land
  tmp <- tempfile("supp_"); dir.create(tmp); on.exit(unlink(tmp, recursive = TRUE))
  for (b in blocks) {
    want <- if (isTRUE(b$landscape)) TRUE else base_land
    if (want != cur_land) {
      doc <- officer::body_end_block_section(doc, officer::block_section(mk_sec(cur_land)))
      cur_land <- want; fresh <- TRUE
    }
    cw <- dims(cur_land)$w - 2 * pg$mar
    if (b$type == "title") {
      doc <- officer::body_add_fpar(doc, par(list(officer::ftext(b$text, fpt(18, TRUE))), after = 4))
      if (!is.null(b$subtitle)) doc <- officer::body_add_fpar(doc, par(list(officer::ftext(b$subtitle, fpt(13, TRUE))), after = 4))
      doc <- officer::body_add_fpar(doc, par(list(officer::ftext(b$date, fpt(9))), after = 12))
    } else if (b$type == "h1") {
      if (!first_h1 && !fresh) doc <- officer::body_add_break(doc)
      first_h1 <- FALSE
      doc <- officer::body_add_fpar(doc, par(.ftext_ital(b$text, fpt(14, TRUE)), before = 6, after = 8), style = "heading 1")
    } else if (b$type == "h2") {
      doc <- officer::body_add_fpar(doc, par(.ftext_ital(b$text, fpt(11.5, TRUE)), before = 8, after = 4), style = "heading 2")
    } else if (b$type == "p") {
      doc <- officer::body_add_fpar(doc, par(.ftext_ital(b$text, fpt(10)), after = 6, align = "justify"))
    } else if (b$type == "table") {
      ft <- table_flextable_fixed(b$tab, arms, width = cw, size = 9, title = FALSE)
      doc <- officer::body_add_fpar(doc, par(.ftext_ital(b$tab$title, fpt(10, TRUE)), before = 8, after = 3))
      ft <- flextable::set_caption(ft, caption = NULL)
      doc <- flextable::body_add_flextable(doc, ft, align = "left")
      doc <- officer::body_add_par(doc, "")
    } else if (b$type == "figure") {
      f <- file.path(tmp, paste0("fig", length(list.files(tmp)) + 1, ".png"))
      suppressWarnings(save_figure(b$plot, f, b$nat_width, b$nat_height, "png"))
      doc <- officer::body_add_img(doc, f, width = b$width, height = b$height)
      # title and legend: one paragraph, one font size
      doc <- officer::body_add_fpar(doc, par(c(list(officer::ftext(b$label, fpt(9, TRUE))), .ftext_ital(b$caption, fpt(9))), after = 12))
    }
    fresh <- FALSE
  }
  doc <- officer::body_set_default_section(doc, mk_sec(cur_land))
  print(doc, target = path)
}

# ---- PDF (drawn with grid, no LaTeX or office software needed) -----------------

.supp_pdf <- function(blocks, path, pg, arms, lang = "en") {
  cont <- if (identical(lang, "pt")) " (continuação)" else " (continued)"
  page_word <- if (identical(lang, "pt")) "Página" else "Page"
  pw <- .pdf_writer(path, pg$w, pg$h)
  on.exit(pw$close())
  fam <- if (pw$svg) "Arial" else "sans"
  base_land <- pg$w > pg$h
  # current page geometry (landscape pages for wide tables when the writer allows it)
  cur <- list(); set_geom <- function(land) {
    w <- if (land) max(pg$w, pg$h) else min(pg$w, pg$h); h <- if (land) min(pg$w, pg$h) else max(pg$w, pg$h)
    cur <<- list(w = w, h = h, cw = w - 2 * pg$mar, ch = h - 2 * pg$mar, land = land)
  }
  set_geom(base_land)
  page <- 0; y <- 0                 # y: inches used on the current page
  new_page <- function(land = cur$land) {
    if (!pw$svg) land <- base_land
    set_geom(land)
    pw$new_page(cur$w, cur$h); page <<- page + 1; y <<- 0
    grid::grid.text(paste(page_word, page), x = grid::unit(cur$w / 2, "in"), y = grid::unit(pg$mar / 2, "in"),
                    gp = grid::gpar(fontsize = 8, col = "#555555", fontfamily = fam))
  }
  draw_at <- function(grob, h) {
    vp <- grid::viewport(x = grid::unit(pg$mar, "in"), y = grid::unit(cur$h - pg$mar - y, "in"),
                         width = grid::unit(cur$cw, "in"), height = grid::unit(h, "in"), just = c("left", "top"))
    grid::pushViewport(vp); grid::grid.draw(grob); grid::popViewport()
    y <<- y + h
  }
  gp_of <- function(size, bold = FALSE, italic = FALSE)
    grid::gpar(fontsize = size, fontface = if (bold && italic) "bold.italic" else if (bold) "bold" else if (italic) "italic" else "plain", fontfamily = fam)
  sw <- function(x, gp) grid::convertWidth(grid::grobWidth(grid::textGrob(x, gp = gp)), "in", valueOnly = TRUE)
  wrap <- function(text, size, bold = FALSE, width = cur$cw, first_indent = 0) {
    gp <- gp_of(size, bold)
    words <- strsplit(text, " ", fixed = TRUE)[[1]]
    words <- words[nzchar(words)]
    if (!length(words)) return(character())
    ww <- vapply(words, sw, numeric(1), gp = gp); spc <- sw("a a", gp) - sw("aa", gp)
    lines <- character(); cl <- character(); cw <- 0; avail <- width - first_indent
    for (k in seq_along(words)) {
      add <- ww[k] + if (length(cl)) spc else 0
      if (length(cl) && cw + add > avail) {
        lines <- c(lines, paste(cl, collapse = " ")); cl <- words[k]; cw <- ww[k]; avail <- width
      } else { cl <- c(cl, words[k]); cw <- cw + add }
    }
    c(lines, paste(cl, collapse = " "))
  }
  # one line of text, with gene names and n, N, p in italics
  line_grobs <- function(line, x0, size, bold) {
    sp <- .split_ital(line); gl <- grid::gList(); x <- x0
    spc <- sw("a a", gp_of(size, bold)) - sw("aa", gp_of(size, bold))
    for (k in seq_len(nrow(sp))) {
      g <- gp_of(size, bold, sp$ital[k]); t <- sp$txt[k]
      lead <- nchar(t) - nchar(sub("^ +", "", t)); t2 <- sub("^ +", "", t)
      x <- x + lead * spc
      if (nzchar(t2)) gl <- grid::gList(gl, grid::textGrob(t2, x = grid::unit(x, "in"), y = grid::unit(0.5, "npc"), just = "left", gp = g))
      trail <- nchar(t2) - nchar(sub(" +$", "", t2))
      x <- x + sw(sub(" +$", "", t2), g) + trail * spc
    }
    gl
  }
  text_block <- function(text, size, bold = FALSE, before = 0, after = 0.08, label = NULL) {
    lh <- size * 1.3 / 72
    lw <- if (!is.null(label)) sw(label, gp_of(size, TRUE)) else 0
    lines <- wrap(text, size, bold, first_indent = lw)
    if (y > 0) y <<- y + before
    for (i in seq_along(lines)) {
      if (y + lh > cur$ch) new_page(cur$land)
      gl <- grid::gList()
      x0 <- 0
      if (i == 1 && !is.null(label)) {
        gl <- grid::gList(grid::textGrob(label, x = grid::unit(0, "in"), y = grid::unit(0.5, "npc"), just = "left", gp = gp_of(size, TRUE)))
        x0 <- lw
      }
      gl <- grid::gList(gl, line_grobs(lines[i], x0, size, bold))
      draw_at(grid::gTree(children = gl), lh)
    }
    y <<- y + after
  }
  table_grob <- function(tab, layout = NULL) flextable::gen_grob(table_flextable_fixed(tab, arms, width = cur$cw, size = 9, title = TRUE, layout = layout),
                                                                fit = "fixed", just = "left")
  draw_table <- function(tab, land) {
    if (!pw$svg) land <- base_land
    if (land != cur$land) new_page(land)
    tab <- .pdf_safe_tab(tab)
    ft <- table_flextable_fixed(tab, arms, width = cur$cw, size = 9, title = TRUE)
    lay <- attr(ft, "tes_layout")
    gr <- flextable::gen_grob(ft, fit = "fixed", just = "left"); h <- dim(gr)$height
    if (y > 0) y <<- y + 0.1
    if (h <= cur$ch - y) { draw_at(gr, h); y <<- y + 0.15; return(invisible()) }
    if (h <= cur$ch) { new_page(land); draw_at(gr, h); y <<- y + 0.15; return(invisible()) }
    # too long for one page: split the rows, repeating the header. Row heights of
    # the full table tell how many rows fit; each piece is then checked.
    d <- tab$data
    hts <- gr$ftpar$heights
    nh <- flextable::nrow_part(ft, "header"); nfo <- flextable::nrow_part(ft, "footer")
    hb <- hts[(nh + 1):(length(hts) - nfo)]
    hh <- sum(hts[seq_len(nh)]); hf <- sum(utils::tail(hts, nfo))
    grouped <- "group" %in% names(d) && "row" %in% names(d) && !isTRUE(tab$plain)
    gstart <- if (grouped) c(TRUE, d$group[-1] != d$group[-nrow(d)]) else rep(FALSE, nrow(d))
    bi <- seq_len(nrow(d)) + cumsum(gstart)          # body row of each data row
    if (length(hb) < max(bi)) bi <- pmin(bi, length(hb))
    grp_h <- if (any(gstart)) stats::median(hb[bi[gstart] - 1]) else 0
    start <- 1; first <- TRUE
    while (start <= nrow(d)) {
      if (cur$ch - y < 2) new_page(land)
      piece <- function(k) {
        t2 <- tab; t2$data <- d[start:(start + k - 1), , drop = FALSE]
        if (!first) t2$title <- paste0(tab$title, cont)
        if (start + k - 1 < nrow(d)) t2$footnote <- NULL
        t2
      }
      left <- nrow(d) - start + 1
      need <- function(k) hh + (if (grouped && !gstart[start]) grp_h else 0) +
        sum(hb[(bi[start] - (if (grouped && gstart[start]) 1 else 0)):bi[start + k - 1]]) + (if (k == left) hf else 0) + 0.05
      k <- 1
      while (k < left && need(k + 1) <= cur$ch - y) k <- k + 1
      repeat {
        g2 <- table_grob(piece(k), lay)
        if (dim(g2)$height <= cur$ch - y || k == 1) break
        k <- k - 1
      }
      draw_at(g2, dim(g2)$height)
      start <- start + k; first <- FALSE
      if (start <= nrow(d)) new_page(land)
    }
    y <<- y + 0.15
  }
  draw_figure <- function(b) {
    if (cur$land != base_land) new_page(base_land)
    cap_lines <- length(wrap(paste0(b$label, b$caption), 9))
    cap_h <- cap_lines * 9 * 1.3 / 72 + 0.1
    sc <- min(1, (cur$ch - cap_h - 0.1) / b$height, cur$cw / b$width)
    h <- b$height * sc; w <- b$width * sc
    if (y > 0) y <<- y + 0.1
    if (h + cap_h > cur$ch - y) new_page(base_land)
    g <- suppressWarnings(if (inherits(b$plot, "patchwork")) patchwork::patchworkGrob(b$plot) else ggplot2::ggplotGrob(b$plot))
    # figures larger than the space are drawn with fonts and lines reduced in proportion,
    # as when an image is scaled down (the same as the Word version)
    k <- w / b$nat_width
    vp <- grid::viewport(x = grid::unit(pg$mar + (cur$cw - w) / 2, "in"), y = grid::unit(cur$h - pg$mar - y, "in"),
                         width = grid::unit(w, "in"), height = grid::unit(h, "in"), just = c("left", "top"),
                         gp = grid::gpar(cex = k, lex = k))
    grid::pushViewport(vp); grid::grid.draw(g); grid::popViewport()
    y <<- y + h + 0.05
    text_block(b$caption, 9, label = b$label, after = 0.2)
  }
  new_page(base_land)
  first_h1 <- TRUE
  for (b in blocks) {
    want <- if (isTRUE(b$landscape) && pw$svg) TRUE else base_land
    if (b$type %in% c("title", "h1", "h2", "p") && cur$land != want) new_page(want)
    if (b$type == "title") {
      text_block(b$text, 18, TRUE, after = 0.06)
      if (!is.null(b$subtitle)) text_block(b$subtitle, 13, TRUE, after = 0.06)
      text_block(b$date, 9, after = 0.2)
    } else if (b$type == "h1") {
      if (!first_h1 && y > 0) new_page(want)
      first_h1 <- FALSE
      text_block(b$text, 14, TRUE, after = 0.12)
    } else if (b$type == "h2") {
      if (cur$ch - y < 1) new_page(want)
      text_block(b$text, 11.5, TRUE, before = 0.1, after = 0.06)
    } else if (b$type == "p") {
      text_block(b$text, 10, after = 0.1)
    } else if (b$type == "table") {
      draw_table(b$tab, isTRUE(b$landscape))
    } else if (b$type == "figure") {
      draw_figure(b)
    }
  }
  invisible(path)
}
