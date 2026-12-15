# Output language (tables, figures, report). Exact-match dictionary plus
# regular-expression patterns for texts with numbers or labels inside.

.tr_pairs <- c(
  # ---- general / outcomes
  "Summary", "Resumo",
  "Participants", "Participantes",
  "Early parasitological response", "Resposta parasitol\u00f3gica precoce",
  "Outcomes", "Desfechos",
  "Efficacy", "Efic\u00e1cia",
  "Per-protocol analysis", "An\u00e1lise por protocolo",
  "Kaplan-Meier analysis", "An\u00e1lise de Kaplan-Meier",
  "Secondary outcome: clinical failure", "Desfecho secund\u00e1rio: falha cl\u00ednica",
  "Recurrence classification", "Classifica\u00e7\u00e3o das recorr\u00eancias",
  "Annex: Kaplan-Meier curves", "Anexo: curvas de Kaplan-Meier",
  "Annex: plausibility checks", "Anexo: verifica\u00e7\u00f5es de plausibilidade",
  "Annex: settings", "Anexo: par\u00e2metros",
  "ACPR", "RPCA", "ETF", "FTP", "LCF", "FCT", "LPF", "FPT", "LTF", "FTT",
  "N", "N", "Total", "Total", "Site", "Local", "Arm", "Bra\u00e7o", "Drug", "F\u00e1rmaco", "Day", "Dia",
  "Patient", "Paciente", "WHO class", "Classifica\u00e7\u00e3o OMS", "Genotyping", "Genotipagem",
  "paired", "emparelhado", "not genotyped", "n\u00e3o genotipado", "no day 0 sample", "sem amostra do dia 0",
  "no recurrence sample", "sem amostra da recorr\u00eancia", "day 0 negative / failed", "dia 0 negativo / falhado",
  "recurrence negative / failed", "recorr\u00eancia negativa / falhada",
  # ---- table 1
  "Table 1. Participants by site and drug", "Tabela 1. Participantes por local e f\u00e1rmaco",
  "Enrolled", "Inclu\u00eddos",
  "Reached a WHO outcome (ACPR, ETF, LCF, LPF)", "Com desfecho OMS (RPCA, FTP, FCT, FPT)",
  "Lost to follow-up", "Perdidos no seguimento",
  "Withdrawal of consent", "Retirada do consentimento",
  "Protocol violation", "Viola\u00e7\u00e3o do protocolo",
  "Non-falciparum species", "Esp\u00e9cie n\u00e3o falciparum",
  "Enrolment period", "Per\u00edodo de inclus\u00e3o",
  # ---- table 2
  "Table 2. Baseline characteristics by site and drug", "Tabela 2. Caracter\u00edsticas basais por local e f\u00e1rmaco",
  "Mean (min\u2013max)", "M\u00e9dia (m\u00edn\u2013m\u00e1x)", "Median (IQR)", "Mediana (IIQ)",
  "Female, n/N (%)", "Sexo feminino, n/N (%)", "WAZ available, n", "Z-score peso-para-idade dispon\u00edvel, n",
  "Age (years)", "Idade (anos)", "Weight (kg)", "Peso (kg)", "Weight-for-age z-score", "Z-score peso-para-idade",
  "Artemisinin dose (mg/kg/day)", "Dose de artemisinina (mg/kg/dia)",
  "Parasitaemia, geometric mean (parasites/\u00b5L)", "Parasitemia, m\u00e9dia geom\u00e9trica (parasitas/\u00b5L)",
  "Haemoglobin (g/dL)", "Hemoglobina (g/dL)", "Parasitaemia (parasites/\u00b5L)", "Parasitemia (parasitas/\u00b5L)",
  "Artemisinin dose: mg of the artemisinin component per kg per day, estimated from day 0 weight and the protocol weight bands (assumes protocol dosing).",
  "Dose de artemisinina: mg do componente artemisinina por kg por dia, estimada a partir do peso no dia 0 e das faixas de peso do protocolo (pressup\u00f5e a posologia do protocolo).",
  # ---- table 3
  "LFU: lost to follow-up", "LFU: perdidos no seguimento",
  "Negative n/N, % (95% CI, Clopper-Pearson). Denominator: patients with a slide read on that day.",
  "Negativas n/N, % (IC95%, Clopper-Pearson). Denominador: pacientes com l\u00e2mina lida nesse dia.",
  # ---- table 4
  "Table 4. Participant outcomes by site and drug", "Tabela 4. Desfechos dos participantes por local e f\u00e1rmaco",
  "Recrudescences by day", "Recrudesc\u00eancias por dia", "New infections by day", "Novas infec\u00e7\u00f5es por dia",
  "Indeterminate by day", "Indeterminados por dia", "Indeterminate recurrences", "Recorr\u00eancias indeterminadas",
  "Late treatment failures by day (not genotyped)", "Falhas terap\u00eauticas tardias por dia (n\u00e3o genotipadas)",
  "LTF: late treatment failure (LCF + LPF). Breakdown by LCF and LPF in Table 4b.",
  "FTT: falha terap\u00eautica tardia (FCT + FPT). Desagrega\u00e7\u00e3o por FCT e FPT na Tabela 4b.",
  "LTF: late treatment failure (LCF + LPF). No genotyping data: recurrences are not classified. Breakdown by LCF and LPF in Table 4b.",
  "FTT: falha terap\u00eautica tardia (FCT + FPT). Sem dados de genotipagem: as recorr\u00eancias n\u00e3o s\u00e3o classificadas. Desagrega\u00e7\u00e3o por FCT e FPT na Tabela 4b.",
  "Table 4b. Late treatment failures: LCF and LPF", "Tabela 4b. Falhas terap\u00eauticas tardias: FCT e FPT",
  "Recrudescence", "Recrudesc\u00eancia", "New infection", "Nova infec\u00e7\u00e3o", "Indeterminate", "Indeterminado",
  # ---- tables 5-7
  "Table 5. Per-protocol efficacy by site and drug", "Tabela 5. Efic\u00e1cia por protocolo por local e f\u00e1rmaco",
  "Table 6. Kaplan-Meier efficacy by site and drug", "Tabela 6. Efic\u00e1cia de Kaplan-Meier por local e f\u00e1rmaco",
  "Table 7. Secondary outcome: efficacy against clinical failure (ETF and LCF)",
  "Tabela 7. Desfecho secund\u00e1rio: efic\u00e1cia contra a falha cl\u00ednica (FTP e FCT)",
  "Uncorrected", "N\u00e3o corrigida", "Failures", "Falhas terap\u00eauticas", "Efficacy % (95% CI)", "Efic\u00e1cia % (IC95%)",
  "Censored: new infection", "Censurados: nova infec\u00e7\u00e3o", "Censored: LPF", "Censurados: FPT",
  "Censored: indeterminate", "Censurados: indeterminado",
  "Censored: lost to follow-up or excluded", "Censurados: perdidos ou exclu\u00eddos",
  "KM efficacy % (95% CI)", "RPCA KM % (IC95%)",
  "Deterministic methods: Clopper-Pearson (per protocol) and log-log (Kaplan-Meier) 95% CI. When no failures occurred, the Kaplan-Meier lower bound is the exact 95% Clopper-Pearson bound for the number at risk at the end of follow-up.",
  "M\u00e9todos determin\u00edsticos: IC95% de Clopper-Pearson (por protocolo) e log-log (Kaplan-Meier). Sem falhas, o limite inferior de Kaplan-Meier \u00e9 o limite exato de Clopper-Pearson a 95% para o n\u00famero em risco no final do seguimento.",
  "Secondary outcome: only ETF and LCF are failures. LPF patients are excluded from the per-protocol analysis and censored on the day of recurrence in the Kaplan-Meier analysis.",
  "Desfecho secund\u00e1rio: s\u00f3 FTP e FCT s\u00e3o falhas. Os pacientes com FPT s\u00e3o exclu\u00eddos da an\u00e1lise por protocolo e censurados no dia da recorr\u00eancia na an\u00e1lise de Kaplan-Meier.",
  # ---- tables 8-9
  "Table 8. Classification of late treatment failures by method", "Tabela 8. Classifica\u00e7\u00e3o das falhas terap\u00eauticas tardias por m\u00e9todo",
  "Loci matching", "Loci coincidentes",
  "site", "local", "arm", "bra\u00e7o", "dose (mg/kg/day)", "dose (mg/kg/dia)", "age", "idade", "sex", "sexo", "outcome", "desfecho",
  "Collinearity: GVIF^(1/(2 df)), generalised variance inflation factor of each variable in the adjusted model; values above 2.2 (equivalent to VIF > 5) indicate relevant collinearity.",
  "Colinearidade: GVIF^(1/(2 gl)), factor de infla\u00e7\u00e3o da vari\u00e2ncia generalizado de cada vari\u00e1vel no modelo ajustado; valores acima de 2,2 (equivalente a VIF > 5) indicam colinearidade relevante.",
  "Per-locus calls: R, allele shared between day 0 and recurrence; NI, no shared allele; IND, locus not typed in one of the samples.",
  "Resultados por locus: R, alelo partilhado entre o dia 0 e a recorr\u00eancia; NI, sem alelo partilhado; IND, locus n\u00e3o tipado numa das amostras.",
  "P(R): posterior probability of recrudescence.", "P(R): probabilidade posterior de recrudesc\u00eancia.",
  "MalReBay P(R)", "MalReBay P(R)", "ASTER P(R)", "ASTER P(R)",
  "Table 9. Concordance between recurrence classification methods", "Tabela 9. Concord\u00e2ncia entre m\u00e9todos de classifica\u00e7\u00e3o das recorr\u00eancias",
  "Method A", "M\u00e9todo A", "Method B", "M\u00e9todo B", "Compared", "Comparadas", "Agree", "Concordantes",
  "R by A only", "R s\u00f3 por A", "R by B only", "R s\u00f3 por B", "Agreement", "Concord\u00e2ncia",
  # ---- concentration tables
  "Group", "Grupo", "IQR", "IIQ", "Treatment failure", "Falha terap\u00eautica", "Total N", "N total",
  "N failures", "N falhas", "% failure", "% falha", "Variable", "Vari\u00e1vel", "OR", "OR", "95% CI", "IC95%",
  "Crude GMR (95% CI)", "RMG bruta (IC95%)", "p (crude)", "p (bruta)",
  "Adjusted GMR (95% CI)", "RMG ajustada (IC95%)", "p (adjusted)", "p (ajustada)",
  "Site (global test)", "Local (teste global)", "Arm (global test)", "Bra\u00e7o (teste global)",
  "Weight-for-age z-score (per 1 unit)", "Z-score peso-para-idade (por 1 unidade)",
  "Age (per year)", "Idade (por ano)", "Sex: male vs female", "Sexo: masculino vs feminino",
  "Outcome: treatment failure vs ACPR", "Desfecho: falha terap\u00eautica vs RPCA",
  "WAZ is not defined above 10 years: older participants are excluded from the adjusted model; remove WAZ from the covariates (Settings) to include them.",
  "O z-score peso-para-idade n\u00e3o est\u00e1 definido acima dos 10 anos: os participantes mais velhos s\u00e3o exclu\u00eddos do modelo ajustado; retire-o das covari\u00e1veis (Par\u00e2metros) para os incluir.",
  "Dose: artemisinin component from the protocol weight bands; in fixed-dose combinations it is proportional to the partner-drug dose.",
  "Dose: componente artemisinina segundo as faixas de peso do protocolo; nas combina\u00e7\u00f5es de dose fixa \u00e9 proporcional \u00e0 dose do f\u00e1rmaco parceiro.",
  "Concentrations of zero are excluded (set the LLOQ to impute values below it).",
  "As concentra\u00e7\u00f5es iguais a zero s\u00e3o exclu\u00eddas (defina o LIQ para imputar os valores abaixo dele).",
  "Outcome", "Desfecho", "Model", "Modelo", "N (events)", "N (eventos)", "OR per halving (95% CI)", "OR por redu\u00e7\u00e3o para metade (IC95%)",
  "Events per variable", "Eventos por vari\u00e1vel", "Adjusted for", "Ajustado para", "Crude", "Bruto", "Adjusted", "Ajustado",
  "Uncorrected failure (ETF, LCF, LPF)", "Falha n\u00e3o corrigida (FTP, FCT, FPT)",
  "PCR-corrected failure (ETF, recrudescence)", "Falha corrigida por PCR (FTP, recrudesc\u00eancia)",
  "Dose, nutritional status and age influence exposure: adjusting for them estimates the association of concentration with failure independent of these factors, not its total effect.",
  "A dose, o estado nutricional e a idade influenciam a exposi\u00e7\u00e3o: o ajuste estima a associa\u00e7\u00e3o da concentra\u00e7\u00e3o com a falha independentemente destes fatores, n\u00e3o o seu efeito total.",
  "Fewer than 5 events per variable in some adjusted models: interpret with caution.",
  "Menos de 5 eventos por vari\u00e1vel em alguns modelos ajustados: interpretar com cautela.",
  # ---- methods
  "Bayesian (MalReBay)", "Bayesiano (MalReBay)", "ASTER", "ASTER",
  # ---- figures
  "Days of follow-up", "Dias de seguimento", "Probability of ACPR", "Probabilidade de RPCA",
  "Number at risk", "N\u00famero em risco", "Dotted lines: 95% CI (log-log); not shown for arms without failures (see the efficacy table).", "Linhas pontilhadas: IC95% (log-log); n\u00e3o apresentado nos bra\u00e7os sem falhas (ver a tabela de efic\u00e1cia).",
  "Secondary outcome: clinical failure (ETF, LCF)", "Desfecho secund\u00e1rio: falha cl\u00ednica (FTP, FCT)",
  "Efficacy (95% CI)", "Efic\u00e1cia (IC95%)", "Recrudescence classification by method", "Classifica\u00e7\u00e3o de recrudesc\u00eancia por m\u00e9todo",
  "P(recrudescence) (calls: R = 1, NI = 0)", "P(recrudesc\u00eancia) (resultados: R = 1, NI = 0)",
  "Plausibility checks", "Verifica\u00e7\u00f5es de plausibilidade", "Patients", "Pacientes", "Plausible", "Plaus\u00edvel", "Excluded", "Exclu\u00eddo",
  "Weight-for-age z-score (< 10 y)", "Z-score peso-para-idade (< 10 anos)", "Weight >= 10 y (kg)", "Peso >= 10 anos (kg)",
  "Haemoglobin day 0 (g/dL)", "Hemoglobina dia 0 (g/dL)",
  "Dashed lines: limits (Settings). Values far outside the limits are shown at the edge of the axis. Excluded values are set to missing in baseline tables, z-score and dose.",
  "Linhas tracejadas: limites (Par\u00e2metros). Valores muito fora dos limites s\u00e3o mostrados no extremo do eixo. Os valores exclu\u00eddos s\u00e3o tratados como em falta nas tabelas basais, no z-score e na dose.",
  "Odds ratio per halving of concentration (95% CI, log scale)", "OR por redu\u00e7\u00e3o da concentra\u00e7\u00e3o para metade (IC95%, escala log)",
  "Firth's penalised logistic regression.\nAdjusted: site and the covariates selected in Settings.",
  "Regress\u00e3o log\u00edstica penalizada de Firth.\nAjustado: local e as covari\u00e1veis selecionadas nos Par\u00e2metros.",
  "lumefantrine", "lumefantrina", "piperaquine", "piperaquina", "amodiaquine", "amodiaquina",
  "desethylamodiaquine", "desetilamodiaquina", "pyronaridine", "pironaridina", "mefloquine", "mefloquina",
  "Participants with ACPR only.", "Apenas participantes com RPCA.",
  "All participants with a WHO outcome, adjusted for outcome.", "Todos os participantes com desfecho OMS, ajustado para o desfecho.",
  # ---- annex tables
  "variable", "vari\u00e1vel", "lower_limit", "limite_inferior", "upper_limit", "limite_superior", "checked", "verificados",
  "excluded_low", "exclu\u00eddos_abaixo", "excluded_high", "exclu\u00eddos_acima", "observed_range", "intervalo_observado",
  "percentiles_1_99", "percentis_1_99", "setting", "par\u00e2metro", "value", "valor",
  "Weight-for-age z-score (< 10 years)", "Z-score peso-para-idade (< 10 anos)", "Weight, >= 10 years (kg)", "Peso, >= 10 anos (kg)",
  "Haemoglobin, day 0 (g/dL)", "Hemoglobina, dia 0 (g/dL)",
  # ---- revisions for the Angola manuscript (Table 2-4, KM, concentration, diversity)
  "Censored: withdrawn or lost to follow-up", "Censurados: retirados ou perdidos no seguimento",
  "Site", "Local", "Transmission stratum (incidence per 1,000)", "Estrato de transmissão (incidência por 1000)",
  "Transmission stratum", "Estrato de transmissão", "Age eligibility", "Idade de elegibilidade",
  "p, sites", "p, locais", "Low", "Baixa", "Moderate", "Moderada", "High", "Alta",
  "Recurrence sample negative or failed", "Amostra da recorrência negativa ou falhada",
  "Day 0 sample missing, negative or failed", "Amostra do dia 0 em falta, negativa ou falhada",
  "Recurrence not genotyped", "Recorrência não genotipada",
  "Marker needed for the call not typed", "Marcador necessário para a classificação não tipado",
  "Indeterminate recurrences", "Recorrências indeterminadas",
  "Adjusted for site", "Ajustado para o local", "Adjusted for arm", "Ajustado para o braço", "Adjusted for dose", "Ajustado para a dose",
  "Adjusted for WAZ", "Ajustado para o WAZ", "Adjusted for age", "Ajustado para a idade", "Adjusted for sex", "Ajustado para o sexo",
  "Range, one covariate at a time", "Intervalo, uma covariável de cada vez",
  "Adjusted (all covariates)", "Ajustado (todas as covariáveis)", "Adjusted (one covariate)", "Ajustado (uma covariável)",
  "All sites", "Todos os locais", "All sites (adjusted for site)", "Todos os locais (ajustado para o local)",
  "Recrudescence vs ACPR", "Recrudescência vs RPCA", "Recrudescence vs new infection", "Recrudescência vs nova infecção",
  "ACPR vs new infection", "RPCA vs nova infecção",
  "Exposure", "Exposição", "Stratum", "Estrato", "N (positive)", "N (positivos)", "OR (95% CI)", "OR (IC95%)",
  "Dose (per 1 mg/kg/day)", "Dose (por 1 mg/kg/dia)", "Sites with concentrations", "Locais com concentrações",
  "Adjusted for baseline parasitaemia (log10)", "Ajustado para a parasitemia basal (log10)",
  "Adjusted for site and baseline parasitaemia", "Ajustado para o local e a parasitemia basal",
  "Marker", "Marcador", "Samples, n", "Amostras, n", "Alleles, n", "Alelos, n", "Most common allele (bp)", "Alelo mais frequente (pb)",
  "Frequency of the most common allele", "Frequência do alelo mais frequente",
  "Allele frequencies of the genotyping markers in day 0 samples", "Frequências alélicas dos marcadores de genotipagem nas amostras do dia 0",
  "Classification of each recurrence by method", "Classificação de cada recorrência por método",
  "P(recrudescence)", "P(recrudescência)",
  "Table 12. Diversity of the genotyping markers in day 0 samples, by site and allelic family", "Tabela 12. Diversidade dos marcadores de genotipagem nas amostras do dia 0, por local e fam\u00edlia al\u00e9lica",
  "p-values: between sites (all arms of a site together) and between the arms of each site; Kruskal-Wallis (more than two groups) or Wilcoxon rank-sum (two groups) tests for continuous variables, Fisher's exact test for sex.",
  "Valores de p: entre locais (todos os bra\u00e7os de um local juntos) e entre os bra\u00e7os de cada local; testes de Kruskal-Wallis (mais de dois grupos) ou de Wilcoxon (dois grupos) para as vari\u00e1veis cont\u00ednuas, teste exacto de Fisher para o sexo.",
  "p-values: between sites (all arms of a site together); Kruskal-Wallis (more than two groups) or Wilcoxon rank-sum (two groups) tests for continuous variables, Fisher's exact test for sex.",
  "Valores de p: entre locais (todos os bra\u00e7os de um local juntos); testes de Kruskal-Wallis (mais de dois grupos) ou de Wilcoxon (dois grupos) para as vari\u00e1veis cont\u00ednuas, teste exacto de Fisher para o sexo.",
  "p-values: between the arms of each site; Kruskal-Wallis (more than two groups) or Wilcoxon rank-sum (two groups) tests for continuous variables, Fisher's exact test for sex.",
  "Valores de p: entre os bra\u00e7os de cada local; testes de Kruskal-Wallis (mais de dois grupos) ou de Wilcoxon (dois grupos) para as vari\u00e1veis cont\u00ednuas, teste exacto de Fisher para o sexo.",
  "p-values are not adjusted for multiple testing.", "Valores de p n\u00e3o ajustados para testes m\u00faltiplos.",
  "By site: Wilcoxon rank-sum tests, one-sided for the comparisons with recrudescence (lower concentration in recrudescence) and two-sided for ACPR vs new infection.",
  "Por local: testes de Wilcoxon, unilaterais para as compara\u00e7\u00f5es com a recrudesc\u00eancia (concentra\u00e7\u00e3o mais baixa na recrudesc\u00eancia) e bilaterais para RPCA vs nova infec\u00e7\u00e3o.",
  "Family", "Fam\u00edlia", "All families", "Todas as fam\u00edlias", "Allele detections, N", "Detec\u00e7\u00f5es de alelos, N",
  "Negative slides n/N, % (95% CI). CI: confidence interval (Clopper-Pearson). Denominator: participants with a slide read on that day.",
  "Lâminas negativas n/N, % (IC95%). IC: intervalo de confiança (Clopper-Pearson). Denominador: participantes com lâmina lida nesse dia.",
  "Concentrations are as reported by the laboratory; concentrations of zero are excluded from log-scale models.",
  "Concentrações como reportadas pelo laboratório; as concentrações iguais a zero são excluídas dos modelos em escala logarítmica.",
  "Values below the limit of quantification were excluded.", "Os valores abaixo do limite de quantificação foram excluídos.",
  "By site: Wilcoxon rank-sum tests, one-sided for the comparisons with recrudescence (lower concentration in recrudescence) and two-sided for ACPR vs new infection; p-values adjusted with the Benjamini-Hochberg method within each site.",
  "Por local: testes de Wilcoxon, unilaterais para as comparações com a recrudescência (concentração mais baixa na recrudescência) e bilaterais para RPCA vs nova infecção; valores de p ajustados pelo método de Benjamini-Hochberg em cada local.",
  "Profile penalised-likelihood 95% CI and likelihood-ratio p-values.", "IC95% por verosimilhança penalizada de perfil e valores de p da razão de verosimilhanças.",
  "p-values: between sites (all arms of a site together) and between the arms of each site; Kruskal-Wallis (more than two groups) or Wilcoxon rank-sum (two groups) tests for continuous variables, Fisher's exact test for sex.",
  "Valores de p: entre locais (todos os braços de um local juntos) e entre os braços de cada local; testes de Kruskal-Wallis (mais de dois grupos) ou de Wilcoxon (dois grupos) para as variáveis contínuas, teste exacto de Fisher para o sexo."
)
.tr_dict <- local({
  m <- matrix(.tr_pairs, ncol = 2, byrow = TRUE)
  list(en = m[, 1], pt = m[, 2])
})

# (pattern, replacement) pairs applied in order when there is no exact match
.tr_patterns <- c(
  "^Day ([0-9]+)$", "Dia \\1",
  "^Before day ([0-9]+) \\(not genotyped\\)$", "Antes do dia \\1 (n\u00e3o genotipadas)",
  "^PCR-corrected: (.*)$", "Corrigida por PCR: \\1",
  "^Per protocol: (.*)$", "Por protocolo: \\1",
  "^Kaplan-Meier: probability of ACPR \\((.*)\\)$", "Kaplan-Meier: probabilidade de RPCA (\\1)",
  "^Kaplan-Meier: (.*)$", "Kaplan-Meier: \\1",
  "^WHO ([0-9]+/[0-9]+) match counting \\(loose rule\\)$", "OMS \\1 (contagem de correspond\u00eancias, regra ampla)",
  "^WHO ([0-9]+/[0-9]+) match counting \\(strict rule\\)$", "OMS \\1 (contagem de correspond\u00eancias, regra estrita)",
  "^WHO ([0-9]+/[0-9]+) match counting$", "OMS \\1 (contagem de correspond\u00eancias)",
  "^Adjusted model: (.*)\\.$", "Modelo ajustado: \\1.",
  "^Table 3\\. Proportion of negative slides on day ([0-9]+)$", "Tabela 3. Propor\u00e7\u00e3o de l\u00e2minas negativas no dia \\1",
  "^Table 3\\. Proportion of negative slides on days (.*) and ([0-9]+)$", "Tabela 3. Propor\u00e7\u00e3o de l\u00e2minas negativas nos dias \\1 e \\2",
  "^Withdrawn or lost to follow-up \\((.*)\\)$", "Retirados do estudo ou perdidos no seguimento (\\1)",
  "^Withdrawn \\((.*)\\)$", "Retirados do estudo (\\1)",
  "^\u2003(Lost to follow-up|Withdrawal of consent|Protocol violation|Non-falciparum species)$", "\u2003\\1",
  "^Possible collinearity: (.*)\\.$", "Poss\u00edvel colinearidade: \\1.",
  "^Match counting \\((.*) of loci\\)$", "Contagem de correspond\u00eancias (\\1 dos loci)",
  "^Loci typed in both samples that share an allele: matching / typed\\.$", "Loci tipados nas duas amostras que partilham um alelo: coincidentes / tipados.",
  "^Recurrences classified with: (.*)\\.$", "Recorr\u00eancias classificadas com: \\1.",
  "^Recurrences classified with: (.*) \\(posterior probability >= (.*) shown as recrudescence\\)\\.$",
  "Recorr\u00eancias classificadas com: \\1 (probabilidade posterior >= \\2 apresentada como recrudesc\u00eancia).",
  "^Percentages of all late treatment failures in the arm\\. Recurrences classified with: (.*)\\.$",
  "Percentagens de todas as falhas terap\u00eauticas tardias do bra\u00e7o. Recorr\u00eancias classificadas com: \\1.",
  "^WAZ: WHO Child Growth Standards \\(< 5 years\\) and WHO 2007 reference \\(5\u201310 years\\); not available above 10 years\\. Weight values with WAZ < (.*) or > (.*), or outside (.*) kg above 10 years, were considered implausible and excluded \\(n = ([0-9]+)\\)\\.$",
  "Z-score peso-para-idade: padr\u00f5es de crescimento infantil da OMS (< 5 anos) e refer\u00eancia OMS 2007 (5\u201310 anos); n\u00e3o dispon\u00edvel acima dos 10 anos. Os pesos com z-score < \\1 ou > \\2, ou fora de \\3 kg acima dos 10 anos, foram considerados implaus\u00edveis e exclu\u00eddos (n = \\4).",
  "^Haemoglobin values outside (.*) g/dL were excluded \\(n = ([0-9]+)\\)\\.$", "Os valores de hemoglobina fora de \\1 g/dL foram exclu\u00eddos (n = \\2).",
  "^Failures before day ([0-9]+) are counted as failures without PCR correction\\. New infections are excluded from the per-protocol analysis and censored on the day of recurrence in the Kaplan-Meier analysis; indeterminate recurrences are excluded from the per-protocol analysis and excluded from the Kaplan-Meier analysis\\.$",
  "As falhas antes do dia \\1 contam como falhas sem corre\u00e7\u00e3o por PCR. As novas infec\u00e7\u00f5es s\u00e3o exclu\u00eddas da an\u00e1lise por protocolo e censuradas no dia da recorr\u00eancia na an\u00e1lise de Kaplan-Meier; as recorr\u00eancias indeterminadas s\u00e3o exclu\u00eddas da an\u00e1lise por protocolo e da an\u00e1lise de Kaplan-Meier.",
  "^Failures before day ([0-9]+) are counted as failures without PCR correction\\. New infections are excluded from the per-protocol analysis and censored on the day of recurrence in the Kaplan-Meier analysis; indeterminate recurrences are excluded from the per-protocol analysis and censored on the day of recurrence in the Kaplan-Meier analysis\\.$",
  "As falhas antes do dia \\1 contam como falhas sem corre\u00e7\u00e3o por PCR. As novas infec\u00e7\u00f5es s\u00e3o exclu\u00eddas da an\u00e1lise por protocolo e censuradas no dia da recorr\u00eancia na an\u00e1lise de Kaplan-Meier; as recorr\u00eancias indeterminadas s\u00e3o exclu\u00eddas da an\u00e1lise por protocolo e censuradas no dia da recorr\u00eancia na an\u00e1lise de Kaplan-Meier.",
  "^Probabilistic methods \\(MalReBay, ASTER\\): expected values over ([0-9]+) draws of the recurrence classification; 95% intervals combine classification and sampling uncertainty \\(Jeffreys beta for the sampling component, so they can be slightly narrower than Clopper-Pearson; non-integer N and failures are expected values\\)\\.$",
  "M\u00e9todos probabil\u00edsticos (MalReBay, ASTER): valores esperados em \\1 simula\u00e7\u00f5es da classifica\u00e7\u00e3o das recorr\u00eancias; os intervalos de 95% combinam a incerteza da classifica\u00e7\u00e3o e da amostragem (beta de Jeffreys para a componente de amostragem, pelo que podem ser ligeiramente mais estreitos que Clopper-Pearson; N e falhas n\u00e3o inteiros s\u00e3o valores esperados).",
  "^Recurrences classified by both methods \\(indeterminate excluded\\)\\. Probabilistic methods dichotomised at P\\(R\\) >= (.*)\\.$",
  "Recorr\u00eancias classificadas pelos dois m\u00e9todos (indeterminadas exclu\u00eddas). M\u00e9todos probabil\u00edsticos dicotomizados em P(R) >= \\1.",
  "^Table 10a\\. Day 7 (.*) by outcome \\((.*)\\)$", "Tabela 10a. Concentra\u00e7\u00e3o de \\1 no dia 7 por desfecho (\\2)",
  "^Table 10b\\. Treatment failure by (.*) threshold \\((.*)\\)$", "Tabela 10b. Falha terap\u00eautica segundo o limiar de concentra\u00e7\u00e3o de \\1 (\\2)",
  "^Table 10c\\. Logistic regression: (.*) and uncorrected treatment failure$", "Tabela 10c. Regress\u00e3o log\u00edstica: \\1 e falha terap\u00eautica n\u00e3o corrigida",
  "^Table 10d\\. Day 7 (.*) among participants with ACPR, by site$", "Tabela 10d. Concentra\u00e7\u00e3o de \\1 no dia 7 nos participantes com RPCA, por local",
  "^Table 10e\\. Determinants of day 7 (.*): multivariable regression$", "Tabela 10e. Determinantes da concentra\u00e7\u00e3o de \\1 no dia 7: regress\u00e3o multivari\u00e1vel",
  "^Table 10f\\. Treatment failure and day 7 (.*): crude and adjusted models$", "Tabela 10f. Falha terap\u00eautica e concentra\u00e7\u00e3o de \\1 no dia 7: modelos brutos e ajustados",
  "^Wilcoxon test: p = (.*)$", "Teste de Wilcoxon: p = \\1",
  "^Fisher exact test: p = (.*)$", "Teste exato de Fisher: p = \\1",
  "^Kruskal-Wallis: p = (.*)$", "Kruskal-Wallis: p = \\1",
  "^Median \\((.*)\\)$", "Mediana (\\1)",
  "^Day 7 (.*), log \\((.*)\\)$", "Concentra\u00e7\u00e3o de \\1 no dia 7, log (\\2)",
  "^Dose of (.*) \\(per 1 mg/kg/day\\)$", "Dose de \\1 (por 1 mg/kg/dia)",
  "^  (.*) vs (.*)$", "  \\1 vs \\2",
  "^Model fitted on n = ([0-9]+) participants(.*)\\. 95% CI by profile likelihood\\.$", "Modelo ajustado em n = \\1 participantes\\2. IC95% por verosimilhan\u00e7a de perfil.",
  "^Linear regression of log day 7 (.*); coefficients exponentiated as geometric mean ratios \\(GMR\\)\\.$", "Regress\u00e3o linear do log da concentra\u00e7\u00e3o de \\1 no dia 7; coeficientes exponenciados como raz\u00f5es de m\u00e9dias geom\u00e9tricas (RMG). \\2",
  "^Firth's penalised logistic regression; odds ratio per halving of the day 7 (.*) concentration \\(OR > 1: lower exposure, higher odds of the outcome\\); profile penalised-likelihood 95% CI and likelihood-ratio p-values\\. Each outcome is compared with ACPR; crude and adjusted models use the same participants\\.$",
  "Regress\u00e3o log\u00edstica penalizada de Firth; OR por redu\u00e7\u00e3o para metade da concentra\u00e7\u00e3o de \\1 no dia 7 (OR > 1: menor exposi\u00e7\u00e3o, maior chance do desfecho); IC95% por verosimilhan\u00e7a penalizada de perfil e valores p por raz\u00e3o de verosimilhan\u00e7as. Cada desfecho \u00e9 comparado com RPCA; os modelos brutos e ajustados usam os mesmos participantes.",
  "^PCR-corrected failure and new infection classified with (.*); indeterminate recurrences are excluded\\.$", "Falha corrigida por PCR e nova infec\u00e7\u00e3o classificadas com \\1; as recorr\u00eancias indeterminadas s\u00e3o exclu\u00eddas.",
  "^Efficacy by classification method \\(Kaplan-Meier\\)$", "Efic\u00e1cia por m\u00e9todo de classifica\u00e7\u00e3o (Kaplan-Meier)",
  "^Efficacy by classification method \\(per protocol\\)$", "Efic\u00e1cia por m\u00e9todo de classifica\u00e7\u00e3o (por protocolo)",
  "^Dashed line: ([0-9.]+)% threshold\\.$", "Linha tracejada: limiar de \\1%.",
  "^Day 7 (.*) by outcome$", "Concentra\u00e7\u00e3o de \\1 no dia 7 por desfecho",
  "^Day 7 (.*) by genotyped outcome$", "Concentra\u00e7\u00e3o de \\1 no dia 7 por desfecho genotipado",
  "^Day 7 (.*) among ACPR, by site$", "Concentra\u00e7\u00e3o de \\1 no dia 7 nos casos RPCA, por local",
  "^Arms: (.*)\\.(.*)$", "Bra\u00e7os: \\1.\\2",
  "^Treatment failure and day 7 (.*)$", "Falha terap\u00eautica e concentra\u00e7\u00e3o de \\1 no dia 7",
  "^Crude: one variable at a time; adjusted: all variables in the table\\. Both fitted on the same ([0-9]+) participants with complete data \\(([0-9]+) excluded for missing covariates\\)\\.$",
  "Bruto: uma vari\u00e1vel de cada vez; ajustado: todas as vari\u00e1veis da tabela. Ambos ajustados nos mesmos \\1 participantes com dados completos (\\2 exclu\u00eddos por covari\u00e1veis em falta).",
  "^Crude: one variable at a time; adjusted: all variables in the table\\. Both fitted on the same ([0-9]+) participants with complete data\\.$",
  "Bruto: uma vari\u00e1vel de cada vez; ajustado: todas as vari\u00e1veis da tabela. Ambos ajustados nos mesmos \\1 participantes com dados completos.",
  "^Not included \\(no data or no variation\\): (.*)\\.$", "N\u00e3o inclu\u00eddas (sem dados ou sem varia\u00e7\u00e3o): \\1.",
  "^p-values adjusted for multiple testing with the (.*) method across the ([0-9]+ )?tests of this table\\.$", "Valores de p ajustados para testes múltiplos pelo método de \\1 entre os \\2testes desta tabela.",
  "^p-values adjusted for multiple testing with the (.*) method across the tests of each site\\.$", "Valores de p ajustados para testes múltiplos pelo método de \\1 entre os testes de cada local.",
  "^p, arms: (.*)$", "p, braços: \\1",
  "^p, sites: (.*)$", "p, locais: \\1",
  "^Table 10g\\. Day 7 (.*) by genotyped outcome$", "Tabela 10g. Concentração de \\1 no dia 7 por desfecho genotipado",
  "^Table 11\\. Day ([0-9]+) slide positivity, dose and day 7 (.*) \\((.*)\\)$", "Tabela 11. Positividade da lâmina no dia \\1, dose e concentração de \\2 no dia 7 (\\3)",
  "^Day 7 (.*) \\(per halving\\)$", "Concentração de \\1 no dia 7 (por redução para metade)",
  "^Day 7 (.*) by genotyped outcome$", "Concentração de \\1 no dia 7 por desfecho genotipado",
  "^n = ([0-9]+); ([0-9]+) alleles$", "n = \\1; \\2 alelos",
  "^Values below the limit of quantification \\(LLOQ (.*)\\), flagged by the laboratory or zero, were set to LLOQ/2 \\((.*)\\); values already at LLOQ/2 were not imputed again\\.$",
  "Os valores abaixo do limite de quantificação (LLOQ \\1), assinalados pelo laboratório ou iguais a zero, foram substituídos por LLOQ/2 (\\2); os valores já iguais a LLOQ/2 não foram imputados de novo.",
  "^Of ([0-9]+) participants with a day 7 concentration and a WHO outcome, ([0-9]+) had a concentration of zero \\(excluded from log-scale models\\)(.*)$",
  "Dos \\1 participantes com concentração no dia 7 e desfecho OMS, \\2 tinham concentração igual a zero (excluídos dos modelos em escala logarítmica)\\3"
)

.tr_recursive <- c("^\u2003(Lost to follow-up|Withdrawal of consent|Protocol violation|Non-falciparum species)$", "^PCR-corrected: (.*)$", "^Per protocol: (.*)$", "^Kaplan-Meier: (.*)$",
                   "^Recurrences classified with: (.*)\\.$",
                   "^Recurrences classified with: (.*) \\(posterior probability >= (.*) shown as recrudescence\\)\\.$",
                   "^Percentages of all late treatment failures in the arm\\. Recurrences classified with: (.*)\\.$",
                   "^PCR-corrected failure and new infection classified with (.*); indeterminate recurrences are excluded\\.$",
                   "^Kaplan-Meier: probability of ACPR \\((.*)\\)$")

#' Translate output texts
#' @param x character vector (English); @param lang "en" or "pt"
#' @export
tr <- function(x, lang = "en") {
  if (is.null(lang) || lang == "en" || !length(x)) return(x)
  out <- x
  i <- match(x, .tr_dict$en)
  out[!is.na(i)] <- .tr_dict$pt[i[!is.na(i)]]
  todo <- which(is.na(i) & !is.na(x))
  if (length(todo)) {
    pat <- matrix(.tr_patterns, ncol = 2, byrow = TRUE)
    for (k in todo) {
      for (r in seq_len(nrow(pat))) if (grepl(pat[r, 1], x[k])) {
        out[k] <- sub(pat[r, 1], pat[r, 2], x[k])
        # labels inside composite texts (e.g. "PCR-corrected: <method>") are translated too
        if (grepl("\\\\1", pat[r, 2], fixed = FALSE) && pat[r, 1] %in% .tr_recursive) {
          cap <- sub(pat[r, 1], "\\1", x[k])
          out[k] <- sub(cap, tr(cap, lang), out[k], fixed = TRUE)
        }
        break
      }
    }
  }
  out
}

# Translate a report table
.tr_table <- function(tab, lang) {
  if (is.null(lang) || lang == "en") return(tab)
  tab$title <- tr(tab$title, lang)
  tab$footnote <- tr(tab$footnote, lang)
  d <- tab$data
  # sentences that contain translated pieces (e.g. ranges with method names)
  for (cc in intersect(c("group", "row"), names(d))) d[[cc]] <- tr(d[[cc]], lang)
  if (isTRUE(tab$plain)) {
    for (cc in names(d)) if (is.character(d[[cc]])) d[[cc]] <- tr(d[[cc]], lang)
    names(d) <- tr(names(d), lang)
  }
  tab$data <- d
  tab
}

# Translate the labels of a ggplot or patchwork object
.tr_plot <- function(p, lang) {
  if (is.null(p) || is.null(lang) || lang == "en") return(p)
  trl <- function(g) { if (inherits(g, "ggplot")) g$labels <- lapply(g$labels, function(z) if (is.character(z)) tr(z, lang) else z); g }
  p <- trl(p)
  if (inherits(p, "patchwork")) {
    p$patches$plots <- lapply(p$patches$plots, function(q) .tr_plot(q, lang))
    a <- p$patches$annotation
    for (k in c("title", "subtitle", "caption")) if (is.character(a[[k]])) a[[k]] <- tr(a[[k]], lang)
    p$patches$annotation <- a
  }
  p
}
