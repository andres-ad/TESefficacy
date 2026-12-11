# Interface language of the app (English, Portuguese, French). Static labels
# carry a data-i18n key and are relabelled in the browser when the language
# changes, so loaded data and results are kept. Texts produced by the server
# use .ui() with the current language.

.ui_rows <- list(
  # navigation and data tab
  c("nav_data", "1. Data", "1. Dados", "1. Donn\u00e9es"),
  c("nav_settings", "2. Settings", "2. Par\u00e2metros", "2. Param\u00e8tres"),
  c("nav_rec", "3. Recurrences", "3. Recorr\u00eancias", "3. R\u00e9currences"),
  c("nav_results", "4. Results", "4. Resultados", "4. R\u00e9sultats"),
  c("nav_download", "5. Download", "5. Descarregar", "5. T\u00e9l\u00e9charger"),
  c("templates", "Templates", "Modelos", "Mod\u00e8les"),
  c("tpl_clin", "Clinical data", "Dados cl\u00ednicos", "Donn\u00e9es cliniques"),
  c("tpl_geno", "Genotypes (CE)", "Gen\u00f3tipos (EC)", "G\u00e9notypes (EC)"),
  c("tpl_conc", "Day 7 drug concentration", "Concentra\u00e7\u00e3o do f\u00e1rmaco no dia 7", "Concentration du m\u00e9dicament au jour 7"),
  c("tpl_samples", "Sample sheet (amplicon sequencing)", "Folha de amostras (sequencia\u00e7\u00e3o de amplic\u00f5es)", "Feuille d'\u00e9chantillons (s\u00e9quen\u00e7age d'amplicons)"),
  c("f_samples", "Sample sheet for allele_data files (sample_name, id, day)", "Folha de amostras para ficheiros allele_data (sample_name, id, day)",
    "Feuille d'\u00e9chantillons pour les fichiers allele_data (sample_name, id, day)"),
  c("amp_col", "Allele column of allele_data files", "Coluna de alelos dos ficheiros allele_data", "Colonne d'all\u00e8les des fichiers allele_data"),
  c("amp_need_sheet", "The genotype file is an amplicon sequencing allele file: upload the sample sheet (sample_name, id, day) as well.",
    "O ficheiro de gen\u00f3tipos \u00e9 um ficheiro de alelos de sequencia\u00e7\u00e3o de amplic\u00f5es: carregue tamb\u00e9m a folha de amostras (sample_name, id, day).",
    "Le fichier de g\u00e9notypes est un fichier d'all\u00e8les de s\u00e9quen\u00e7age d'amplicons : importez aussi la feuille d'\u00e9chantillons (sample_name, id, day)."),
  c("many_loci", "Match counting for panels with more than 6 loci (e.g. amplicon sequencing)", "Contagem de correspond\u00eancias para pain\u00e9is com mais de 6 loci (por exemplo amplic\u00f5es)",
    "Comptage des correspondances pour les panels de plus de 6 loci (par exemple amplicons)"),
  c("strict_pct", "Strict rule: % of loci matching", "Regra estrita: % de loci coincidentes", "R\u00e8gle stricte : % de loci concordants"),
  c("loose_pct", "Loose rule: % of loci matching", "Regra ampla: % de loci coincidentes", "R\u00e8gle large : % de loci concordants"),
  c("min_typed_pct", "Minimum % of loci typed in both samples", "M\u00ednimo de % de loci tipados nas duas amostras", "Minimum de % de loci typ\u00e9s dans les deux \u00e9chantillons"),
  c("img_width", "PNG/PDF width", "Largura PNG/PDF", "Largeur PNG/PDF"),
  c("img_portrait", "Portrait page (6.5 in)", "P\u00e1gina vertical (6,5 pol.)", "Page portrait (6,5 po)"),
  c("img_landscape", "Landscape page (9 in)", "P\u00e1gina horizontal (9 pol.)", "Page paysage (9 po)"),
  c("tpl_drugs", "Drugs and dosing bands", "F\u00e1rmacos e faixas de dosagem", "M\u00e9dicaments et tranches de dose"),
  c("tpl_help", "Each template has a Data sheet with example rows, a Dictionary and Instructions.",
    "Cada modelo tem uma folha de dados com linhas de exemplo, um dicion\u00e1rio e instru\u00e7\u00f5es.",
    "Chaque mod\u00e8le contient une feuille de donn\u00e9es avec des lignes d'exemple, un dictionnaire et des instructions."),
  c("upload", "Upload", "Carregar ficheiros", "Importer des fichiers"),
  c("upload_help", "Files in the template format, with English, Portuguese or French column names (detected automatically). Excel or CSV.",
    "Ficheiros no formato dos modelos, com nomes de colunas em ingl\u00eas, portugu\u00eas ou franc\u00eas (detectados automaticamente). Excel ou CSV.",
    "Fichiers au format des mod\u00e8les, avec des noms de colonnes en anglais, portugais ou fran\u00e7ais (d\u00e9tect\u00e9s automatiquement). Excel ou CSV."),
  c("f_clin", "Clinical data (required)", "Dados cl\u00ednicos (obrigat\u00f3rio)", "Donn\u00e9es cliniques (obligatoire)"),
  c("f_geno", "Genotypes (optional): template, wide file or allele_data.txt", "Gen\u00f3tipos (opcional): modelo, ficheiro largo ou allele_data.txt",
    "G\u00e9notypes (facultatif) : mod\u00e8le, fichier large ou allele_data.txt"),
  c("f_conc", "Day 7 drug concentration (optional)", "Concentra\u00e7\u00e3o do f\u00e1rmaco no dia 7 (opcional)", "Concentration du m\u00e9dicament au jour 7 (facultatif)"),
  c("f_drugs", "Drug table and dosing bands (optional; default: AL, ASAQ, DHAP, ASPY)",
    "Tabela de f\u00e1rmacos e faixas de dosagem (opcional; por defeito: AL, ASAQ, DHAP, ASPY)",
    "Table des m\u00e9dicaments et tranches de dose (facultatif ; par d\u00e9faut : AL, ASAQ, DHAP, ASPY)"),
  c("browse", "Browse...", "Procurar...", "Parcourir..."),
  c("no_file", "No file selected", "Nenhum ficheiro selecionado", "Aucun fichier s\u00e9lectionn\u00e9"),
  c("load", "Load and check data", "Carregar e verificar dados", "Charger et v\u00e9rifier les donn\u00e9es"),
  c("load_example", "Load simulated example", "Carregar exemplo simulado", "Charger l'exemple simul\u00e9"),
  c("summary", "Summary", "Resumo", "R\u00e9sum\u00e9"),
  c("definitions", "Definitions", "Defini\u00e7\u00f5es", "D\u00e9finitions"),
  c("data_checks", "Data checks", "Verifica\u00e7\u00e3o dos dados", "Contr\u00f4le des donn\u00e9es"),
  # settings
  c("efficacy", "Efficacy", "Efic\u00e1cia", "Efficacit\u00e9"),
  c("output_lang", "Language of tables, figures and report", "L\u00edngua das tabelas, figuras e relat\u00f3rio", "Langue des tableaux, figures et rapport"),
  c("output_lang_help", "Outputs are available in English and Portuguese.", "Os resultados est\u00e3o dispon\u00edveis em ingl\u00eas e portugu\u00eas.",
    "Les r\u00e9sultats sont disponibles en anglais et en portugais."),
  c("early_day", "Late failures before this day are failures without genotyping", "Falhas tardias antes deste dia s\u00e3o falhas sem genotipagem",
    "Les \u00e9checs tardifs avant ce jour sont des \u00e9checs sans g\u00e9notypage"),
  c("ind", "Indeterminate recurrences in Kaplan-Meier", "Recorr\u00eancias indeterminadas no Kaplan-Meier", "R\u00e9currences ind\u00e9termin\u00e9es dans le Kaplan-Meier"),
  c("ind_excl", "Exclude (WHO)", "Excluir (OMS)", "Exclure (OMS)"),
  c("ind_cens", "Censor on day of recurrence", "Censurar no dia da recorr\u00eancia", "Censurer au jour de la r\u00e9currence"),
  c("primary_method", "Classification shown in outcome tables and secondary outcome", "Classifica\u00e7\u00e3o usada nas tabelas de desfechos e no desfecho secund\u00e1rio",
    "Classification utilis\u00e9e dans les tableaux de r\u00e9sultats et le crit\u00e8re secondaire"),
  c("prob_threshold", "Probability threshold to display probabilistic calls", "Limiar de probabilidade para apresentar as classifica\u00e7\u00f5es probabil\u00edsticas",
    "Seuil de probabilit\u00e9 pour afficher les classifications probabilistes"),
  c("n_draws", "Monte Carlo draws (probabilistic methods)", "Simula\u00e7\u00f5es de Monte Carlo (m\u00e9todos probabil\u00edsticos)", "Tirages de Monte Carlo (m\u00e9thodes probabilistes)"),
  c("genotyping", "Genotyping", "Genotipagem", "G\u00e9notypage"),
  c("group", "Allele frequencies estimated", "Frequ\u00eancias al\u00e9licas estimadas", "Fr\u00e9quences all\u00e9liques estim\u00e9es"),
  c("per_site", "Per site", "Por local", "Par site"),
  c("per_arm", "Per arm", "Por bra\u00e7o", "Par bras"),
  c("pooled", "Pooled", "Agrupadas", "Regroup\u00e9es"),
  c("tol_source", "Allele tolerance (fragment sizes)", "Toler\u00e2ncia al\u00e9lica (tamanho dos fragmentos)", "Tol\u00e9rance all\u00e9lique (taille des fragments)"),
  c("tol_table", "Markers table (genotype file or defaults)", "Tabela de marcadores (ficheiro de gen\u00f3tipos ou valores por defeito)",
    "Table des marqueurs (fichier de g\u00e9notypes ou valeurs par d\u00e9faut)"),
  c("tol_override", "Override below", "Substituir abaixo", "Remplacer ci-dessous"),
  c("tol_micro", "Microsatellites (bp)", "Microssat\u00e9lites (pb)", "Microsatellites (pb)"),
  c("chains", "Chains", "Cadeias", "Cha\u00eenes"),
  c("iterations", "Iterations", "Itera\u00e7\u00f5es", "It\u00e9rations"),
  c("burnin", "Burn-in fraction", "Fra\u00e7\u00e3o de aquecimento (burn-in)", "Fraction de chauffe (burn-in)"),
  c("seed", "Seed", "Semente", "Graine"),
  c("pdet_breaks", "Density breaks (parasites/\u00b5L)", "Limites de densidade (parasitas/\u00b5L)", "Seuils de densit\u00e9 (parasites/\u00b5L)"),
  c("pdet_pmiss", "Probability of missing a strain in each density class", "Probabilidade de n\u00e3o detectar uma estirpe em cada classe de densidade",
    "Probabilit\u00e9 de ne pas d\u00e9tecter une souche dans chaque classe de densit\u00e9"),
  c("aster_prior", "Prior P(recrudescence)", "P(recrudesc\u00eancia) a priori", "P(recrudescence) a priori"),
  c("posterior", "Posterior", "Posterior", "A posteriori"),
  c("empirical", "Empirical Bayes", "Bayes emp\u00edrico", "Bayes empirique"),
  c("fixed_prior", "Fixed prior", "Prior fixo", "A priori fixe"),
  c("add_new", "Add clear new infections to allele frequencies", "Adicionar novas infec\u00e7\u00f5es claras \u00e0s frequ\u00eancias al\u00e9licas",
    "Ajouter les nouvelles infections \u00e9videntes aux fr\u00e9quences all\u00e9liques"),
  c("add_auto", "If few day 0 samples", "Se houver poucas amostras do dia 0", "Si peu d'\u00e9chantillons du jour 0"),
  c("always", "Always", "Sempre", "Toujours"),
  c("never", "Never", "Nunca", "Jamais"),
  c("allele_matching", "Allele matching (match counting)", "Correspond\u00eancia dos alelos (contagem de correspond\u00eancias)", "Correspondance des all\u00e8les (comptage des correspondances)"),
  c("match_auto", "Automatic: exact if sizes are binned", "Autom\u00e1tica: exacta se os tamanhos estiverem agrupados em alelos", "Automatique : exacte si les tailles sont regroup\u00e9es en all\u00e8les"),
  c("match_exact", "Exact (identical sizes)", "Exacta (tamanhos id\u00eanticos)", "Exacte (tailles identiques)"),
  c("match_tol", "Within the tolerance", "Dentro da toler\u00e2ncia", "Dans la tol\u00e9rance"),
  c("aster_binning", "Allele bins (ASTER, diversity)", "Agrupamento dos alelos (ASTER, diversidade)", "Regroupement des all\u00e8les (ASTER, diversit\u00e9)"),
  c("bin_pairwise", "Pairwise (never wider than the tolerance)", "Por pares (nunca mais largo do que a toler\u00e2ncia)", "Par paires (jamais plus large que la tol\u00e9rance)"),
  c("bin_chained", "Chained", "Encadeado", "En cha\u00eene"),
  c("aster_coi", "Complexity of infection", "Complexidade da infec\u00e7\u00e3o", "Complexit\u00e9 de l'infection"),
  c("coi_second", "Second-highest allele count", "Segundo maior n\u00famero de alelos", "Deuxi\u00e8me plus grand nombre d'all\u00e8les"),
  c("coi_highest", "Highest allele count", "Maior n\u00famero de alelos", "Plus grand nombre d'all\u00e8les"),
  c("min_d0", "Minimum day 0 samples per group", "M\u00ednimo de amostras do dia 0 por grupo", "Minimum d'\u00e9chantillons du jour 0 par groupe"),
  c("plaus", "Plausibility limits", "Limites de plausibilidade", "Limites de plausibilit\u00e9"),
  c("plaus_help", "Values outside these limits are listed in the data checks and excluded from the baseline tables and dose calculations (not from the efficacy analysis).",
    "Os valores fora destes limites s\u00e3o listados na verifica\u00e7\u00e3o dos dados e exclu\u00eddos das tabelas basais e do c\u00e1lculo das doses (n\u00e3o da an\u00e1lise de efic\u00e1cia).",
    "Les valeurs hors de ces limites sont list\u00e9es dans le contr\u00f4le des donn\u00e9es et exclues des tableaux initiaux et du calcul des doses (pas de l'analyse d'efficacit\u00e9)."),
  c("waz_min", "WAZ min", "Z peso-idade m\u00edn", "Z poids-\u00e2ge min"),
  c("waz_max", "WAZ max", "Z peso-idade m\u00e1x", "Z poids-\u00e2ge max"),
  c("wt_min10", "Weight min, \u2265 10 y (kg)", "Peso m\u00edn, \u2265 10 anos (kg)", "Poids min, \u2265 10 ans (kg)"),
  c("wt_max10", "Weight max, \u2265 10 y (kg)", "Peso m\u00e1x, \u2265 10 anos (kg)", "Poids max, \u2265 10 ans (kg)"),
  c("show_outliers", "Outlier summary (updates with the limits)", "Resumo dos valores at\u00edpicos (atualiza com os limites)",
    "R\u00e9sum\u00e9 des valeurs aberrantes (mis \u00e0 jour avec les limites)"),
  c("conc_drug", "Arms with concentrations (drug)", "Bra\u00e7os com concentra\u00e7\u00f5es (f\u00e1rmaco)", "Bras avec concentrations (m\u00e9dicament)"),
  c("analyte", "Analyte", "Analito", "Analyte"),
  c("unit", "Unit", "Unidade", "Unit\u00e9"),
  c("conc_thr", "Threshold (empty = none)", "Limiar (vazio = nenhum)", "Seuil (vide = aucun)"),
  c("conc_lloq", "LLOQ (empty = unknown)", "LIQ (vazio = desconhecido)", "LIQ (vide = inconnue)"),
  c("conc_covs", "Multivariable model: adjust site for", "Modelo multivari\u00e1vel: ajustar o local para", "Mod\u00e8le multivari\u00e9 : ajuster le site pour"),
  c("cov_dose", "Dose (mg/kg/day)", "Dose (mg/kg/dia)", "Dose (mg/kg/jour)"),
  c("cov_waz", "Weight-for-age z-score", "Z-score peso-para-idade", "Z-score poids-pour-\u00e2ge"),
  c("cov_age", "Age", "Idade", "\u00c2ge"),
  c("cov_sex", "Sex", "Sexo", "Sexe"),
  c("conc_pop", "Multivariable model: participants", "Modelo multivari\u00e1vel: participantes", "Mod\u00e8le multivari\u00e9 : participants"),
  c("pop_acpr", "ACPR only", "Apenas RPCA", "RCPA uniquement"),
  c("pop_all", "All, adjusted for outcome", "Todos, ajustado para o desfecho", "Tous, ajust\u00e9 sur le r\u00e9sultat"),
  # recurrences
  c("run_classifiers", "Run classifiers", "Executar classificadores", "Lancer les classificateurs"),
  c("run_mr", "Run MalReBay", "Executar MalReBay", "Lancer MalReBay"),
  c("run_ast", "Run ASTER", "Executar ASTER", "Lancer ASTER"),
  c("rec_help", "Match counting (WHO 2/3 and 3/3, or percentage rules for panels with more than 6 loci) is computed automatically. MalReBay can take several minutes per site, and much longer with amplicon panels.",
    "A contagem de correspond\u00eancias (OMS 2/3 e 3/3, ou regras de percentagem para pain\u00e9is com mais de 6 loci) \u00e9 calculada automaticamente. O MalReBay pode demorar v\u00e1rios minutos por local, e muito mais com pain\u00e9is de amplic\u00f5es.",
    "Le comptage des correspondances (OMS 2/3 et 3/3, ou r\u00e8gles de pourcentage pour les panels de plus de 6 loci) est calcul\u00e9 automatiquement. MalReBay peut prendre plusieurs minutes par site, et beaucoup plus avec des panels d'amplicons."),
  c("concordance", "Concordance between methods", "Concord\u00e2ncia entre m\u00e9todos", "Concordance entre m\u00e9thodes"),
  c("ltf", "Late treatment failures", "Falhas terap\u00eauticas tardias", "\u00c9checs th\u00e9rapeutiques tardifs"),
  c("prob_title", "Recrudescence probability by method", "Probabilidade de recrudesc\u00eancia por m\u00e9todo", "Probabilit\u00e9 de recrudescence par m\u00e9thode"),
  c("mr_conv", "MalReBay convergence", "Converg\u00eancia do MalReBay", "Convergence de MalReBay"),
  c("aster_params", "ASTER parameters by group", "Par\u00e2metros do ASTER por grupo", "Param\u00e8tres d'ASTER par groupe"),
  c("what", "What do these mean?", "O que significam?", "Que signifient-ils ?"),
  # results and downloads
  c("tables", "Tables", "Tabelas", "Tableaux"),
  c("t1_rows", "Rows shown", "Linhas apresentadas", "Lignes affich\u00e9es"),
  c("t1_group", "Combine into one row (withdrawn)", "Combinar numa linha (retirados do estudo)", "Regrouper en une ligne (retir\u00e9s de l'\u00e9tude)"),
  c("t1_help", "WHO 2009 counts withdrawal of consent, protocol violation and other species as withdrawals. Ticked codes are added up in one row; codes also ticked above are shown underneath it.",
    "A OMS (2009) conta a retirada do consentimento, a viola\u00e7\u00e3o do protocolo e outras esp\u00e9cies como retiradas do estudo. Os c\u00f3digos marcados s\u00e3o somados numa linha; os c\u00f3digos tamb\u00e9m marcados acima aparecem por baixo dela.",
    "L'OMS (2009) compte le retrait du consentement, la violation du protocole et les autres esp\u00e8ces comme retraits de l'\u00e9tude. Les codes coch\u00e9s sont additionn\u00e9s sur une ligne ; ceux aussi coch\u00e9s au-dessus apparaissent en dessous."),
  c("t3_days", "Days reported", "Dias apresentados", "Jours pr\u00e9sent\u00e9s"),
  c("day", "Day", "Dia", "Jour"),
  c("eff_by_method", "Efficacy by method", "Efic\u00e1cia por m\u00e9todo", "Efficacit\u00e9 par m\u00e9thode"),
  c("km_curves", "Kaplan-Meier curves", "Curvas de Kaplan-Meier", "Courbes de Kaplan-Meier"),
  c("drug_conc", "Drug concentration", "Concentra\u00e7\u00e3o do f\u00e1rmaco", "Concentration du m\u00e9dicament"),
  c("per_protocol", "Per protocol", "Por protocolo", "Per protocole"),
  c("method", "Method", "M\u00e9todo", "M\u00e9thode"),
  c("outcome", "Outcome", "Desfecho", "Crit\u00e8re"),
  c("any_failure", "Any failure", "Qualquer falha", "Tout \u00e9chec"),
  c("clin_failure", "Clinical failure (ETF, LCF)", "Falha cl\u00ednica (FTP, FCT)", "\u00c9chec clinique (ETP, ECT)"),
  c("by_outcome", "By outcome", "Por desfecho", "Par r\u00e9sultat"),
  c("by_geno_outcome", "By genotyped outcome", "Por desfecho genotipado", "Par r\u00e9sultat g\u00e9notyp\u00e9"),
  c("acpr_by_site", "ACPR by site", "RPCA por local", "RCPA par site"),
  c("fail_vs_conc", "Failure vs concentration (crude and adjusted)", "Falha vs concentra\u00e7\u00e3o (bruto e ajustado)", "\u00c9chec vs concentration (brut et ajust\u00e9)"),
  c("downloads", "Downloads", "Descargas", "T\u00e9l\u00e9chargements"),
  c("rep_title", "Report title (empty = default in the output language)", "T\u00edtulo do relat\u00f3rio (vazio = t\u00edtulo por defeito na l\u00edngua dos resultados)",
    "Titre du rapport (vide = titre par d\u00e9faut dans la langue des r\u00e9sultats)"),
  c("dl_html", "Report (HTML)", "Relat\u00f3rio (HTML)", "Rapport (HTML)"),
  c("dl_docx", "Report (Word)", "Relat\u00f3rio (Word)", "Rapport (Word)"),
  c("dl_xlsx", "Tables (Excel)", "Tabelas (Excel)", "Tableaux (Excel)"),
  c("dl_figs", "Figures (PDF and PNG, zip)", "Figuras (PDF e PNG, zip)", "Figures (PDF et PNG, zip)"),
  c("dl_tables_docx", "Tables (Word)", "Tabelas (Word)", "Tableaux (Word)"),
  c("dl_patients", "Patient-level results (CSV)", "Resultados por paciente (CSV)", "R\u00e9sultats par patient (CSV)"),
  c("dl_rds", "Full results object (RDS)", "Objeto completo de resultados (RDS)", "Objet complet des r\u00e9sultats (RDS)"),
  c("supp_file", "Supplementary File", "Ficheiro suplementar", "Fichier suppl\u00e9mentaire"),
  c("supp_help", "Methods and settings of the analysis run in the app (in prose and tables, with software versions) and the supporting results, as Supplementary Tables S1, S2, ... and Figures S1, S2, ... in the output language. The study title above is used as subtitle.",
    "M\u00e9todos e par\u00e2metros da an\u00e1lise efectuada na aplica\u00e7\u00e3o (em texto e tabelas, com as vers\u00f5es do software) e os resultados de suporte, como Tabelas S1, S2, ... e Figuras S1, S2, ... suplementares na l\u00edngua dos resultados. O t\u00edtulo acima \u00e9 usado como subt\u00edtulo.",
    "M\u00e9thodes et param\u00e8tres de l'analyse effectu\u00e9e dans l'application (en texte et en tableaux, avec les versions des logiciels) et r\u00e9sultats d'appui, sous forme de tableaux S1, S2, ... et figures S1, S2, ... suppl\u00e9mentaires dans la langue des r\u00e9sultats. Le titre ci-dessus sert de sous-titre."),
  c("supp_sections", "Include", "Incluir", "Inclure"),
  c("supp_methods", "Methods and settings", "M\u00e9todos e par\u00e2metros", "M\u00e9thodes et param\u00e8tres"),
  c("supp_data", "Data checks", "Verifica\u00e7\u00e3o dos dados", "Contr\u00f4le des donn\u00e9es"),
  c("supp_recurrence", "Recurrence classification", "Classifica\u00e7\u00e3o das recorr\u00eancias", "Classification des r\u00e9currences"),
  c("supp_efficacy", "Efficacy by method", "Efic\u00e1cia por m\u00e9todo", "Efficacit\u00e9 par m\u00e9thode"),
  c("supp_km", "Kaplan-Meier curves", "Curvas de Kaplan-Meier", "Courbes de Kaplan-Meier"),
  c("supp_concentration", "Day 7 concentration", "Concentra\u00e7\u00e3o no dia 7", "Concentration au jour 7"),
  c("supp_diversity", "Marker diversity", "Diversidade dos marcadores", "Diversité des marqueurs"),
  c("secondary_outcome", "Also estimate efficacy against clinical failure (ETF + LCF)", "Estimar também a eficácia contra a falha clínica (FTP + FCT)", "Estimer aussi l'efficacité contre l'échec clinique (ETP + ECT)"),
  c("table_opts", "Tables", "Tabelas", "Tableaux"),
  c("t2_tests", "Table 2: p-values between sites and between arms of a site", "Tabela 2: valores de p entre locais e entre braços de um local", "Tableau 2 : valeurs de p entre sites et entre bras d'un site"),
  c("t2_columns", "Columns", "Colunas", "Colonnes"),
  c("t2_footnote", "Footnote", "Nota", "Note"),
  c("t2_none", "None", "Nenhum", "Aucune"),
  c("t4_ind_reasons", "Table 4: break down indeterminate recurrences by reason", "Tabela 4: desagregar as recorrências indeterminadas por motivo", "Tableau 4 : détailler les récurrences indéterminées par motif"),
  c("sites_none", "Table 2 site rows: no Sites sheet in the clinical file.", "Linhas de local da Tabela 2: o ficheiro clínico não tem folha Sites.", "Lignes de site du tableau 2 : pas de feuille Sites dans le fichier clinique."),
  c("sites_loaded", "Table 2 site rows from the Sites sheet: %s.", "Linhas de local da Tabela 2 a partir da folha Sites: %s.", "Lignes de site du tableau 2 depuis la feuille Sites : %s."),
  c("snap_alleles", "Move sizes within 1.5 bp of their family's 3 bp allele grid to the known allele (all methods)", "Deslocar os tamanhos a menos de 1,5 pb da grelha de 3 pb da sua família para o alelo conhecido (todos os métodos)", "Ramener les tailles à moins de 1,5 pb de la grille de 3 pb de leur famille à l'allèle connu (toutes les méthodes)"),
  c("conc_blq", "Values below the LLOQ (flagged, zero or below the LLOQ)", "Valores abaixo do LLOQ (assinalados, zero ou abaixo do LLOQ)", "Valeurs inférieures à la LLOQ (signalées, nulles ou inférieures à la LLOQ)"),
  c("blq_auto", "Automatic: LLOQ/2 if the LLOQ is given, otherwise as reported", "Automático: LLOQ/2 se o LLOQ for indicado, senão como reportados", "Automatique : LLOQ/2 si la LLOQ est indiquée, sinon telles que rapportées"),
  c("blq_none", "As reported (zeros excluded from log-scale models)", "Como reportados (zeros excluídos dos modelos em escala logarítmica)", "Telles que rapportées (zéros exclus des modèles en échelle logarithmique)"),
  c("blq_impute", "Set to LLOQ/2", "Substituídos por LLOQ/2", "Remplacées par LLOQ/2"),
  c("blq_exclude", "Excluded", "Excluídos", "Exclues"),
  c("firth_adjust", "Failure vs concentration (Firth): adjustment", "Falha vs concentração (Firth): ajuste", "Échec vs concentration (Firth) : ajustement"),
  c("firth_unc", "Uncorrected failure", "Falha não corrigida", "Échec non corrigé"),
  c("firth_cor", "PCR-corrected failure", "Falha corrigida por PCR", "Échec corrigé par PCR"),
  c("firth_new", "New infection", "Nova infecção", "Nouvelle infection"),
  c("adj_full", "All covariates", "Todas as covariáveis", "Toutes les covariables"),
  c("adj_single", "One at a time", "Uma de cada vez", "Une à la fois"),
  c("adj_none", "Crude only", "Só bruto", "Brut seulement"),
  c("method_heatmap", "Classification by method", "Classificação por método", "Classification par méthode"),
  c("diversity", "Marker diversity", "Diversidade dos marcadores", "Diversité des marqueurs"),
  c("nav_sens", "Sensitivity", "Sensibilidade", "Sensibilité"),
  c("sens_help", "Checks and sensitivity analyses of the allele definitions, the classification methods and the day 7 concentration, computed with the current settings.", "Verificações e análises de sensibilidade da definição dos alelos, dos métodos de classificação e da concentração no dia 7, calculadas com os parâmetros actuais.", "Vérifications et analyses de sensibilité de la définition des allèles, des méthodes de classification et de la concentration au jour 7, calculées avec les paramètres actuels."),
  c("dl_sens", "Sensitivity analyses (Excel)", "Análises de sensibilidade (Excel)", "Analyses de sensibilité (Excel)"),
  c("sens_matching", "Allele matching", "Correspondência dos alelos", "Correspondance des allèles"),
  c("sens_ids", "Patients to show first (IDs separated by commas)", "Pacientes a mostrar primeiro (IDs separados por vírgulas)", "Patients à afficher d'abord (IDs séparés par des virgules)"),
  c("sens_tol", "Matching tolerance of each variant (bp)", "Tolerância de correspondência de cada variante (pb)", "Tolérance de correspondance de chaque variante (pb)"),
  c("sens_detail", "Per-locus sizes and calls of the selected patients", "Tamanhos e classificações por locus dos pacientes seleccionados", "Tailles et classifications par locus des patients sélectionnés"),
  c("sens_pairs", "Recurrences whose 2/3 or 3/3 call changes", "Recorrências cuja classificação 2/3 ou 3/3 muda", "Récurrences dont la classification 2/3 ou 3/3 change"),
  c("sens_loci", "Loci whose call differs from exact matching", "Loci cuja classificação difere da correspondência exacta", "Locus dont la classification diffère de la correspondance exacte"),
  c("sens_eff", "2/3 and 3/3 efficacy under each variant, % (95% CI)", "Eficácia 2/3 e 3/3 com cada variante, % (IC95%)", "Efficacité 2/3 et 3/3 avec chaque variante, % (IC95%)"),
  c("sens_sizes", "Allele sizes", "Tamanhos dos alelos", "Tailles des allèles"),
  c("sens_size_check", "Binned or raw sizes, by marker", "Tamanhos agrupados ou brutos, por marcador", "Tailles regroupées ou brutes, par marqueur"),
  c("sens_bins", "Distinct sizes and allele bins per allelic family", "Tamanhos distintos e alelos por família alélica", "Tailles distinctes et allèles par famille allélique"),
  c("sens_off_grid", "Sizes off the 3 bp allele grid of their allelic family", "Tamanhos fora da grelha de alelos de 3 pb da sua família alélica", "Tailles hors de la grille d'allèles de 3 pb de leur famille allélique"),
  c("sens_offsets", "Grid offset per allelic family (most common remainder of size modulo 3) and share of sizes on the grid", "Desvio da grelha por família alélica (resto mais frequente do tamanho módulo 3) e proporção de tamanhos na grelha", "Décalage de la grille par famille allélique (reste le plus fréquent de la taille modulo 3) et part des tailles sur la grille"),
  c("sens_aster_help", "Reruns ASTER with the old allele definitions (matching within 2 bp for msp1/msp2 and 3 bp for poly-alpha, chained bins) and with the COI from the highest allele count, and compares them with the main analysis. Run ASTER first.", "Executa de novo o ASTER com a definição antiga dos alelos (correspondência a 2 pb para msp1/msp2 e 3 pb para poli-alfa, agrupamento encadeado) e com a COI a partir do maior número de alelos, e compara-os com a análise principal. Execute primeiro o ASTER.", "Relance ASTER avec l'ancienne définition des allèles (correspondance à 2 pb pour msp1/msp2 et 3 pb pour poly-alpha, regroupement en chaîne) et avec la COI du plus grand nombre d'allèles, et les compare à l'analyse principale. Lancez d'abord ASTER."),
  c("run_aster_sens", "Run ASTER sensitivity analyses", "Executar as análises de sensibilidade do ASTER", "Lancer les analyses de sensibilité d'ASTER"),
  c("sens_aster_old", "Old vs corrected allele definitions", "Definição antiga vs corrigida dos alelos", "Ancienne vs nouvelle définition des allèles"),
  c("sens_aster_coi", "COI: second-highest vs highest allele count", "COI: segundo maior vs maior número de alelos", "COI : deuxième plus grand vs plus grand nombre d'allèles"),
  c("need_aster", "Run ASTER (Recurrences tab) first.", "Execute primeiro o ASTER (separador Recorrências).", "Lancez d'abord ASTER (onglet Récurrences)."),
  c("sens_conc", "Day 7 concentration", "Concentração no dia 7", "Concentration au jour 7"),
  c("need_lloq", "Give the LLOQ in Settings for the checks of values below it and the sensitivity analysis (it does not change the main analysis when values below the LLOQ are kept as reported).", "Indique o LLOQ nos Parâmetros para as verificações dos valores abaixo dele e a análise de sensibilidade (não muda a análise principal quando os valores abaixo do LLOQ são mantidos como reportados).", "Indiquez la LLOQ dans les Paramètres pour les vérifications des valeurs inférieures et l'analyse de sensibilité (elle ne change pas l'analyse principale si les valeurs inférieures à la LLOQ sont conservées telles que rapportées)."),
  c("no_conc", "No concentration file loaded.", "Nenhum ficheiro de concentrações carregado.", "Aucun fichier de concentrations chargé."),
  c("sens_blq_checks", "Values below the LLOQ: checks", "Valores abaixo do LLOQ: verificações", "Valeurs inférieures à la LLOQ : vérifications"),
  c("sens_blq_firth", "Failure vs concentration (Firth) by handling of values below the LLOQ", "Falha vs concentração (Firth) por tratamento dos valores abaixo do LLOQ", "Échec vs concentration (Firth) selon le traitement des valeurs inférieures à la LLOQ"),
  c("sens_blq_tests", "Concentration by genotyped outcome by handling of values below the LLOQ", "Concentração por desfecho genotipado por tratamento dos valores abaixo do LLOQ", "Concentration par issue génotypée selon le traitement des valeurs inférieures à la LLOQ"),
  c("sens_blq_gmr", "Determinants of concentration (linear and Tobit models)", "Determinantes da concentração (modelos linear e Tobit)", "Déterminants de la concentration (modèles linéaire et Tobit)"),
  c("aster_freq", "ASTER allele frequencies", "Frequências alélicas do ASTER", "Fréquences alléliques d'ASTER"),
  c("freq_mle", "Maximum likelihood with COI (dcifer)", "Máxima verosimilhança com COI (dcifer)", "Maximum de vraisemblance avec COI (dcifer)"),
  c("freq_detection", "Detection-based", "Baseadas nas detecções", "Basées sur les détections"),
  c("diversity_freq", "Allele frequencies (Table S8, pie charts)", "Frequências alélicas (Tabela S8, gráficos circulares)", "Fréquences alléliques (tableau S8, diagrammes circulaires)"),
  c("diversity_coi", "COI (maximum likelihood)", "COI (máxima verosimilhança)", "COI (maximum de vraisemblance)"),
  c("malrebay_freq_note", "MalReBay estimates allele frequencies and multiplicity of infection within its model.", "O MalReBay estima as frequências alélicas e a multiplicidade da infecção no seu modelo.", "MalReBay estime les fréquences alléliques et la multiplicité de l'infection dans son modèle."),
  c("t2_compare", "Table 2 comparisons", "Comparações da Tabela 2", "Comparaisons du tableau 2"),
  c("cmp_sites", "Between sites", "Entre locais", "Entre sites"),
  c("cmp_arms", "Between arms of each site", "Entre braços de cada local", "Entre bras de chaque site"),
  c("p_adjust", "Table 2: correction for multiple testing (across its tests)", "Tabela 2: correcção para testes múltiplos (entre os seus testes)", "Tableau 2 : correction pour tests multiples (sur ses tests)"),
  c("conc_outcome_adjust", "Concentration by genotyped outcome (Table 10g, Figure 2): correction for multiple testing within each site", "Concentração por desfecho genotipado (Tabela 10g, Figura 2): correcção para testes múltiplos em cada local", "Concentration par issue génotypée (tableau 10g, figure 2) : correction pour tests multiples dans chaque site"),
  c("adj_none_p", "None", "Nenhuma", "Aucune"),
  c("adj_holm", "Holm", "Holm", "Holm"),
  c("adj_bh", "Benjamini-Hochberg", "Benjamini-Hochberg", "Benjamini-Hochberg"),
  c("adj_bonf", "Bonferroni", "Bonferroni", "Bonferroni"),
  c("supp_main", "Main tables (participants, baseline, outcomes)", "Tabelas principais (participantes, caracter\u00edsticas basais, desfechos)",
    "Tableaux principaux (participants, caract\u00e9ristiques initiales, r\u00e9sultats)"),
  c("dl_supp_docx", "Supplementary File (Word)", "Ficheiro suplementar (Word)", "Fichier suppl\u00e9mentaire (Word)"),
  c("dl_supp_pdf", "Supplementary File (PDF)", "Ficheiro suplementar (PDF)", "Fichier suppl\u00e9mentaire (PDF)"),
  c("rds_help", "The RDS file can be loaded in R with readRDS() to reproduce tables and figures with the package functions.",
    "O ficheiro RDS pode ser aberto no R com readRDS() para reproduzir tabelas e figuras com as fun\u00e7\u00f5es do pacote.",
    "Le fichier RDS peut \u00eatre ouvert dans R avec readRDS() pour reproduire les tableaux et figures avec les fonctions du package."),
  # server texts
  c("uncorrected", "Uncorrected", "N\u00e3o corrigida", "Non corrig\u00e9e"),
  c("read_fail", "Could not read the files:", "N\u00e3o foi poss\u00edvel ler os ficheiros:", "Impossible de lire les fichiers :"),
  c("data_loaded", "Data loaded.", "Dados carregados.", "Donn\u00e9es charg\u00e9es."),
  c("example_loaded", "Simulated example loaded (480 patients, 6 arms).", "Exemplo simulado carregado (480 pacientes, 6 bra\u00e7os).",
    "Exemple simul\u00e9 charg\u00e9 (480 patients, 6 bras)."),
  c("outlier_title", "Outlier summary", "Resumo dos valores at\u00edpicos", "R\u00e9sum\u00e9 des valeurs aberrantes"),
  c("outlier_patients", "Patients with excluded values", "Pacientes com valores exclu\u00eddos", "Patients avec valeurs exclues"),
  c("os_variable", "Variable", "Vari\u00e1vel", "Variable"),
  c("os_lower", "Lower limit", "Limite inferior", "Limite inf\u00e9rieure"),
  c("os_upper", "Upper limit", "Limite superior", "Limite sup\u00e9rieure"),
  c("os_checked", "Checked", "Verificados", "V\u00e9rifi\u00e9es"),
  c("os_excl_low", "Excluded (low)", "Exclu\u00eddos (baixos)", "Exclues (basses)"),
  c("os_excl_high", "Excluded (high)", "Exclu\u00eddos (altos)", "Exclues (hautes)"),
  c("os_range", "Observed range", "Intervalo observado", "\u00c9tendue observ\u00e9e"),
  c("os_pct", "1st to 99th percentile", "Percentis 1 a 99", "1er au 99e percentile"),
  c("Weight-for-age z-score (< 10 years)", "Weight-for-age z-score (< 10 years)", "Z-score peso-para-idade (< 10 anos)", "Z-score poids-pour-\u00e2ge (< 10 ans)"),
  c("Weight, >= 10 years (kg)", "Weight, \u2265 10 years (kg)", "Peso, \u2265 10 anos (kg)", "Poids, \u2265 10 ans (kg)"),
  c("Haemoglobin, day 0 (g/dL)", "Haemoglobin, day 0 (g/dL)", "Hemoglobina, dia 0 (g/dL)", "H\u00e9moglobine, jour 0 (g/dL)"),
  c("col_patient", "Patient", "Paciente", "Patient"),
  c("col_age", "Age (years)", "Idade (anos)", "\u00c2ge (ans)"),
  c("col_sex", "Sex", "Sexo", "Sexe"),
  c("col_weight", "Weight (kg)", "Peso (kg)", "Poids (kg)"),
  c("col_waz", "WAZ", "Z peso-idade", "Z poids-\u00e2ge"),
  c("col_hb", "Hb day 0 (g/dL)", "Hb dia 0 (g/dL)", "Hb jour 0 (g/dL)"),
  c("col_weight_flag", "Weight excluded", "Peso exclu\u00eddo", "Poids exclu"),
  c("col_hb_flag", "Hb excluded", "Hb exclu\u00edda", "Hb exclue"),
  c("col_arm", "Arm", "Bra\u00e7o", "Bras"),
  c("col_level", "Level", "N\u00edvel", "Niveau"),
  c("col_file", "File", "Ficheiro", "Fichier"),
  c("col_row", "Row", "Linha", "Ligne"),
  c("col_column", "Column", "Coluna", "Colonne"),
  c("col_message", "Message", "Mensagem", "Message"),
  c("error", "error", "erro", "erreur"),
  c("warning", "warning", "aviso", "avertissement"),
  c("info", "info", "informa\u00e7\u00e3o", "information"),
  c("col_group", "Group", "Grupo", "Groupe"),
  c("col_site", "Site", "Local", "Site"),
  c("col_n_d0", "Day 0 samples", "Amostras do dia 0", "\u00c9chantillons du jour 0"),
  c("col_new_added", "New infections added", "Novas infec\u00e7\u00f5es adicionadas", "Nouvelles infections ajout\u00e9es"),
  c("col_coi", "Mean COI (day 0)", "COI m\u00e9dia (dia 0)", "COI moyenne (jour 0)"),
  c("col_rbg", "Background relatedness", "Parentesco de fundo", "Apparentement de fond"),
  c("computing", "Computing efficacy", "A calcular a efic\u00e1cia", "Calcul de l'efficacit\u00e9"),
  c("rendering", "Rendering report", "A gerar o relat\u00f3rio", "G\u00e9n\u00e9ration du rapport"),
  c("n_errors", "%d error(s): fix the files and load them again.", "%d erro(s): corrija os ficheiros e carregue-os de novo.",
    "%d erreur(s) : corrigez les fichiers et chargez-les \u00e0 nouveau."),
  c("no_analysis", "No analysis possible until errors are fixed.", "Nenhuma an\u00e1lise \u00e9 poss\u00edvel at\u00e9 os erros serem corrigidos.",
    "Aucune analyse n'est possible tant que les erreurs ne sont pas corrig\u00e9es."),
  c("data_line", "%d patients in %d arms; %d late treatment failures, %d with day 0 and recurrence genotypes; %d warning(s).",
    "%d pacientes em %d bra\u00e7os; %d falhas terap\u00eauticas tardias, %d com gen\u00f3tipos do dia 0 e da recorr\u00eancia; %d aviso(s).",
    "%d patients dans %d bras ; %d \u00e9checs th\u00e9rapeutiques tardifs, %d avec g\u00e9notypes du jour 0 et de la r\u00e9currence ; %d avertissement(s)."),
  c("not_paired", "Not paired:", "Sem par:", "Sans paire :"),
  c("not genotyped", "not genotyped", "n\u00e3o genotipado", "non g\u00e9notyp\u00e9"),
  c("no day 0 sample", "no day 0 sample", "sem amostra do dia 0", "pas d'\u00e9chantillon du jour 0"),
  c("no recurrence sample", "no recurrence sample", "sem amostra da recorr\u00eancia", "pas d'\u00e9chantillon de la r\u00e9currence"),
  c("day 0 negative / failed", "day 0 negative / failed", "dia 0 negativo / falhado", "jour 0 n\u00e9gatif / \u00e9chou\u00e9"),
  c("recurrence negative / failed", "recurrence negative / failed", "recorr\u00eancia negativa / falhada", "r\u00e9currence n\u00e9gative / \u00e9chou\u00e9e"),
  c("available", "available", "dispon\u00edvel", "disponible"),
  c("not_installed", "not installed", "n\u00e3o instalado", "non install\u00e9"),
  c("newer_version", "a newer version is available on GitHub (%s). Update with", "h\u00e1 uma vers\u00e3o mais recente no GitHub (%s). Atualize com",
    "une version plus r\u00e9cente est disponible sur GitHub (%s). Mettez \u00e0 jour avec"),
  c("and_restart", "and restart the app.", "e reinicie a aplica\u00e7\u00e3o.", "et red\u00e9marrez l'application."),
  c("not_available", "%s not available.", "%s n\u00e3o dispon\u00edvel.", "%s non disponible."),
  c("running_mr", "Running MalReBay (this can take several minutes)...", "A executar o MalReBay (pode demorar v\u00e1rios minutos)...",
    "Ex\u00e9cution de MalReBay (cela peut prendre plusieurs minutes)..."),
  c("running_ast", "Running ASTER...", "A executar o ASTER...", "Ex\u00e9cution d'ASTER..."),
  c("failed", "%s failed:", "%s falhou:", "%s a \u00e9chou\u00e9 :"),
  c("finished", "%s finished.", "%s terminado.", "%s termin\u00e9."),
  c("not_run", "not run", "n\u00e3o executado", "non lanc\u00e9"),
  c("done", "done", "conclu\u00eddo", "termin\u00e9"),
  c("outdated", "outdated (settings or data changed): run again", "desatualizado (par\u00e2metros ou dados alterados): execute de novo",
    "obsol\u00e8te (param\u00e8tres ou donn\u00e9es modifi\u00e9s) : relancez"),
  c("close", "Close", "Fechar", "Fermer"),
  c("all", "All", "Todos", "Tous")
)

.ui_dict <- local({
  m <- do.call(rbind, .ui_rows)
  data.frame(key = m[, 1], en = m[, 2], pt = m[, 3], fr = m[, 4], stringsAsFactors = FALSE)
})

.ui_langs <- c("en", "pt", "fr")

# Text for the current language (keys not in the dictionary are returned unchanged)
.ui <- function(key, lang = "en", ...) {
  lang <- if (is.null(lang) || !lang %in% .ui_langs) "en" else lang
  i <- match(key, .ui_dict$key)
  out <- ifelse(is.na(i), key, .ui_dict[[lang]][i])
  if (length(list(...))) out <- sprintf(out, ...)
  out
}

# Static label that the browser relabels when the language changes
.t <- function(key) shiny::span(`data-i18n` = key, .ui(key, "en"))

.ui_js <- "
window.tesI18n = null;
function tesApply() {
  var d = window.tesI18n; if (!d) return;
  document.querySelectorAll('[data-i18n]').forEach(function(el) {
    var k = el.getAttribute('data-i18n'); if (d[k] !== undefined) el.textContent = d[k];
  });
  document.querySelectorAll('.input-group input[type=text][readonly]').forEach(function(el) {
    el.setAttribute('placeholder', d['no_file']);
  });
  document.querySelectorAll('input[placeholder=\\'All\\'], input[data-ph-all]').forEach(function(el) {
    el.setAttribute('data-ph-all', '1'); el.setAttribute('placeholder', d['all']);
  });
  document.documentElement.lang = d['_lang'];
}
Shiny.addCustomMessageHandler('tes-i18n', function(d) { window.tesI18n = d; tesApply(); });
$(document).on('shiny:value', function() { setTimeout(tesApply, 300); });"

# DataTables texts in the interface language
.dt_lang <- function(lang) switch(lang,
  pt = list(search = "Pesquisar:", lengthMenu = "Mostrar _MENU_ linhas", info = "_START_ a _END_ de _TOTAL_ linhas",
            infoEmpty = "0 linhas", infoFiltered = "(filtradas de _MAX_)", zeroRecords = "Sem resultados", emptyTable = "Sem dados",
            paginate = list(previous = "Anterior", `next` = "Seguinte")),
  fr = list(search = "Rechercher :", lengthMenu = "Afficher _MENU_ lignes", info = "_START_ \u00e0 _END_ sur _TOTAL_ lignes",
            infoEmpty = "0 ligne", infoFiltered = "(filtr\u00e9es sur _MAX_)", zeroRecords = "Aucun r\u00e9sultat", emptyTable = "Aucune donn\u00e9e",
            paginate = list(previous = "Pr\u00e9c\u00e9dent", `next` = "Suivant")),
  list(search = "Search:", lengthMenu = "Show _MENU_ rows", info = "_START_ to _END_ of _TOTAL_ rows", paginate = list(previous = "Previous", `next` = "Next")))

.ui_message <- function(lang) c(stats::setNames(as.list(.ui_dict[[lang]]), .ui_dict$key), list(`_lang` = lang))

# ---- WHO classes: abbreviations and definitions ----------------------------------

.class_rows <- list(
  c("ACPR", "ACPR", "RPCA", "RCPA",
    "Adequate clinical and parasitological response", "Resposta cl\u00ednica e parasitol\u00f3gica adequada", "R\u00e9ponse clinique et parasitologique ad\u00e9quate",
    "Absence of parasitaemia on the last day of follow-up (day 28 or 42), irrespective of temperature, in patients who did not previously meet the criteria of early treatment failure, late clinical failure or late parasitological failure.",
    "Aus\u00eancia de parasitemia no \u00faltimo dia de seguimento (dia 28 ou 42), independentemente da temperatura, em pacientes que n\u00e3o cumpriram previamente os crit\u00e9rios de falha terap\u00eautica precoce, falha cl\u00ednica tardia ou falha parasitol\u00f3gica tardia.",
    "Absence de parasit\u00e9mie le dernier jour du suivi (jour 28 ou 42), quelle que soit la temp\u00e9rature, chez les patients n'ayant pas rempli auparavant les crit\u00e8res d'\u00e9chec th\u00e9rapeutique pr\u00e9coce, d'\u00e9chec clinique tardif ou d'\u00e9chec parasitologique tardif."),
  c("ETF", "ETF", "FTP", "ETP",
    "Early treatment failure", "Falha terap\u00eautica precoce", "\u00c9chec th\u00e9rapeutique pr\u00e9coce",
    "Danger signs or severe malaria on day 1, 2 or 3 with parasitaemia; parasitaemia on day 2 higher than on day 0; parasitaemia on day 3 with fever (axillary temperature \u2265 37.5 \u00b0C); or parasitaemia on day 3 \u2265 25% of day 0.",
    "Sinais de perigo ou mal\u00e1ria grave no dia 1, 2 ou 3 com parasitemia; parasitemia no dia 2 superior \u00e0 do dia 0; parasitemia no dia 3 com febre (temperatura axilar \u2265 37,5 \u00b0C); ou parasitemia no dia 3 \u2265 25% da do dia 0.",
    "Signes de danger ou paludisme grave au jour 1, 2 ou 3 avec parasit\u00e9mie ; parasit\u00e9mie au jour 2 sup\u00e9rieure \u00e0 celle du jour 0 ; parasit\u00e9mie au jour 3 avec fi\u00e8vre (temp\u00e9rature axillaire \u2265 37,5 \u00b0C) ; ou parasit\u00e9mie au jour 3 \u2265 25 % de celle du jour 0."),
  c("LCF", "LCF", "FCT", "ECT",
    "Late clinical failure", "Falha cl\u00ednica tardia", "\u00c9chec clinique tardif",
    "From day 4 to the end of follow-up: parasitaemia with fever (or history of fever), or danger signs or severe malaria with parasitaemia, in patients who did not previously meet the criteria of early treatment failure.",
    "Do dia 4 ao fim do seguimento: parasitemia com febre (ou hist\u00f3ria de febre), ou sinais de perigo ou mal\u00e1ria grave com parasitemia, em pacientes que n\u00e3o cumpriram previamente os crit\u00e9rios de falha terap\u00eautica precoce.",
    "Du jour 4 \u00e0 la fin du suivi : parasit\u00e9mie avec fi\u00e8vre (ou ant\u00e9c\u00e9dent de fi\u00e8vre), ou signes de danger ou paludisme grave avec parasit\u00e9mie, chez les patients n'ayant pas rempli auparavant les crit\u00e8res d'\u00e9chec th\u00e9rapeutique pr\u00e9coce."),
  c("LPF", "LPF", "FPT", "EPT",
    "Late parasitological failure", "Falha parasitol\u00f3gica tardia", "\u00c9chec parasitologique tardif",
    "From day 7 to the end of follow-up: parasitaemia without fever, in patients who did not previously meet the criteria of early treatment failure or late clinical failure.",
    "Do dia 7 ao fim do seguimento: parasitemia sem febre, em pacientes que n\u00e3o cumpriram previamente os crit\u00e9rios de falha terap\u00eautica precoce ou falha cl\u00ednica tardia.",
    "Du jour 7 \u00e0 la fin du suivi : parasit\u00e9mie sans fi\u00e8vre, chez les patients n'ayant pas rempli auparavant les crit\u00e8res d'\u00e9chec th\u00e9rapeutique pr\u00e9coce ou d'\u00e9chec clinique tardif."),
  c("LFU", "LFU", "LFU", "LFU",
    "Lost to follow-up", "Perdido no seguimento", "Perdu de vue",
    "No result on the last day of follow-up, without previous failure or exclusion. Excluded from the per-protocol analysis; censored on the last scheduled visit attended in Kaplan-Meier.",
    "Sem resultado no \u00faltimo dia de seguimento, sem falha nem exclus\u00e3o pr\u00e9vias. Exclu\u00eddo da an\u00e1lise por protocolo; censurado na \u00faltima visita programada realizada no Kaplan-Meier.",
    "Pas de r\u00e9sultat le dernier jour du suivi, sans \u00e9chec ni exclusion pr\u00e9alable. Exclu de l'analyse per protocole ; censur\u00e9 \u00e0 la derni\u00e8re visite programm\u00e9e r\u00e9alis\u00e9e dans le Kaplan-Meier."),
  c("WTH", "WTH", "WTH", "WTH",
    "Withdrawal of consent", "Retirada do consentimento", "Retrait du consentement",
    "Excluded from the per-protocol analysis; censored on the last scheduled visit before withdrawal in Kaplan-Meier.",
    "Exclu\u00eddo da an\u00e1lise por protocolo; censurado na \u00faltima visita programada antes da retirada no Kaplan-Meier.",
    "Exclu de l'analyse per protocole ; censur\u00e9 \u00e0 la derni\u00e8re visite programm\u00e9e avant le retrait dans le Kaplan-Meier."),
  c("VIO", "VIO", "VIO", "VIO",
    "Protocol violation", "Viola\u00e7\u00e3o do protocolo", "Violation du protocole",
    "For example incomplete treatment, another antimalarial or an intercurrent illness. Excluded from the per-protocol analysis; censored on the last scheduled visit before the violation in Kaplan-Meier.",
    "Por exemplo tratamento incompleto, outro antimal\u00e1rico ou doen\u00e7a intercorrente. Exclu\u00eddo da an\u00e1lise por protocolo; censurado na \u00faltima visita programada antes da viola\u00e7\u00e3o no Kaplan-Meier.",
    "Par exemple traitement incomplet, autre antipaludique ou maladie intercurrente. Exclu de l'analyse per protocole ; censur\u00e9 \u00e0 la derni\u00e8re visite programm\u00e9e avant la violation dans le Kaplan-Meier."),
  c("SPP", "SPP", "SPP", "SPP",
    "Other Plasmodium species", "Outra esp\u00e9cie de Plasmodium", "Autre esp\u00e8ce de Plasmodium",
    "Infection with a non-falciparum species during follow-up. Excluded from the per-protocol analysis; censored on the day of infection in Kaplan-Meier.",
    "Infe\u00e7\u00e3o por uma esp\u00e9cie n\u00e3o falciparum durante o seguimento. Exclu\u00eddo da an\u00e1lise por protocolo; censurado no dia da infec\u00e7\u00e3o no Kaplan-Meier.",
    "Infection par une esp\u00e8ce non falciparum pendant le suivi. Exclu de l'analyse per protocole ; censur\u00e9 au jour de l'infection dans le Kaplan-Meier."),
  c("Unclassified", "Unclassified", "N\u00e3o classificado", "Non class\u00e9",
    "Unclassified", "N\u00e3o classificado", "Non class\u00e9",
    "The drug is not in the drug table, so the length of follow-up is unknown.",
    "O f\u00e1rmaco n\u00e3o est\u00e1 na tabela de f\u00e1rmacos, pelo que a dura\u00e7\u00e3o do seguimento \u00e9 desconhecida.",
    "Le m\u00e9dicament n'est pas dans la table des m\u00e9dicaments ; la dur\u00e9e du suivi est donc inconnue.")
)
.rec_rows <- list(
  c("R", "Recrudescence", "Recrudesc\u00eancia", "Recrudescence",
    "Recurrent parasites genetically identical to those of day 0: the infection was not cleared. Counted as a treatment failure after PCR correction.",
    "Parasitas recorrentes geneticamente id\u00eanticos aos do dia 0: a infec\u00e7\u00e3o n\u00e3o foi eliminada. Contada como falha terap\u00eautica ap\u00f3s corre\u00e7\u00e3o por PCR.",
    "Parasites r\u00e9currents g\u00e9n\u00e9tiquement identiques \u00e0 ceux du jour 0 : l'infection n'a pas \u00e9t\u00e9 \u00e9limin\u00e9e. Compt\u00e9e comme \u00e9chec th\u00e9rapeutique apr\u00e8s correction par PCR."),
  c("NI", "New infection", "Nova infec\u00e7\u00e3o", "Nouvelle infection",
    "Recurrent parasites genetically different from those of day 0. Excluded from the per-protocol analysis and censored on the day of recurrence in Kaplan-Meier.",
    "Parasitas recorrentes geneticamente diferentes dos do dia 0. Exclu\u00edda da an\u00e1lise por protocolo e censurada no dia da recorr\u00eancia no Kaplan-Meier.",
    "Parasites r\u00e9currents g\u00e9n\u00e9tiquement diff\u00e9rents de ceux du jour 0. Exclue de l'analyse per protocole et censur\u00e9e au jour de la r\u00e9currence dans le Kaplan-Meier."),
  c("IND", "Indeterminate", "Indeterminado", "Ind\u00e9termin\u00e9",
    "Genotyping missing or inconclusive. Excluded from the per-protocol and (by default, as recommended by WHO) the Kaplan-Meier analysis.",
    "Genotipagem em falta ou inconclusiva. Exclu\u00eddo da an\u00e1lise por protocolo e (por defeito, como recomendado pela OMS) da an\u00e1lise de Kaplan-Meier.",
    "G\u00e9notypage manquant ou non concluant. Exclu de l'analyse per protocole et (par d\u00e9faut, comme recommand\u00e9 par l'OMS) de l'analyse de Kaplan-Meier.")
)
.class_tab <- local({
  m <- do.call(rbind, .class_rows)
  data.frame(code = m[, 1], abbr_en = m[, 2], abbr_pt = m[, 3], abbr_fr = m[, 4], name_en = m[, 5], name_pt = m[, 6], name_fr = m[, 7],
             def_en = m[, 8], def_pt = m[, 9], def_fr = m[, 10], stringsAsFactors = FALSE)
})
.rec_tab <- local({
  m <- do.call(rbind, .rec_rows)
  data.frame(code = m[, 1], name_en = m[, 2], name_pt = m[, 3], name_fr = m[, 4], def_en = m[, 5], def_pt = m[, 6], def_fr = m[, 7],
             stringsAsFactors = FALSE)
})

.class_abbr <- function(code, lang = "en") {
  i <- match(code, .class_tab$code); out <- .class_tab[[paste0("abbr_", lang)]][i]; ifelse(is.na(out), code, out)
}
.class_name <- function(code, lang = "en") {
  i <- match(code, .class_tab$code); out <- .class_tab[[paste0("name_", lang)]][i]; ifelse(is.na(out), code, out)
}

# Contents of the definitions window
.defs_ui <- function(lang) {
  L <- function(en, pt, fr) switch(lang, pt = pt, fr = fr, en)
  ct <- .class_tab
  rows <- lapply(seq_len(nrow(ct)), function(i) shiny::tags$tr(
    shiny::tags$td(shiny::strong(ct[[paste0("abbr_", lang)]][i])),
    shiny::tags$td(ct[[paste0("name_", lang)]][i]), shiny::tags$td(class = "small", ct[[paste0("def_", lang)]][i])))
  rr <- lapply(seq_len(nrow(.rec_tab)), function(i) shiny::tags$tr(
    shiny::tags$td(shiny::strong(.rec_tab$code[i])),
    shiny::tags$td(.rec_tab[[paste0("name_", lang)]][i]), shiny::tags$td(class = "small", .rec_tab[[paste0("def_", lang)]][i])))
  shiny::tagList(
    shiny::h6(L("WHO classification (WHO 2009)", "Classifica\u00e7\u00e3o da OMS (OMS 2009)", "Classification de l'OMS (OMS 2009)")),
    shiny::tags$table(class = "table table-sm", shiny::tags$tbody(rows)),
    shiny::p(class = "small text-muted", L(
      "Fever: axillary temperature \u2265 37.5 \u00b0C (or as defined in the protocol). LCF and LPF together are late treatment failures. Exclusion codes (WTH, VIO, SPP, LFU) are those of the clinical template.",
      "Febre: temperatura axilar \u2265 37,5 \u00b0C (ou segundo o protocolo). FCT e FPT em conjunto s\u00e3o as falhas terap\u00eauticas tardias. Os c\u00f3digos de exclus\u00e3o (WTH, VIO, SPP, LFU) s\u00e3o os do modelo cl\u00ednico.",
      "Fi\u00e8vre : temp\u00e9rature axillaire \u2265 37,5 \u00b0C (ou selon le protocole). ECT et EPT ensemble sont les \u00e9checs th\u00e9rapeutiques tardifs. Les codes d'exclusion (WTH, VIO, SPP, LFU) sont ceux du mod\u00e8le clinique.")),
    shiny::h6(L("Classification of late treatment failures by genotyping", "Classifica\u00e7\u00e3o das falhas terap\u00eauticas tardias por genotipagem",
                "Classification des \u00e9checs th\u00e9rapeutiques tardifs par g\u00e9notypage")),
    shiny::tags$table(class = "table table-sm", shiny::tags$tbody(rr)))
}

# Contents of the MalReBay convergence and ASTER parameter windows
.conv_help_ui <- function(lang) {
  L <- function(en, pt, fr) switch(lang, pt = pt, fr = fr, en)
  li <- function(term, ...) shiny::tags$li(shiny::strong(term), ": ", L(...))
  shiny::tagList(
    shiny::p(L("MalReBay samples the posterior distribution by Markov chain Monte Carlo (MCMC). These diagnostics are computed per site (or group) on the log-likelihood of the chains and indicate whether the chains have converged and explored the posterior well enough for the probabilities to be reliable.",
               "O MalReBay amostra a distribui\u00e7\u00e3o posterior por Monte Carlo via cadeias de Markov (MCMC). Estes diagn\u00f3sticos s\u00e3o calculados por local (ou grupo) sobre a verosimilhan\u00e7a logar\u00edtmica das cadeias e indicam se as cadeias convergiram e exploraram a posterior o suficiente para que as probabilidades sejam fi\u00e1veis.",
               "MalReBay \u00e9chantillonne la distribution a posteriori par Monte Carlo par cha\u00eenes de Markov (MCMC). Ces diagnostics sont calcul\u00e9s par site (ou groupe) sur la log-vraisemblance des cha\u00eenes et indiquent si les cha\u00eenes ont converg\u00e9 et explor\u00e9 suffisamment la distribution a posteriori pour que les probabilit\u00e9s soient fiables.")),
    shiny::tags$ul(
      li("Gelman-Rubin R-hat",
         "compares the variance between chains with the variance within chains. Close to 1 means the chains agree. Good: < 1.01 (up to 1.05 is often accepted; > 1.1 means the chains have not converged). Needs at least 2 chains.",
         "compara a vari\u00e2ncia entre cadeias com a vari\u00e2ncia dentro das cadeias. Pr\u00f3ximo de 1 significa que as cadeias concordam. Bom: < 1,01 (at\u00e9 1,05 \u00e9 muitas vezes aceite; > 1,1 significa que as cadeias n\u00e3o convergiram). Requer pelo menos 2 cadeias.",
         "compare la variance entre cha\u00eenes \u00e0 la variance intra-cha\u00eene. Proche de 1 signifie que les cha\u00eenes concordent. Bon : < 1,01 (jusqu'\u00e0 1,05 est souvent accept\u00e9 ; > 1,1 signifie que les cha\u00eenes n'ont pas converg\u00e9). N\u00e9cessite au moins 2 cha\u00eenes."),
      li("Rank R-hat",
         "a more robust R-hat computed on rank-normalised draws (Vehtari et al. 2021). Good: < 1.01.",
         "um R-hat mais robusto calculado sobre amostras normalizadas por postos (Vehtari et al. 2021). Bom: < 1,01.",
         "un R-hat plus robuste calcul\u00e9 sur des tirages normalis\u00e9s par rangs (Vehtari et al. 2021). Bon : < 1,01."),
      li("ESS (bulk)",
         "effective sample size for the centre of the distribution: how many independent draws the autocorrelated chains are worth. Good: > 400 in total (about 100 per chain).",
         "tamanho efetivo da amostra para o centro da distribui\u00e7\u00e3o: a quantas amostras independentes equivalem as cadeias autocorrelacionadas. Bom: > 400 no total (cerca de 100 por cadeia).",
         "taille d'\u00e9chantillon effective pour le centre de la distribution : \u00e0 combien de tirages ind\u00e9pendants \u00e9quivalent les cha\u00eenes autocorr\u00e9l\u00e9es. Bon : > 400 au total (environ 100 par cha\u00eene)."),
      li("ESS (tail)",
         "effective sample size for the tails (5% and 95% quantiles), relevant for credible intervals. Good: > 400.",
         "tamanho efetivo da amostra para as caudas (quantis 5% e 95%), relevante para os intervalos de credibilidade. Bom: > 400.",
         "taille d'\u00e9chantillon effective pour les queues (quantiles 5 % et 95 %), importante pour les intervalles de cr\u00e9dibilit\u00e9. Bon : > 400."),
      li("ESS",
         "classical effective sample size of the pooled chains. Good: > 400.",
         "tamanho efetivo da amostra cl\u00e1ssico das cadeias combinadas. Bom: > 400.",
         "taille d'\u00e9chantillon effective classique des cha\u00eenes combin\u00e9es. Bon : > 400.")),
    shiny::p(L("Values outside these ranges are shown in red. To improve them, increase the iterations, the number of chains or the burn-in fraction (Settings, MalReBay) and run MalReBay again.",
               "Os valores fora destes intervalos aparecem a vermelho. Para os melhorar, aumente as itera\u00e7\u00f5es, o n\u00famero de cadeias ou a fra\u00e7\u00e3o de aquecimento (Par\u00e2metros, MalReBay) e execute o MalReBay de novo.",
               "Les valeurs hors de ces plages sont affich\u00e9es en rouge. Pour les am\u00e9liorer, augmentez les it\u00e9rations, le nombre de cha\u00eenes ou la fraction de chauffe (Param\u00e8tres, MalReBay) et relancez MalReBay.")))
}

.aster_help_ui <- function(lang) {
  L <- function(en, pt, fr) switch(lang, pt = pt, fr = fr, en)
  li <- function(term, ...) shiny::tags$li(shiny::strong(term), ": ", L(...))
  shiny::tagList(shiny::tags$ul(
    li(.ui("col_n_d0", lang),
       "day 0 samples used to estimate complexity of infection, allele frequencies and background relatedness in this group.",
       "amostras do dia 0 usadas para estimar a complexidade da infec\u00e7\u00e3o, as frequ\u00eancias al\u00e9licas e o parentesco de fundo neste grupo.",
       "\u00e9chantillons du jour 0 utilis\u00e9s pour estimer la complexit\u00e9 de l'infection, les fr\u00e9quences all\u00e9liques et l'apparentement de fond dans ce groupe."),
    li(.ui("col_new_added", lang),
       "recurrence samples that are clear new infections (no locus matching day 0), added to the allele frequency estimation when there are few day 0 samples (Settings, ASTER).",
       "amostras de recorr\u00eancia que s\u00e3o novas infec\u00e7\u00f5es claras (nenhum locus coincide com o dia 0), adicionadas \u00e0 estimativa das frequ\u00eancias al\u00e9licas quando h\u00e1 poucas amostras do dia 0 (Par\u00e2metros, ASTER).",
       "\u00e9chantillons de r\u00e9currence qui sont des nouvelles infections \u00e9videntes (aucun locus identique au jour 0), ajout\u00e9s \u00e0 l'estimation des fr\u00e9quences all\u00e9liques lorsqu'il y a peu d'\u00e9chantillons du jour 0 (Param\u00e8tres, ASTER)."),
    li(.ui("col_coi", lang),
       "mean complexity of infection (number of distinct clones) at day 0, estimated with dcifer. Higher COI makes chance allele sharing between day 0 and recurrence more likely.",
       "complexidade m\u00e9dia da infec\u00e7\u00e3o (n\u00famero de clones distintos) no dia 0, estimada com o dcifer. Uma COI mais alta torna mais prov\u00e1vel a partilha de alelos por acaso entre o dia 0 e a recorr\u00eancia.",
       "complexit\u00e9 moyenne de l'infection (nombre de clones distincts) au jour 0, estim\u00e9e avec dcifer. Une COI plus \u00e9lev\u00e9e rend plus probable le partage fortuit d'all\u00e8les entre le jour 0 et la r\u00e9currence."),
    li(.ui("col_rbg", lang),
       "average relatedness (identity by descent) between unrelated infections in the population. ASTER uses it so that related but different parasites are not taken for recrudescences. 0 means unrelated, or that it could not be estimated (for example with very few loci).",
       "parentesco m\u00e9dio (identidade por descend\u00eancia) entre infec\u00e7\u00f5es n\u00e3o relacionadas na popula\u00e7\u00e3o. O ASTER usa-o para que parasitas aparentados mas diferentes n\u00e3o sejam tomados por recrudesc\u00eancias. 0 significa n\u00e3o aparentados, ou que n\u00e3o foi poss\u00edvel estim\u00e1-lo (por exemplo com muito poucos loci).",
       "apparentement moyen (identit\u00e9 par descendance) entre infections non li\u00e9es dans la population. ASTER l'utilise pour que des parasites apparent\u00e9s mais diff\u00e9rents ne soient pas pris pour des recrudescences. 0 signifie non apparent\u00e9s, ou qu'il n'a pas pu \u00eatre estim\u00e9 (par exemple avec tr\u00e8s peu de loci).")))
}
