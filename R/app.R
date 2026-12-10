# Shiny application.

#' Launch the TES efficacy app
#' @param ... passed to [shiny::shinyApp()] options (e.g. `launch.browser = TRUE`)
#' @export
run_app <- function(...) {
  if (!l10n_info()$`UTF-8`) suppressWarnings(try(Sys.setlocale("LC_CTYPE", "C.UTF-8"), silent = TRUE))
  shiny::shinyApp(ui = app_ui(), server = app_server, options = list(...))
}

.num_in <- function(id, label, value, ...) shiny::numericInput(id, label, value, width = "100%", ...)

# radio buttons / checkboxes whose choice labels follow the interface language
.radio <- function(id, label, keys, values, ...) shiny::radioButtons(id, label, choiceNames = lapply(keys, .t), choiceValues = values, ...)
.dl <- function(id, key, ...) shiny::downloadButton(id, .t(key), ...)
.file <- function(id, key, accept) shiny::fileInput(id, .t(key), accept = accept, buttonLabel = .t("browse"), placeholder = .ui("no_file"))
.hdr <- function(key, link_id = NULL, link_key = NULL, extra = NULL)
  bslib::card_header(shiny::div(class = "d-flex justify-content-between align-items-center gap-2", .t(key),
    shiny::div(class = "d-flex gap-2 align-items-center",
               if (!is.null(link_id)) shiny::actionLink(link_id, shiny::tagList(shiny::icon("circle-info"), " ", .t(link_key))), extra)))

app_ui <- function() {
  s <- default_settings()
  bslib::page_navbar(
    title = "TES efficacy",
    fillable = FALSE,
    theme = bslib::bs_theme(bootswatch = "flatly", base_font = bslib::font_collection("Arial", "sans-serif")),
    id = "nav",
    header = shiny::tags$head(shiny::tags$script(shiny::HTML(.ui_js)),
                              shiny::tags$style(shiny::HTML("#ui_lang .form-check-label{color:#fff} #ui_lang{margin:0} #ui_lang .shiny-options-group{margin-top:6px}"))),
    # ---------------------------------------------------------------- Data
    bslib::nav_panel(
      .t("nav_data"), value = "data",
      bslib::layout_columns(
        col_widths = c(4, 8),
        bslib::card(
          bslib::card_header(.t("templates")),
          .dl("tpl_clin", "tpl_clin", class = "btn-sm mb-1"),
          .dl("tpl_geno", "tpl_geno", class = "btn-sm mb-1"),
          .dl("tpl_conc", "tpl_conc", class = "btn-sm mb-1"),
          .dl("tpl_drugs", "tpl_drugs", class = "btn-sm mb-1"),
          .dl("tpl_samples", "tpl_samples", class = "btn-sm mb-1"),
          shiny::helpText(.t("tpl_help"))
        ),
        bslib::card(
          bslib::card_header(.t("upload")),
          shiny::helpText(.t("upload_help")),
          bslib::layout_columns(fill = FALSE, col_widths = c(6, 6),
            .file("f_clin", "f_clin", c(".xlsx", ".xls", ".csv")),
            .file("f_geno", "f_geno", c(".xlsx", ".xls", ".csv", ".txt", ".tsv")),
            .file("f_conc", "f_conc", c(".xlsx", ".xls", ".csv")),
            .file("f_drugs", "f_drugs", ".xlsx"),
            .file("f_samples", "f_samples", c(".xlsx", ".xls", ".csv", ".txt", ".tsv")),
            shiny::radioButtons("amp_col", .t("amp_col"), c("pseudocigar_masked", "asv_masked", "asv"), inline = TRUE)
          ),
          shiny::div(
            shiny::actionButton("load", .t("load"), class = "btn-primary"),
            shiny::actionButton("load_example", .t("load_example"), class = "btn-outline-secondary")
          )
        )
      ),
      bslib::layout_columns(
        col_widths = c(5, 7),
        bslib::card(.hdr("summary", "show_defs", "definitions"),
                    shiny::div(shiny::uiOutput("data_summary"), DT::DTOutput("who_counts"), shiny::uiOutput("class_legend"))),
        bslib::card(bslib::card_header(.t("data_checks")), DT::DTOutput("issues"))
      )
    ),
    # ---------------------------------------------------------------- Settings
    bslib::nav_panel(
      .t("nav_settings"), value = "settings",
      bslib::layout_columns(
        col_widths = c(4, 4, 4),
        shiny::div(
          bslib::card(
            bslib::card_header(.t("efficacy")),
            shiny::radioButtons("output_lang", .t("output_lang"),
                                setNames(c("en", "pt"), c("English", "Portugu\u00eas")), inline = TRUE),
            shiny::helpText(class = "mt-n2", .t("output_lang_help")),
            .num_in("early_day", .t("early_day"), s$early_day, min = 4, max = 14),
            .radio("ind", .t("ind"), c("ind_excl", "ind_cens"), c("exclude", "censor")),
            shiny::selectInput("primary_method", .t("primary_method"), c("WHO 2/3" = "who_2of3", "WHO 3/3" = "who_3of3")),
            .num_in("prob_threshold", .t("prob_threshold"), s$prob_threshold, min = 0, max = 1, step = 0.05),
            .num_in("n_draws", .t("n_draws"), s$n_draws, min = 100, step = 100)
          ),
          bslib::card(
            bslib::card_header(.t("plaus")),
            shiny::helpText(.t("plaus_help")),
            bslib::layout_columns(fill = FALSE, col_widths = c(6, 6),
              .num_in("hb_min", "Hb min (g/dL)", s$limits$hb_min),
              .num_in("hb_max", "Hb max (g/dL)", s$limits$hb_max),
              .num_in("waz_min", .t("waz_min"), s$limits$waz_min),
              .num_in("waz_max", .t("waz_max"), s$limits$waz_max),
              .num_in("wt_min10", .t("wt_min10"), s$limits$weight_min_over10),
              .num_in("wt_max10", .t("wt_max10"), s$limits$weight_max_over10)),
            shiny::actionLink("show_outliers", shiny::tagList(shiny::icon("chart-column"), " ", .t("show_outliers")))
          )
        ),
        bslib::card(
          bslib::card_header(.t("genotyping")),
          .radio("group", .t("group"), c("per_site", "per_arm", "pooled"), c("site", "arm", "pooled"), inline = TRUE),
          .radio("tol_source", .t("tol_source"), c("tol_table", "tol_override"), c("table", "override")),
          bslib::layout_columns(fill = FALSE, col_widths = c(6, 6),
            .num_in("tol_msp", "msp1/msp2/glurp (bp)", 2, min = 0, step = 1),
            .num_in("tol_micro", .t("tol_micro"), 3, min = 0, step = 1)),
          .radio("allele_matching", .t("allele_matching"), c("match_auto", "match_exact", "match_tol"), c("auto", "exact", "tolerance")),
          shiny::div(DT::DTOutput("markers_tab")),
          shiny::h6(.t("many_loci")),
          bslib::layout_columns(fill = FALSE, col_widths = c(4, 4, 4),
            .num_in("match_strict", .t("strict_pct"), s$match_strict_pct, min = 50, max = 100, step = 1),
            .num_in("match_loose", .t("loose_pct"), s$match_loose_pct, min = 50, max = 100, step = 1),
            .num_in("match_min_typed", .t("min_typed_pct"), s$match_min_typed_pct, min = 0, max = 100, step = 5)),
          shiny::h6("MalReBay (MCMC)"),
          bslib::layout_columns(fill = FALSE, col_widths = c(6, 6),
            .num_in("mcmc_chains", .t("chains"), s$mcmc$n_chains, min = 1),
            .num_in("mcmc_iter", .t("iterations"), s$mcmc$iter, min = 200, step = 100),
            .num_in("mcmc_burn", .t("burnin"), s$mcmc$burn_in_frac, min = 0.1, max = 0.9, step = 0.05),
            .num_in("mcmc_seed", .t("seed"), s$mcmc$random_seed)),
          shiny::h6("ASTER"),
          shiny::textInput("pdet_breaks", .t("pdet_breaks"), paste(s$pdet$breaks, collapse = ", ")),
          shiny::textInput("pdet_pmiss", .t("pdet_pmiss"), paste(s$pdet$pmiss, collapse = ", ")),
          bslib::layout_columns(fill = FALSE, col_widths = c(6, 6),
            .num_in("aster_prior", .t("aster_prior"), s$aster_prior, min = 0.01, max = 0.99, step = 0.05),
            .radio("aster_post", .t("posterior"), c("empirical", "fixed_prior"), c("empirical", "user"))),
          bslib::layout_columns(fill = FALSE, col_widths = c(6, 6),
            .radio("aster_add_new", .t("add_new"), c("add_auto", "always", "never"), c("auto", "always", "never")),
            .num_in("aster_min_d0", .t("min_d0"), s$aster_min_d0, min = 0, step = 5)),
          bslib::layout_columns(fill = FALSE, col_widths = c(6, 6),
            .radio("aster_binning", .t("aster_binning"), c("bin_pairwise", "bin_chained"), c("pairwise", "chained")),
            .radio("aster_coi", .t("aster_coi"), c("coi_second", "coi_highest"), c("second", "highest")))
        ),
        bslib::card(
          bslib::card_header(.t("tpl_conc")),
          shiny::selectInput("conc_drug", .t("conc_drug"), choices = default_drugs()$drug,
                             selected = s$conc_drug, multiple = TRUE),
          bslib::layout_columns(fill = FALSE, col_widths = c(6, 6),
            shiny::textInput("conc_name", .t("analyte"), s$conc_name),
            shiny::textInput("conc_unit", .t("unit"), s$conc_unit),
            .num_in("conc_thr", .t("conc_thr"), s$conc_threshold, step = 0.05),
            .num_in("conc_lloq", .t("conc_lloq"), NA, step = 0.001)),
          shiny::checkboxGroupInput("conc_covs", .t("conc_covs"),
                                    choiceNames = lapply(c("cov_dose", "cov_waz", "cov_age", "cov_sex"), .t),
                                    choiceValues = c("dose", "waz", "age", "sex"),
                                    selected = s$conc_covariates, inline = TRUE),
          .radio("conc_pop", .t("conc_pop"), c("pop_acpr", "pop_all"), c("acpr", "all"), inline = TRUE)
        )
      )
    ),
    # ---------------------------------------------------------------- Classification
    bslib::nav_panel(
      .t("nav_rec"), value = "recurrences",
      bslib::layout_columns(
        col_widths = c(4, 8),
        bslib::card(
          bslib::card_header(.t("run_classifiers")),
          shiny::uiOutput("avail"),
          shiny::actionButton("run_mr", .t("run_mr"), class = "btn-primary mb-2"),
          shiny::actionButton("run_ast", .t("run_ast"), class = "btn-primary mb-2"),
          shiny::uiOutput("run_status"),
          shiny::helpText(.t("rec_help"))
        ),
        bslib::card(.hdr("concordance", "show_defs2", "definitions"), DT::DTOutput("concord"))
      ),
      bslib::card(bslib::card_header(.t("ltf")), DT::DTOutput("rec_table"), full_screen = TRUE),
      bslib::layout_columns(
        col_widths = c(7, 5),
        bslib::card(.hdr("prob_title", extra = shiny::tagList(.dl("fig_prob_pdf", "PDF", class = "btn-sm"), .dl("fig_prob_png", "PNG", class = "btn-sm"))),
                    shiny::plotOutput("prob_plot", height = "650px"), full_screen = TRUE),
        shiny::div(
          bslib::card(.hdr("mr_conv", "help_conv", "what"), DT::DTOutput("mr_conv")),
          bslib::card(.hdr("aster_params", "help_aster", "what"), DT::DTOutput("aster_params")))
      )
    ),
    # ---------------------------------------------------------------- Results
    bslib::nav_panel(
      .t("nav_results"), value = "results",
      bslib::navset_card_tab(
        bslib::nav_panel(.t("tables"),
                         shiny::div(class = "d-flex gap-2 align-items-end",
                                    shiny::selectInput("tab_id", NULL, choices = NULL, width = "50%"),
                                    .dl("tab_xlsx", "Excel", class = "btn-sm mb-3"),
                                    .dl("tab_docx", "Word", class = "btn-sm mb-3"),
                                    .dl("tab_pdf", "PDF", class = "btn-sm mb-3"),
                                    .dl("tab_png", "PNG", class = "btn-sm mb-3"),
                                    shiny::div(class = "mb-2", .radio("img_width", .t("img_width"), c("img_portrait", "img_landscape"),
                                                                      c("6.5", "9"), inline = TRUE))),
                         shiny::conditionalPanel("input.tab_id == 't1'", class = "border rounded p-2 mb-2",
                           shiny::checkboxGroupInput("t1_rows", .t("t1_rows"), inline = TRUE, selected = c("LFU", "WTH", "VIO", "SPP"),
                             choiceNames = list("LFU", "WTH", "VIO", "SPP"), choiceValues = c("LFU", "WTH", "VIO", "SPP")),
                           shiny::checkboxGroupInput("t1_group", .t("t1_group"), inline = TRUE, selected = character(),
                             choiceNames = list("LFU", "WTH", "VIO", "SPP"), choiceValues = c("LFU", "WTH", "VIO", "SPP")),
                           shiny::helpText(class = "mb-0", .t("t1_help"))),
                         shiny::conditionalPanel("input.tab_id == 't3'", class = "border rounded p-2 mb-2",
                           shiny::checkboxGroupInput("t3_days", .t("t3_days"), inline = TRUE, selected = c("2", "3"),
                             choiceNames = list("1", "2", "3"), choiceValues = c("1", "2", "3"))),
                         shiny::uiOutput("tab_html")),
        bslib::nav_panel(.t("eff_by_method"),
                         shiny::div(class = "d-flex gap-2",
                                    shiny::radioButtons("forest_an", NULL, choiceNames = list("Kaplan-Meier", .t("per_protocol")),
                                                        choiceValues = c("KM", "PP"), inline = TRUE),
                                    .dl("fig_forest_pdf", "PDF", class = "btn-sm"),
                                    .dl("fig_forest_png", "PNG", class = "btn-sm")),
                         shiny::plotOutput("forest", height = "600px")),
        bslib::nav_panel(.t("km_curves"),
                         shiny::div(class = "d-flex gap-3",
                                    shiny::selectInput("km_method", .t("method"), c("Uncorrected" = "uncorrected")),
                                    .radio("km_outcome", .t("outcome"), c("any_failure", "clin_failure"), c("any", "clinical"), inline = TRUE),
                                    .dl("fig_km_pdf", "PDF", class = "btn-sm"),
                                    .dl("fig_km_png", "PNG", class = "btn-sm")),
                         shiny::plotOutput("km", height = "550px")),
        bslib::nav_panel(.t("drug_conc"),
                         shiny::div(class = "d-flex gap-2",
                                    .radio("conc_by", NULL, c("by_outcome", "by_geno_outcome", "acpr_by_site"), c("outcome", "outcome_geno", "site"), inline = TRUE),
                                    .dl("fig_conc_pdf", "PDF", class = "btn-sm"),
                                    .dl("fig_conc_png", "PNG", class = "btn-sm")),
                         shiny::plotOutput("conc_plot", height = "450px"),
                         shiny::div(class = "d-flex gap-2", shiny::h6(.t("fail_vs_conc")),
                                    .dl("fig_cf_pdf", "PDF", class = "btn-sm"),
                                    .dl("fig_cf_png", "PNG", class = "btn-sm")),
                         shiny::plotOutput("cf_plot", height = "320px"))
      )
    ),
    # ---------------------------------------------------------------- Download
    bslib::nav_panel(
      .t("nav_download"), value = "download",
      bslib::card(
        bslib::card_header(.t("downloads")),
        shiny::textInput("rep_title", .t("rep_title"), "", width = "60%"),
        shiny::div(class = "d-flex flex-wrap gap-2",
                   .dl("dl_html", "dl_html"), .dl("dl_docx", "dl_docx"), .dl("dl_xlsx", "dl_xlsx"),
                   .dl("dl_figs", "dl_figs"), .dl("dl_tables_docx", "dl_tables_docx"),
                   .dl("dl_patients", "dl_patients"), .dl("dl_rds", "dl_rds")),
        shiny::helpText(.t("rds_help"))
      ),
      bslib::card(
        bslib::card_header(.t("supp_file")),
        shiny::helpText(.t("supp_help")),
        shiny::checkboxGroupInput("supp_sections", .t("supp_sections"), inline = TRUE,
                                  choiceNames = lapply(paste0("supp_", supplementary_sections()), .t),
                                  choiceValues = supplementary_sections(),
                                  selected = setdiff(supplementary_sections(), "main")),
        shiny::div(class = "d-flex flex-wrap gap-2", .dl("dl_supp_docx", "dl_supp_docx"), .dl("dl_supp_pdf", "dl_supp_pdf"))
      )
    ),
    bslib::nav_spacer(),
    bslib::nav_item(shiny::radioButtons("ui_lang", NULL, c(EN = "en", PT = "pt", FR = "fr"), inline = TRUE))
  )
}

app_server <- function(input, output, session) {
  rv <- shiny::reactiveValues(clin = NULL, geno = NULL, conc = NULL, drugs = default_drugs(),
                              bands = default_dosing_bands(), mr = NULL, mr_key = NULL,
                              ast = NULL, ast_key = NULL, log = NULL)

  # ---- interface language
  lang <- shiny::reactive(if (is.null(input$ui_lang) || !input$ui_lang %in% .ui_langs) "en" else input$ui_lang)
  U <- function(key, ...) .ui(key, lang(), ...)
  shiny::observeEvent(lang(), {
    session$sendCustomMessage("tes-i18n", .ui_message(lang()))
    if (lang() %in% c("en", "pt")) shiny::updateRadioButtons(session, "output_lang", selected = lang())
  })

  # ---- templates: always in the interface language
  tpl <- function(type) shiny::downloadHandler(
    filename = function() paste0("TES_template_", type, "_", lang(), ".xlsx"),
    content = function(file) write_template(type, file, lang()))
  output$tpl_clin <- tpl("clinical"); output$tpl_geno <- tpl("genotypes")
  output$tpl_conc <- tpl("concentration"); output$tpl_drugs <- tpl("drugs"); output$tpl_samples <- tpl("ampseq_samples")

  # ---- loading
  shiny::observeEvent(input$load, {
    shiny::req(input$f_clin)
    res <- tryCatch({
      if (!is.null(input$f_drugs)) { d <- read_drugs(input$f_drugs$datapath); rv$drugs <- d$drugs; rv$bands <- d$bands }
      cl <- clinical_from_df(.read_any(input$f_clin$datapath), rv$drugs, file = input$f_clin$name)
      ids <- cl$data$id
      ge <- if (!is.null(input$f_geno)) {
        graw <- .read_any(input$f_geno$datapath)
        if (is_ampseq_alleles(graw)) {
          if (is.null(input$f_samples)) stop(U("amp_need_sheet"))
          conv <- ampseq_to_long(graw, .read_any(input$f_samples$datapath), input$amp_col, lang = cl$lang, file = input$f_geno$name)
          if (is.null(conv$data)) list(samples = NULL, alleles = NULL, issues = conv$issues) else {
            g <- genotypes_from_df(conv$data, default_markers(), ids, lang = cl$lang, file = input$f_geno$name)
            g$issues <- rbind(conv$issues, g$issues); g
          }
        } else {
          mk <- merge_markers(default_markers(), read_markers_sheet(input$f_geno$datapath))
          genotypes_from_df(graw, mk, ids, file = input$f_geno$name)
        }
      }
      lu <- if (!is.null(input$f_conc)) concentration_from_df(.read_any(input$f_conc$datapath), ids, file = input$f_conc$name)
      list(cl = cl, ge = ge, lu = lu)
    }, error = function(e) { shiny::showNotification(paste(U("read_fail"), conditionMessage(e)), type = "error", duration = NULL); NULL })
    if (is.null(res)) return()
    rv$clin <- res$cl; rv$geno <- res$ge; rv$conc <- res$lu
    shiny::updateSelectInput(session, "conc_drug", choices = rv$drugs$drug,
                             selected = intersect(input$conc_drug, rv$drugs$drug))
    rv$mr <- NULL; rv$ast <- NULL
    shiny::showNotification(U("data_loaded"), type = "message")
  })

  load_example <- function() {
    s <- simulate_tes(80, seed = 2)
    rv$drugs <- default_drugs(); rv$bands <- default_dosing_bands()
    rv$clin <- clinical_from_df(s$clinical, rv$drugs, file = "example")
    rv$geno <- genotypes_from_df(s$genotypes, default_markers(), rv$clin$data$id, file = "example")
    rv$conc <- concentration_from_df(s$concentration, rv$clin$data$id, file = "example")
    rv$mr <- NULL; rv$ast <- NULL
    shiny::showNotification(U("example_loaded"), type = "message")
  }
  shiny::observeEvent(input$load_example, load_example())
  # URL option: ?example=1 loads the simulated example
  shiny::observe({
    q <- shiny::parseQueryString(session$clientData$url_search)
    if (!is.null(q$lang) && q$lang %in% .ui_langs) shiny::updateRadioButtons(session, "ui_lang", selected = q$lang)
    if (identical(q$example, "1")) load_example()
  }) |> shiny::bindEvent(session$clientData$url_search, once = TRUE)

  # ---- settings
  markers <- shiny::reactive({
    m <- if (!is.null(rv$geno$markers)) rv$geno$markers else default_markers()
    if (identical(input$tol_source, "override")) {
      m$tolerance_bp[m$binning_method == "msp_glurp"] <- input$tol_msp
      m$tolerance_bp[m$binning_method == "microsatellite"] <- input$tol_micro
    }
    m
  })
  shiny::observeEvent(input$show_outliers, {
    shiny::showModal(shiny::modalDialog(
      title = U("outlier_title"), size = "xl", easyClose = TRUE, footer = shiny::modalButton(U("close")),
      DT::DTOutput("outlier_sum"), shiny::plotOutput("outlier_plot", height = "320px"),
      shiny::h6(U("outlier_patients")), DT::DTOutput("outlier_list")))
  })
  show_defs <- function() shiny::showModal(shiny::modalDialog(
    title = U("definitions"), size = "l", easyClose = TRUE, footer = shiny::modalButton(U("close")), .defs_ui(lang())))
  shiny::observeEvent(input$show_defs, show_defs())
  shiny::observeEvent(input$show_defs2, show_defs())
  shiny::observeEvent(input$help_conv, shiny::showModal(shiny::modalDialog(
    title = U("mr_conv"), size = "l", easyClose = TRUE, footer = shiny::modalButton(U("close")), .conv_help_ui(lang()))))
  shiny::observeEvent(input$help_aster, shiny::showModal(shiny::modalDialog(
    title = U("aster_params"), size = "l", easyClose = TRUE, footer = shiny::modalButton(U("close")), .aster_help_ui(lang()))))
  output$outlier_sum <- DT::renderDT({ p <- prep(); shiny::req(p)
    os <- outlier_summary(p$base, p$settings$limits); os$variable <- U(os$variable)
    DT::datatable(fillContainer = FALSE, os, rownames = FALSE, options = list(language = .dt_lang(lang()), dom = "t"),
                  colnames = U(c("os_variable", "os_lower", "os_upper", "os_checked", "os_excl_low", "os_excl_high", "os_range", "os_pct"))) })
  output$outlier_plot <- shiny::renderPlot({ p <- prep(); shiny::req(p); plot_outliers(p$base, p$settings$limits, p$settings$output_lang) })
  output$outlier_list <- DT::renderDT({ p <- prep(); shiny::req(p)
    DT::datatable(fillContainer = FALSE, outlier_list(p$base), rownames = FALSE, options = list(language = .dt_lang(lang()), dom = "tp", pageLength = 10),
                  colnames = U(c("col_patient", "col_age", "col_sex", "col_weight", "col_waz", "col_hb", "col_weight_flag", "col_hb_flag"))) })
  output$markers_tab <- DT::renderDT({
    m <- markers()
    if (!is.null(rv$geno$alleles)) m <- m[m$marker %in% unique(rv$geno$alleles$marker), ]
    DT::datatable(fillContainer = FALSE, m, rownames = FALSE, options = list(language = .dt_lang(lang()), dom = "t", pageLength = 100))
  })
  parse_vec <- function(x) suppressWarnings(as.numeric(trimws(strsplit(x, ",")[[1]])))
  settings <- shiny::reactive({
    s <- default_settings()
    s$early_day <- input$early_day; s$ind <- input$ind; s$group <- input$group
    for (k in c("match_strict", "match_loose", "match_min_typed")) if (!is.null(input[[k]]) && !is.na(input[[k]]))
      s[[paste0(k, "_pct")]] <- input[[k]]
    if (!is.null(input$output_lang)) s$output_lang <- input$output_lang
    s$n_draws <- input$n_draws; s$primary_method <- input$primary_method
    s$prob_threshold <- input$prob_threshold
    s$limits <- list(hb_min = input$hb_min, hb_max = input$hb_max, waz_min = input$waz_min, waz_max = input$waz_max,
                     weight_min_over10 = input$wt_min10, weight_max_over10 = input$wt_max10)
    s$mcmc <- list(n_chains = input$mcmc_chains, iter = input$mcmc_iter, burn_in_frac = input$mcmc_burn,
                   random_seed = input$mcmc_seed, adapt_delta = 0.85)
    br <- parse_vec(input$pdet_breaks); pm <- parse_vec(input$pdet_pmiss)
    if (length(br) == length(pm) + 1 && !anyNA(br) && !anyNA(pm)) s$pdet <- list(breaks = br, pmiss = pm)
    s$aster_prior <- input$aster_prior; s$aster_posterior <- input$aster_post
    if (!is.null(input$aster_add_new)) s$aster_add_new <- input$aster_add_new
    if (!is.null(input$allele_matching)) s$allele_matching <- input$allele_matching
    if (!is.null(input$aster_binning)) s$aster_binning <- input$aster_binning
    if (!is.null(input$aster_coi)) s$aster_coi <- input$aster_coi
    if (!is.null(input$aster_min_d0) && !is.na(input$aster_min_d0)) s$aster_min_d0 <- input$aster_min_d0
    s$conc_drug <- input$conc_drug; s$conc_name <- input$conc_name; s$conc_unit <- input$conc_unit
    s$conc_threshold <- if (is.na(input$conc_thr)) NA else input$conc_thr
    s$conc_lloq <- if (is.na(input$conc_lloq)) NA else input$conc_lloq
    s$conc_covariates <- if (is.null(input$conc_covs)) character() else input$conc_covs
    s$conc_mvr_pop <- if (is.null(input$conc_pop)) "acpr" else input$conc_pop
    s
  })

  prep <- shiny::reactive({
    shiny::req(rv$clin)
    if (is.null(rv$clin$data) || any(rv$clin$issues$level == "error")) return(NULL)
    geno <- rv$geno
    if (!is.null(geno) && any(geno$issues$level == "error")) geno <- NULL
    prepare_tes(rv$clin, geno, rv$conc, rv$drugs, rv$bands, markers(), settings())
  })

  # keys: classifier results are reused only if their inputs did not change
  mr_key <- shiny::reactive({ p <- prep(); shiny::req(p)
    paste(deparse(list(p$pairs, markers(), settings()[c("group", "mcmc", "early_day")])), collapse = "") })
  ast_key <- shiny::reactive({ p <- prep(); shiny::req(p)
    paste(deparse(list(p$pairs, markers(), attr(p$match, "thresholds"), settings()[c("group", "pdet", "aster_prior", "aster_posterior", "early_day",
                                                         "aster_add_new", "aster_min_d0", "allele_matching", "aster_binning", "aster_coi")])), collapse = "") })
  output$aster_params <- DT::renderDT({
    shiny::req(rv$ast$params)
    pr <- rv$ast$params
    d <- data.frame(g = names(pr), n0 = sapply(pr, `[[`, "n_day0"),
                    nn = sapply(pr, `[[`, "n_new_infections_added"),
                    coi = round(sapply(pr, `[[`, "mean_coi_day0"), 2),
                    rbg = round(sapply(pr, `[[`, "rbg"), 3))
    DT::datatable(fillContainer = FALSE, d, rownames = FALSE, options = list(language = .dt_lang(lang()), dom = "t"),
                  colnames = U(c("col_group", "col_n_d0", "col_new_added", "col_coi", "col_rbg")))
  })

  # table display options only rebuild the tables, not the efficacy estimates
  res <- shiny::reactive({
    r <- res_core()
    r$settings$t1_rows <- if (is.null(input$t1_rows)) character() else input$t1_rows
    r$settings$t1_group <- if (is.null(input$t1_group)) character() else input$t1_group
    r$settings$t3_days <- if (is.null(input$t3_days)) c(2, 3) else as.numeric(input$t3_days)
    r$tables <- build_tables(r)
    r
  })
  res_core <- shiny::reactive({
    p <- prep(); shiny::req(p)
    if (!is.null(rv$mr) && identical(rv$mr_key, mr_key())) p$malrebay <- rv$mr
    if (!is.null(rv$ast) && identical(rv$ast_key, ast_key())) p$aster <- rv$ast
    shiny::withProgress(message = shiny::isolate(U("computing")), value = 0.5, finalize_tes(p))
  })

  shiny::observe({
    r <- res()
    ml <- method_labels(r)
    ch <- setNames(c("who_2of3", "who_3of3"), ml[c("who_2of3", "who_3of3")])
    if (!is.null(r$malrebay)) ch <- c(ch, "MalReBay" = "malrebay")
    if (!is.null(r$aster)) ch <- c(ch, "ASTER" = "aster")
    sel <- if (shiny::isolate(input$primary_method) %in% ch) shiny::isolate(input$primary_method) else ch[[1]]
    shiny::updateSelectInput(session, "primary_method", choices = ch, selected = sel)
    km_ch <- c(setNames("uncorrected", U("uncorrected")), setNames(names(r$methods), vapply(r$methods, `[[`, "", "label")))
    shiny::updateSelectInput(session, "km_method", choices = km_ch, selected = shiny::isolate(input$km_method))
    tabs <- setNames(names(r$tables), vapply(r$tables, `[[`, "", "title"))
    shiny::updateSelectInput(session, "tab_id", choices = tabs, selected = if (shiny::isolate(input$tab_id) %in% tabs) shiny::isolate(input$tab_id) else tabs[[1]])
  })

  # ---- data tab outputs
  all_issues <- shiny::reactive({
    p <- tryCatch(prep(), error = function(e) NULL)
    if (!is.null(p)) return(p$issues)
    rbind(if (!is.null(rv$clin)) rv$clin$issues, if (!is.null(rv$geno)) rv$geno$issues, if (!is.null(rv$conc)) rv$conc$issues)
  })
  output$issues <- DT::renderDT({
    i <- all_issues(); shiny::req(i)
    lv <- c("error", "warning", "info")
    i$level <- U(i$level); i$row <- as.character(i$row)
    DT::datatable(fillContainer = FALSE, i, rownames = FALSE, filter = "top", options = list(language = .dt_lang(lang()), pageLength = 10, scrollX = TRUE),
                  colnames = U(c("col_level", "col_file", "col_row", "col_patient", "col_column", "col_message"))) |>
      DT::formatStyle(1, color = DT::styleEqual(U(lv), c("#8C1C1C", "#9A6700", "#555555")), fontWeight = "bold")
  })
  output$data_summary <- shiny::renderUI({
    shiny::req(rv$clin)
    i <- all_issues()
    ne <- sum(i$level == "error"); nw <- sum(i$level == "warning")
    p <- prep()
    msg <- if (ne) shiny::div(class = "text-danger fw-bold", U("n_errors", ne)) else NULL
    if (is.null(p)) return(shiny::tagList(msg, shiny::p(U("no_analysis"))))
    np <- sum(p$pairs$status == "paired")
    tb <- table(p$pairs$status[p$pairs$status != "paired"])
    shiny::tagList(msg,
      shiny::p(U("data_line", nrow(p$clin), length(unique(p$who$arm)), sum(p$who$who_class %in% c("LCF", "LPF")), np, nw)),
      if (nrow(p$pairs) && np < nrow(p$pairs)) shiny::p(class = "text-muted",
        U("not_paired"), " ", paste(U(names(tb)), tb, sep = ": ", collapse = "; ")))
  })
  output$who_counts <- DT::renderDT({
    p <- prep(); shiny::req(p)
    tb <- as.data.frame.matrix(table(p$who$arm, factor(p$who$who_class,
                                                       levels = c("ACPR", "ETF", "LCF", "LPF", "LFU", "WTH", "VIO", "SPP", "Unclassified"))))
    tb <- tb[, colSums(tb) > 0, drop = FALSE]
    hdr <- .class_abbr(names(tb), lang())
    tips <- .class_name(names(tb), lang())
    cont <- htmltools::withTags(table(thead(tr(th(U("col_arm")), lapply(seq_along(hdr), function(k) th(title = tips[k], hdr[k]))))))
    DT::datatable(fillContainer = FALSE, cbind(arm = rownames(tb), tb), rownames = FALSE, container = cont, options = list(language = .dt_lang(lang()), dom = "t", pageLength = 50))
  })
  output$class_legend <- shiny::renderUI({
    p <- prep(); shiny::req(p)
    cl <- intersect(.class_tab$code, unique(p$who$who_class))
    shiny::p(class = "small text-muted mt-2",
             paste(paste0(.class_abbr(cl, lang()), ": ", tolower(.class_name(cl, lang()))), collapse = "; "))
  })

  # ---- classifiers
  updates <- shiny::reactive(check_classifier_updates())
  output$avail <- shiny::renderUI({
    ok <- function(x) if (x) shiny::span(class = "text-success", U("available")) else shiny::span(class = "text-danger", U("not_installed"))
    u <- updates()
    msg <- lapply(which(u$update_available), function(i) shiny::div(class = "alert alert-warning py-1 px-2 small",
      shiny::strong(u$package[i]), ": ", U("newer_version", as.character(u$latest_date[i])), " ",
      shiny::code(paste0('remotes::install_github("', .classifier_repos[[u$package[i]]], '")')), " ", U("and_restart")))
    shiny::tagList(shiny::p("MalReBay + CmdStan: ", ok(malrebay_available())),
                   shiny::p("ASTER (asterTES + dcifer): ", ok(aster_available())), msg)
  })
  shiny::observeEvent(input$run_mr, {
    p <- prep(); shiny::req(p)
    if (!malrebay_available()) { shiny::showNotification(U("not_available", "MalReBay/CmdStan"), type = "error"); return() }
    shiny::withProgress(message = U("running_mr"), value = 0.2, {
      out <- tryCatch(run_malrebay(p$pairs, p$geno, p$who, p$markers, p$settings$group, p$settings$mcmc),
                      error = function(e) { shiny::showNotification(paste(U("failed", "MalReBay"), conditionMessage(e)), type = "error", duration = NULL); NULL })
    })
    if (!is.null(out)) { rv$mr <- out; rv$mr_key <- mr_key(); shiny::showNotification(U("finished", "MalReBay"), type = "message") }
  })
  shiny::observeEvent(input$run_ast, {
    p <- prep(); shiny::req(p)
    if (!aster_available()) { shiny::showNotification(U("not_available", "asterTES/dcifer"), type = "error"); return() }
    shiny::withProgress(message = U("running_ast"), value = 0.3, {
      out <- tryCatch(run_aster_prep(p),
                      error = function(e) { shiny::showNotification(paste(U("failed", "ASTER"), conditionMessage(e)), type = "error", duration = NULL); NULL })
    })
    if (!is.null(out)) { rv$ast <- out; rv$ast_key <- ast_key(); shiny::showNotification(U("finished", "ASTER"), type = "message") }
  })
  output$run_status <- shiny::renderUI({
    shiny::req(prep())
    st <- function(x, key, k) if (is.null(x)) U("not_run") else if (identical(key, k)) U("done") else U("outdated")
    shiny::tagList(shiny::p(shiny::strong("MalReBay: "), st(rv$mr, rv$mr_key, mr_key())),
                   shiny::p(shiny::strong("ASTER: "), st(rv$ast, rv$ast_key, ast_key())))
  })
  output$rec_table <- DT::renderDT({
    r <- res(); t8 <- r$tables$t8; shiny::req(t8)
    DT::datatable(fillContainer = FALSE, t8$data, rownames = FALSE, filter = "top", options = list(language = .dt_lang(lang()), pageLength = 25, scrollX = TRUE))
  })
  output$concord <- DT::renderDT({
    r <- res(); t9 <- r$tables$t9; shiny::req(t9)
    DT::datatable(fillContainer = FALSE, t9$data, rownames = FALSE, options = list(language = .dt_lang(lang()), dom = "t", pageLength = 50))
  })
  output$prob_plot <- shiny::renderPlot(prob_p())
  output$mr_conv <- DT::renderDT({
    r <- res(); shiny::req(r$malrebay$convergence)
    cv <- as.data.frame(r$malrebay$convergence)
    nm <- c(Site = U("col_site"), Gelman_Rubin_Rhat = "Gelman-Rubin R-hat", Rank_Rhat = "Rank R-hat",
            ESS_Bulk = "ESS (bulk)", ESS_Tail = "ESS (tail)", Effective_Sample_Size = "ESS")
    rh <- intersect(c("Gelman_Rubin_Rhat", "Rank_Rhat"), names(cv))
    es <- intersect(c("ESS_Bulk", "ESS_Tail", "Effective_Sample_Size"), names(cv))
    dt <- DT::datatable(fillContainer = FALSE, cv, rownames = FALSE, options = list(language = .dt_lang(lang()), dom = "t"),
                        colnames = ifelse(names(cv) %in% names(nm), nm[names(cv)], names(cv)))
    if (length(rh)) dt <- DT::formatStyle(dt, rh, color = DT::styleInterval(1.01, c("inherit", "#B42318")),
                                          fontWeight = DT::styleInterval(1.01, c("normal", "bold")))
    if (length(es)) dt <- DT::formatStyle(dt, es, color = DT::styleInterval(400, c("#B42318", "inherit")),
                                          fontWeight = DT::styleInterval(400, c("bold", "normal")))
    dt
  })

  # ---- results
  output$tab_html <- shiny::renderUI({
    r <- res(); shiny::req(input$tab_id %in% names(r$tables))
    flextable::htmltools_value(tes_flextable(r$tables[[input$tab_id]], arm_order(r$who, r$drugs)))
  })
  forest_p <- shiny::reactive(plot_forest(res(), input$forest_an))
  km_p <- shiny::reactive({
    r <- res(); m <- input$km_method
    if (!m %in% c("uncorrected", names(r$methods))) m <- "uncorrected"
    plot_km(r, m, input$km_outcome)
  })
  conc_p <- shiny::reactive({ p <- plot_concentration(res(), input$conc_by); shiny::req(p); p })
  prob_p <- shiny::reactive({ p <- plot_probabilities(res()); shiny::req(p); p })
  output$forest <- shiny::renderPlot(forest_p())
  output$km <- shiny::renderPlot(km_p())
  output$conc_plot <- shiny::renderPlot(conc_p())
  cf_p <- shiny::reactive({ p <- plot_conc_failure(res()); shiny::req(p); p })
  output$cf_plot <- shiny::renderPlot(cf_p())
  fig_dl <- function(plot_fun, name, fmt, w, h) shiny::downloadHandler(
    filename = function() paste0("TES_", name, ".", fmt),
    content = function(file) save_figure(plot_fun(), file, w, h, fmt))
  output$fig_cf_pdf <- fig_dl(cf_p, "failure_vs_concentration", "pdf", 8, 4)
  output$fig_cf_png <- fig_dl(cf_p, "failure_vs_concentration", "png", 8, 4)
  output$fig_forest_pdf <- fig_dl(forest_p, "forest", "pdf", 8, 6); output$fig_forest_png <- fig_dl(forest_p, "forest", "png", 8, 6)
  km_dl <- function(fmt) shiny::downloadHandler(filename = function() paste0("TES_km.", fmt),
    content = function(file) save_figure(km_p(), file, 9, .km_height(res()), fmt))
  output$fig_km_pdf <- km_dl("pdf"); output$fig_km_png <- km_dl("png")
  output$fig_conc_pdf <- fig_dl(conc_p, "concentration", "pdf", 7, 4.5); output$fig_conc_png <- fig_dl(conc_p, "concentration", "png", 7, 4.5)
  output$fig_prob_pdf <- fig_dl(prob_p, "recurrence_probabilities", "pdf", 8, 9); output$fig_prob_png <- fig_dl(prob_p, "recurrence_probabilities", "png", 8, 9)
  tab_dl <- function(ext) shiny::downloadHandler(
    filename = function() paste0("TES_", input$tab_id, ".", ext),
    content = function(file) {
      r <- res(); w <- suppressWarnings(as.numeric(input$img_width)); if (!length(w) || is.na(w)) w <- 6.5
      export_table(r$tables[[input$tab_id]], file, arm_order(r$who, r$drugs), width = w)
    })
  output$tab_xlsx <- tab_dl("xlsx"); output$tab_docx <- tab_dl("docx"); output$tab_pdf <- tab_dl("pdf"); output$tab_png <- tab_dl("png")

  # ---- downloads
  stamp <- function() format(Sys.time(), "%Y%m%d_%H%M")
  output$dl_html <- shiny::downloadHandler(
    filename = function() paste0("TES_report_", stamp(), ".html"),
    content = function(file) shiny::withProgress(message = U("rendering"), value = 0.5,
                                                 render_report(res(), file, "html", if (nzchar(input$rep_title)) input$rep_title else NULL)))
  output$dl_docx <- shiny::downloadHandler(
    filename = function() paste0("TES_report_", stamp(), ".docx"),
    content = function(file) shiny::withProgress(message = U("rendering"), value = 0.5,
                                                 render_report(res(), file, "docx", if (nzchar(input$rep_title)) input$rep_title else NULL)))
  output$dl_xlsx <- shiny::downloadHandler(filename = function() paste0("TES_tables_", stamp(), ".xlsx"),
                                           content = function(file) export_xlsx(res(), file))
  output$dl_figs <- shiny::downloadHandler(filename = function() paste0("TES_figures_", stamp(), ".zip"),
                                           content = function(file) export_figures(res(), file))
  output$dl_tables_docx <- shiny::downloadHandler(
    filename = function() paste0("TES_tables_", stamp(), ".docx"),
    content = function(file) export_tables_docx(res(), file))
  output$dl_patients <- shiny::downloadHandler(
    filename = function() paste0("TES_patients_", stamp(), ".csv"),
    content = function(file) {
      r <- res()
      pat <- merge(r$who, r$base[, setdiff(names(r$base), "sex")], by = "id", all.x = TRUE)
      if (nrow(r$recurrences)) pat <- merge(pat, r$recurrences[, setdiff(names(r$recurrences), c("arm", "site", "drug", "who_class", "failure_day"))], by = "id", all.x = TRUE)
      utils::write.csv(pat, file, row.names = FALSE, na = "")
    })
  supp_dl <- function(fmt) shiny::downloadHandler(
    filename = function() paste0("TES_supplementary_file_", stamp(), ".", fmt),
    content = function(file) shiny::withProgress(message = U("rendering"), value = 0.5,
      supplementary_file(res(), file, fmt, title = if (nzchar(input$rep_title)) input$rep_title else NULL,
                         sections = if (is.null(input$supp_sections)) character() else input$supp_sections)))
  output$dl_supp_docx <- supp_dl("docx"); output$dl_supp_pdf <- supp_dl("pdf")
  output$dl_rds <- shiny::downloadHandler(filename = function() paste0("TES_results_", stamp(), ".rds"),
                                          content = function(file) saveRDS(res(), file))
}
