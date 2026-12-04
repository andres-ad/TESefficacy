# Shiny application.

#' Launch the TES efficacy app
#' @param ... passed to [shiny::shinyApp()] options (e.g. `launch.browser = TRUE`)
#' @export
run_app <- function(...) {
  if (!l10n_info()$`UTF-8`) suppressWarnings(try(Sys.setlocale("LC_CTYPE", "C.UTF-8"), silent = TRUE))
  shiny::shinyApp(ui = app_ui(), server = app_server, options = list(...))
}

.num_in <- function(id, label, value, ...) shiny::numericInput(id, label, value, width = "100%", ...)

app_ui <- function() {
  s <- default_settings()
  bslib::page_navbar(
    title = "TES efficacy",
    fillable = FALSE,
    theme = bslib::bs_theme(bootswatch = "flatly", base_font = bslib::font_collection("Arial", "sans-serif")),
    id = "nav",
    # ---------------------------------------------------------------- Data
    bslib::nav_panel(
      "1. Data", value = "data",
      bslib::layout_columns(
        col_widths = c(4, 8),
        bslib::card(
          bslib::card_header("Templates"),
          shiny::radioButtons("tpl_lang", "Language", setNames(c("en", "pt"), c("English", "Portugu\u00eas")), inline = TRUE),
          shiny::downloadButton("tpl_clin", "Clinical data", class = "btn-sm mb-1"),
          shiny::downloadButton("tpl_geno", "Genotypes (CE)", class = "btn-sm mb-1"),
          shiny::downloadButton("tpl_conc", "Day 7 drug concentration", class = "btn-sm mb-1"),
          shiny::downloadButton("tpl_drugs", "Drugs and dosing bands", class = "btn-sm mb-1"),
          shiny::helpText("Each template has a Data sheet with example rows, a Dictionary and Instructions.")
        ),
        bslib::card(
          bslib::card_header("Upload"),
          shiny::helpText("Files in the template format, with English or Portuguese column names (detected automatically). Excel or CSV."),
          bslib::layout_columns(fill = FALSE, 
            col_widths = c(6, 6),
            shiny::fileInput("f_clin", "Clinical data (required)", accept = c(".xlsx", ".xls", ".csv")),
            shiny::fileInput("f_geno", "Genotypes (optional)", accept = c(".xlsx", ".xls", ".csv")),
            shiny::fileInput("f_conc", "Day 7 drug concentration (optional)", accept = c(".xlsx", ".xls", ".csv")),
            shiny::fileInput("f_drugs", "Drug table and dosing bands (optional; default: AL, ASAQ, DHAP, ASPY)", accept = ".xlsx")
          ),
          shiny::div(
            shiny::actionButton("load", "Load and check data", class = "btn-primary"),
            shiny::actionButton("load_example", "Load simulated example", class = "btn-outline-secondary")
          )
        )
      ),
      bslib::layout_columns(
        col_widths = c(5, 7),
        bslib::card(bslib::card_header("Summary"), shiny::uiOutput("data_summary"),
                    DT::DTOutput("who_counts")),
        bslib::card(bslib::card_header("Data checks"), DT::DTOutput("issues"))
      )
    ),
    # ---------------------------------------------------------------- Settings
    bslib::nav_panel(
      "2. Settings", value = "settings",
      bslib::layout_columns(
        col_widths = c(4, 4, 4),
        bslib::card(
          bslib::card_header("Efficacy"),
          shiny::radioButtons("output_lang", "Language of tables, figures and report",
                              setNames(c("en", "pt"), c("English", "Portugu\u00eas")), inline = TRUE),
          .num_in("early_day", "Late failures before this day are failures without genotyping", s$early_day, min = 4, max = 14),
          shiny::radioButtons("ind", "Indeterminate recurrences in Kaplan-Meier",
                              c("Exclude" = "exclude", "Censor on day of recurrence" = "censor")),
          shiny::selectInput("primary_method", "Classification shown in outcome tables and secondary outcome",
                             c("WHO 2/3" = "who_2of3", "WHO 3/3" = "who_3of3")),
          .num_in("prob_threshold", "Probability threshold to display probabilistic calls", s$prob_threshold, min = 0, max = 1, step = 0.05),
          .num_in("n_draws", "Monte Carlo draws (probabilistic methods)", s$n_draws, min = 100, step = 100)
        ),
        bslib::card(
          bslib::card_header("Genotyping"),
          shiny::radioButtons("group", "Allele frequencies estimated", c("Per site" = "site", "Per arm" = "arm", "Pooled" = "pooled"), inline = TRUE),
          shiny::radioButtons("tol_source", "Allele tolerance (fragment sizes)",
                              c("Markers table (genotype file or defaults)" = "table", "Override below" = "override")),
          bslib::layout_columns(fill = FALSE, col_widths = c(6, 6),
            .num_in("tol_msp", "msp1/msp2/glurp (bp)", 2, min = 0, step = 1),
            .num_in("tol_micro", "Microsatellites (bp)", 3, min = 0, step = 1)),
          DT::DTOutput("markers_tab"),
          shiny::h6("MalReBay (MCMC)"),
          bslib::layout_columns(fill = FALSE, col_widths = c(6, 6),
            .num_in("mcmc_chains", "Chains", s$mcmc$n_chains, min = 1),
            .num_in("mcmc_iter", "Iterations", s$mcmc$iter, min = 200, step = 100),
            .num_in("mcmc_burn", "Burn-in fraction", s$mcmc$burn_in_frac, min = 0.1, max = 0.9, step = 0.05),
            .num_in("mcmc_seed", "Seed", s$mcmc$random_seed)),
          shiny::h6("ASTER"),
          shiny::textInput("pdet_breaks", "Density breaks (/\u00b5L)", paste(s$pdet$breaks, collapse = ", ")),
          shiny::textInput("pdet_pmiss", "Probability of missing a strain in each density class", paste(s$pdet$pmiss, collapse = ", ")),
          bslib::layout_columns(fill = FALSE, col_widths = c(6, 6),
            .num_in("aster_prior", "Prior P(recrudescence)", s$aster_prior, min = 0.01, max = 0.99, step = 0.05),
            shiny::radioButtons("aster_post", "Posterior", c("Empirical Bayes" = "empirical", "Fixed prior" = "user"))),
          bslib::layout_columns(fill = FALSE, col_widths = c(6, 6),
            shiny::radioButtons("aster_add_new", "Add clear new infections to allele frequencies",
                                c("If few day 0 samples" = "auto", "Always" = "always", "Never" = "never")),
            .num_in("aster_min_d0", "Minimum day 0 samples per group", s$aster_min_d0, min = 0, step = 5))
        ),
        bslib::card(
          bslib::card_header("Plausibility limits and day 7 drug concentration"),
          bslib::layout_columns(fill = FALSE, col_widths = c(6, 6),
            .num_in("hb_min", "Hb min (g/dL)", s$limits$hb_min),
            .num_in("hb_max", "Hb max (g/dL)", s$limits$hb_max),
            .num_in("waz_min", "WAZ min", s$limits$waz_min),
            .num_in("waz_max", "WAZ max", s$limits$waz_max),
            .num_in("wt_min10", "Weight min, >10 y (kg)", s$limits$weight_min_over10),
            .num_in("wt_max10", "Weight max, >10 y (kg)", s$limits$weight_max_over10)),
          shiny::actionLink("show_outliers", "Outlier summary (updates with the limits)"),
          shiny::selectInput("conc_drug", "Arms with concentrations (drug)", choices = default_drugs()$drug,
                             selected = s$conc_drug, multiple = TRUE),
          bslib::layout_columns(fill = FALSE, col_widths = c(6, 6),
            shiny::textInput("conc_name", "Analyte", s$conc_name),
            shiny::textInput("conc_unit", "Unit", s$conc_unit),
            .num_in("conc_thr", "Threshold (empty = none)", s$conc_threshold, step = 0.05),
            .num_in("conc_lloq", "LLOQ (empty = unknown)", NA, step = 0.001)),
          shiny::checkboxGroupInput("conc_covs", "Multivariable model: adjust site for",
                                    c("Dose (mg/kg/day)" = "dose", "Weight-for-age z-score" = "waz", "Age" = "age", "Sex" = "sex"),
                                    selected = s$conc_covariates, inline = TRUE),
          shiny::radioButtons("conc_pop", "Multivariable model: participants",
                              c("ACPR only" = "acpr", "All, adjusted for outcome" = "all"), inline = TRUE)
        )
      )
    ),
    # ---------------------------------------------------------------- Classification
    bslib::nav_panel(
      "3. Recurrences", value = "recurrences",
      bslib::layout_columns(
        col_widths = c(4, 8),
        bslib::card(
          bslib::card_header("Run classifiers"),
          shiny::uiOutput("avail"),
          shiny::actionButton("run_mr", "Run MalReBay", class = "btn-primary mb-2"),
          shiny::actionButton("run_ast", "Run ASTER", class = "btn-primary mb-2"),
          shiny::uiOutput("run_status"),
          shiny::helpText("WHO 2/3 and 3/3 match counting are computed automatically. MalReBay can take several minutes per site.")
        ),
        bslib::card(bslib::card_header("Concordance between methods"), DT::DTOutput("concord"))
      ),
      bslib::card(bslib::card_header("Late treatment failures"), DT::DTOutput("rec_table"), full_screen = TRUE),
      bslib::layout_columns(
        col_widths = c(7, 5),
        bslib::card(bslib::card_header(shiny::div(class = "d-flex justify-content-between", "Recrudescence probability by method",
                                                  shiny::div(shiny::downloadButton("fig_prob_pdf", "PDF", class = "btn-sm"),
                                                             shiny::downloadButton("fig_prob_png", "PNG", class = "btn-sm")))),
                    shiny::plotOutput("prob_plot", height = "650px"), full_screen = TRUE),
        bslib::card(bslib::card_header("MalReBay convergence"), DT::DTOutput("mr_conv"),
                    bslib::card_header("ASTER parameters by group"), DT::DTOutput("aster_params"))
      )
    ),
    # ---------------------------------------------------------------- Results
    bslib::nav_panel(
      "4. Results", value = "results",
      bslib::navset_card_tab(
        bslib::nav_panel("Tables",
                         shiny::div(class = "d-flex gap-2 align-items-end",
                                    shiny::selectInput("tab_id", NULL, choices = NULL, width = "60%"),
                                    shiny::downloadButton("tab_xlsx", "Excel", class = "btn-sm mb-3"),
                                    shiny::downloadButton("tab_docx", "Word", class = "btn-sm mb-3")),
                         shiny::uiOutput("tab_html")),
        bslib::nav_panel("Efficacy by method",
                         shiny::div(class = "d-flex gap-2",
                                    shiny::radioButtons("forest_an", NULL, c("Kaplan-Meier" = "KM", "Per protocol" = "PP"), inline = TRUE),
                                    shiny::downloadButton("fig_forest_pdf", "PDF", class = "btn-sm"),
                                    shiny::downloadButton("fig_forest_png", "PNG", class = "btn-sm")),
                         shiny::plotOutput("forest", height = "600px")),
        bslib::nav_panel("Kaplan-Meier curves",
                         shiny::div(class = "d-flex gap-3",
                                    shiny::selectInput("km_method", "Method", c("Uncorrected" = "uncorrected")),
                                    shiny::radioButtons("km_outcome", "Outcome", c("Any failure" = "any", "Clinical failure (ETF, LCF)" = "clinical"), inline = TRUE),
                                    shiny::downloadButton("fig_km_pdf", "PDF", class = "btn-sm"),
                                    shiny::downloadButton("fig_km_png", "PNG", class = "btn-sm")),
                         shiny::plotOutput("km", height = "550px")),
        bslib::nav_panel("Drug concentration",
                         shiny::div(class = "d-flex gap-2",
                                    shiny::radioButtons("conc_by", NULL, c("By outcome" = "outcome", "By genotyped outcome" = "outcome_geno", "ACPR by site" = "site"), inline = TRUE),
                                    shiny::downloadButton("fig_conc_pdf", "PDF", class = "btn-sm"),
                                    shiny::downloadButton("fig_conc_png", "PNG", class = "btn-sm")),
                         shiny::plotOutput("conc_plot", height = "450px"),
                         shiny::div(class = "d-flex gap-2", shiny::h6("Failure vs concentration (crude and adjusted)"),
                                    shiny::downloadButton("fig_cf_pdf", "PDF", class = "btn-sm"),
                                    shiny::downloadButton("fig_cf_png", "PNG", class = "btn-sm")),
                         shiny::plotOutput("cf_plot", height = "320px"))
      )
    ),
    # ---------------------------------------------------------------- Download
    bslib::nav_panel(
      "5. Download", value = "download",
      bslib::card(
        bslib::card_header("Downloads"),
        shiny::textInput("rep_title", "Report title (empty = default in the output language)", "", width = "60%"),
        shiny::div(class = "d-flex flex-wrap gap-2",
                   shiny::downloadButton("dl_html", "Report (HTML)"),
                   shiny::downloadButton("dl_docx", "Report (Word)"),
                   shiny::downloadButton("dl_xlsx", "Tables (Excel)"),
                   shiny::downloadButton("dl_figs", "Figures (PDF and PNG, zip)"),
                   shiny::downloadButton("dl_tables_docx", "Tables (Word)"),
                   shiny::downloadButton("dl_patients", "Patient-level results (CSV)"),
                   shiny::downloadButton("dl_rds", "Full results object (RDS)")),
        shiny::helpText("The RDS file can be loaded in R with readRDS() to reproduce tables and figures with the package functions.")
      )
    )
  )
}

app_server <- function(input, output, session) {
  rv <- shiny::reactiveValues(clin = NULL, geno = NULL, conc = NULL, drugs = default_drugs(),
                              bands = default_dosing_bands(), mr = NULL, mr_key = NULL,
                              ast = NULL, ast_key = NULL, log = NULL)

  # ---- templates
  tpl <- function(type) shiny::downloadHandler(
    filename = function() paste0("TES_template_", type, "_", input$tpl_lang, ".xlsx"),
    content = function(file) write_template(type, file, input$tpl_lang))
  output$tpl_clin <- tpl("clinical"); output$tpl_geno <- tpl("genotypes")
  output$tpl_conc <- tpl("concentration"); output$tpl_drugs <- tpl("drugs")

  # ---- loading
  shiny::observeEvent(input$load, {
    shiny::req(input$f_clin)
    res <- tryCatch({
      if (!is.null(input$f_drugs)) { d <- read_drugs(input$f_drugs$datapath); rv$drugs <- d$drugs; rv$bands <- d$bands }
      cl <- clinical_from_df(.read_any(input$f_clin$datapath), rv$drugs, file = input$f_clin$name)
      ids <- cl$data$id
      ge <- if (!is.null(input$f_geno)) {
        mk <- merge_markers(default_markers(), read_markers_sheet(input$f_geno$datapath))
        genotypes_from_df(.read_any(input$f_geno$datapath), mk, ids, file = input$f_geno$name)
      }
      lu <- if (!is.null(input$f_conc)) concentration_from_df(.read_any(input$f_conc$datapath), ids, file = input$f_conc$name)
      list(cl = cl, ge = ge, lu = lu)
    }, error = function(e) { shiny::showNotification(paste("Could not read the files:", conditionMessage(e)), type = "error", duration = NULL); NULL })
    if (is.null(res)) return()
    rv$clin <- res$cl; rv$geno <- res$ge; rv$conc <- res$lu
    shiny::updateSelectInput(session, "conc_drug", choices = rv$drugs$drug,
                             selected = intersect(input$conc_drug, rv$drugs$drug))
    rv$mr <- NULL; rv$ast <- NULL
    shiny::showNotification("Data loaded.", type = "message")
  })

  load_example <- function() {
    s <- simulate_tes(80, seed = 2)
    rv$drugs <- default_drugs(); rv$bands <- default_dosing_bands()
    rv$clin <- clinical_from_df(s$clinical, rv$drugs, file = "example")
    rv$geno <- genotypes_from_df(s$genotypes, default_markers(), rv$clin$data$id, file = "example")
    rv$conc <- concentration_from_df(s$concentration, rv$clin$data$id, file = "example")
    rv$mr <- NULL; rv$ast <- NULL
    shiny::showNotification("Simulated example loaded (480 patients, 6 arms).", type = "message")
  }
  shiny::observeEvent(input$load_example, load_example())
  # URL option: ?example=1 loads the simulated example
  shiny::observe({
    q <- shiny::parseQueryString(session$clientData$url_search)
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
      title = "Outlier summary", size = "xl", easyClose = TRUE,
      DT::DTOutput("outlier_sum"), shiny::plotOutput("outlier_plot", height = "320px"),
      shiny::h6("Patients with excluded values"), DT::DTOutput("outlier_list")))
  })
  output$outlier_sum <- DT::renderDT({ p <- prep(); shiny::req(p)
    DT::datatable(outlier_summary(p$base, p$settings$limits), rownames = FALSE, options = list(dom = "t"),
                  colnames = c("Variable", "Lower limit", "Upper limit", "Checked", "Excluded (low)", "Excluded (high)",
                               "Observed range", "1st to 99th percentile")) })
  output$outlier_plot <- shiny::renderPlot({ p <- prep(); shiny::req(p); plot_outliers(p$base, p$settings$limits, p$settings$output_lang) })
  output$outlier_list <- DT::renderDT({ p <- prep(); shiny::req(p)
    DT::datatable(outlier_list(p$base), rownames = FALSE, options = list(dom = "tp", pageLength = 10)) })
  output$markers_tab <- DT::renderDT({
    m <- markers()
    if (!is.null(rv$geno$alleles)) m <- m[m$marker %in% unique(rv$geno$alleles$marker), ]
    DT::datatable(m, rownames = FALSE, options = list(dom = "t", pageLength = 100))
  })
  parse_vec <- function(x) suppressWarnings(as.numeric(trimws(strsplit(x, ",")[[1]])))
  settings <- shiny::reactive({
    s <- default_settings()
    s$early_day <- input$early_day; s$ind <- input$ind; s$group <- input$group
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
    paste(deparse(list(p$pairs, markers(), settings()[c("group", "pdet", "aster_prior", "aster_posterior", "early_day",
                                                         "aster_add_new", "aster_min_d0")])), collapse = "") })
  output$aster_params <- DT::renderDT({
    shiny::req(rv$ast$params)
    pr <- rv$ast$params
    d <- data.frame(Group = names(pr), `Day 0 samples` = sapply(pr, `[[`, "n_day0"),
                    `New infections added` = sapply(pr, `[[`, "n_new_infections_added"),
                    `Mean COI (day 0)` = round(sapply(pr, `[[`, "mean_coi_day0"), 2),
                    `Background relatedness` = round(sapply(pr, `[[`, "rbg"), 3), check.names = FALSE)
    DT::datatable(d, rownames = FALSE, options = list(dom = "t"))
  })

  res <- shiny::reactive({
    p <- prep(); shiny::req(p)
    if (!is.null(rv$mr) && identical(rv$mr_key, mr_key())) p$malrebay <- rv$mr
    if (!is.null(rv$ast) && identical(rv$ast_key, ast_key())) p$aster <- rv$ast
    shiny::withProgress(message = "Computing efficacy", value = 0.5, finalize_tes(p))
  })

  shiny::observe({
    r <- res()
    ch <- c("WHO 2/3" = "who_2of3", "WHO 3/3" = "who_3of3")
    if ("lab_2of3" %in% names(r$methods)) ch <- c(ch, "Laboratory 2/3" = "lab_2of3")
    if ("lab_3of3" %in% names(r$methods)) ch <- c(ch, "Laboratory 3/3" = "lab_3of3")
    if (!is.null(r$malrebay)) ch <- c(ch, "MalReBay" = "malrebay")
    if (!is.null(r$aster)) ch <- c(ch, "ASTER" = "aster")
    sel <- if (shiny::isolate(input$primary_method) %in% ch) shiny::isolate(input$primary_method) else ch[[1]]
    shiny::updateSelectInput(session, "primary_method", choices = ch, selected = sel)
    km_ch <- c("Uncorrected" = "uncorrected", setNames(names(r$methods), vapply(r$methods, `[[`, "", "label")))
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
    DT::datatable(i, rownames = FALSE, filter = "top", options = list(pageLength = 10, scrollX = TRUE)) |>
      DT::formatStyle("level", color = DT::styleEqual(c("error", "warning", "info"), c("#8C1C1C", "#9A6700", "#555555")), fontWeight = "bold")
  })
  output$data_summary <- shiny::renderUI({
    shiny::req(rv$clin)
    i <- all_issues()
    ne <- sum(i$level == "error"); nw <- sum(i$level == "warning")
    p <- prep()
    msg <- if (ne) shiny::div(class = "text-danger fw-bold", ne, " error(s): fix the files and load them again.") else NULL
    if (is.null(p)) return(shiny::tagList(msg, shiny::p("No analysis possible until errors are fixed.")))
    np <- sum(p$pairs$status == "paired")
    shiny::tagList(msg,
      shiny::p(nrow(p$clin), " patients in ", length(unique(p$who$arm)), " arms; ",
               sum(p$who$who_class %in% c("LCF", "LPF")), " late treatment failures, ", np,
               " with day 0 and recurrence genotypes; ", nw, " warning(s)."),
      if (nrow(p$pairs) && np < nrow(p$pairs)) shiny::p(class = "text-muted",
        "Not paired: ", paste(names(table(p$pairs$status[p$pairs$status != "paired"])),
                              table(p$pairs$status[p$pairs$status != "paired"]), sep = ": ", collapse = "; ")))
  })
  output$who_counts <- DT::renderDT({
    p <- prep(); shiny::req(p)
    tb <- as.data.frame.matrix(table(p$who$arm, factor(p$who$who_class,
                                                       levels = c("ACPR", "ETF", "LCF", "LPF", "LFU", "WTH", "VIO", "SPP", "Unclassified"))))
    tb <- tb[, colSums(tb) > 0, drop = FALSE]
    DT::datatable(cbind(Arm = rownames(tb), tb), rownames = FALSE, options = list(dom = "t", pageLength = 50))
  })

  # ---- classifiers
  updates <- shiny::reactive(check_classifier_updates())
  output$avail <- shiny::renderUI({
    ok <- function(x) if (x) shiny::span(class = "text-success", "available") else shiny::span(class = "text-danger", "not installed")
    u <- updates()
    msg <- lapply(which(u$update_available), function(i) shiny::div(class = "alert alert-warning py-1 px-2 small",
      shiny::strong(u$package[i]), ": a newer version is available on GitHub (", u$latest_date[i], "). Update with ",
      shiny::code(paste0('remotes::install_github("', .classifier_repos[[u$package[i]]], '")')), " and restart the app."))
    shiny::tagList(shiny::p("MalReBay + CmdStan: ", ok(malrebay_available())),
                   shiny::p("ASTER (asterTES + dcifer): ", ok(aster_available())), msg)
  })
  shiny::observeEvent(input$run_mr, {
    p <- prep(); shiny::req(p)
    if (!malrebay_available()) { shiny::showNotification("MalReBay/CmdStan not available.", type = "error"); return() }
    shiny::withProgress(message = "Running MalReBay (this can take several minutes)...", value = 0.2, {
      out <- tryCatch(run_malrebay(p$pairs, p$geno, p$who, p$markers, p$settings$group, p$settings$mcmc),
                      error = function(e) { shiny::showNotification(paste("MalReBay failed:", conditionMessage(e)), type = "error", duration = NULL); NULL })
    })
    if (!is.null(out)) { rv$mr <- out; rv$mr_key <- mr_key(); shiny::showNotification("MalReBay finished.", type = "message") }
  })
  shiny::observeEvent(input$run_ast, {
    p <- prep(); shiny::req(p)
    if (!aster_available()) { shiny::showNotification("asterTES/dcifer not available.", type = "error"); return() }
    shiny::withProgress(message = "Running ASTER...", value = 0.3, {
      out <- tryCatch(run_aster(p$pairs, p$geno, p$who, p$clin, p$markers, p$settings$group, p$settings$pdet,
                                p$settings$aster_prior, p$settings$aster_posterior, p$match,
                                p$settings$aster_add_new, p$settings$aster_min_d0),
                      error = function(e) { shiny::showNotification(paste("ASTER failed:", conditionMessage(e)), type = "error", duration = NULL); NULL })
    })
    if (!is.null(out)) { rv$ast <- out; rv$ast_key <- ast_key(); shiny::showNotification("ASTER finished.", type = "message") }
  })
  output$run_status <- shiny::renderUI({
    shiny::req(prep())
    st <- function(x, key, k) if (is.null(x)) "not run" else if (identical(key, k)) "done" else "outdated (settings or data changed): run again"
    shiny::tagList(shiny::p(shiny::strong("MalReBay: "), st(rv$mr, rv$mr_key, mr_key())),
                   shiny::p(shiny::strong("ASTER: "), st(rv$ast, rv$ast_key, ast_key())))
  })
  output$rec_table <- DT::renderDT({
    r <- res(); t8 <- r$tables$t8; shiny::req(t8)
    DT::datatable(t8$data, rownames = FALSE, filter = "top", options = list(pageLength = 25, scrollX = TRUE))
  })
  output$concord <- DT::renderDT({
    r <- res(); t9 <- r$tables$t9; shiny::req(t9)
    DT::datatable(t9$data, rownames = FALSE, options = list(dom = "t", pageLength = 50))
  })
  output$prob_plot <- shiny::renderPlot(prob_p())
  output$mr_conv <- DT::renderDT({
    r <- res(); shiny::req(r$malrebay$convergence)
    DT::datatable(r$malrebay$convergence, rownames = FALSE, options = list(dom = "t"))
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
  output$fig_km_pdf <- fig_dl(km_p, "km", "pdf", 8, 6); output$fig_km_png <- fig_dl(km_p, "km", "png", 8, 6)
  output$fig_conc_pdf <- fig_dl(conc_p, "concentration", "pdf", 7, 4.5); output$fig_conc_png <- fig_dl(conc_p, "concentration", "png", 7, 4.5)
  output$fig_prob_pdf <- fig_dl(prob_p, "recurrence_probabilities", "pdf", 8, 9); output$fig_prob_png <- fig_dl(prob_p, "recurrence_probabilities", "png", 8, 9)
  tab_dl <- function(ext) shiny::downloadHandler(
    filename = function() paste0("TES_", input$tab_id, ".", ext),
    content = function(file) { r <- res(); export_table(r$tables[[input$tab_id]], file, arm_order(r$who, r$drugs)) })
  output$tab_xlsx <- tab_dl("xlsx"); output$tab_docx <- tab_dl("docx")

  # ---- downloads
  stamp <- function() format(Sys.time(), "%Y%m%d_%H%M")
  output$dl_html <- shiny::downloadHandler(
    filename = function() paste0("TES_report_", stamp(), ".html"),
    content = function(file) shiny::withProgress(message = "Rendering report", value = 0.5,
                                                 render_report(res(), file, "html", if (nzchar(input$rep_title)) input$rep_title else NULL)))
  output$dl_docx <- shiny::downloadHandler(
    filename = function() paste0("TES_report_", stamp(), ".docx"),
    content = function(file) shiny::withProgress(message = "Rendering report", value = 0.5,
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
  output$dl_rds <- shiny::downloadHandler(filename = function() paste0("TES_results_", stamp(), ".rds"),
                                          content = function(file) saveRDS(res(), file))
}
