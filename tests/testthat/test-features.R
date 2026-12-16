sim <- simulate_tes(40, seed = 11)
cl <- clinical_from_df(sim$clinical)
ge <- genotypes_from_df(sim$genotypes, clinical_ids = cl$data$id)
co <- concentration_from_df(sim$concentration, cl$data$id)

test_that("Firth regression matches direct maximisation of the penalised likelihood", {
  set.seed(1)
  d <- data.frame(x = rnorm(80), z = rbinom(80, 1, 0.5))
  d$y <- rbinom(80, 1, plogis(-1 + 0.8 * d$x))
  f <- firth_logistic(y ~ x + z, d)
  X <- model.matrix(~ x + z, d)
  pll <- function(b) { p <- plogis(X %*% b); w <- as.vector(p * (1 - p))
    sum(d$y * log(p) + (1 - d$y) * log(1 - p)) + 0.5 * determinant(crossprod(X * w, X))$modulus }
  o <- optim(c(0, 0, 0), function(b) -pll(b), method = "BFGS", control = list(reltol = 1e-12))
  expect_equal(f$estimate[f$term == "x"], o$par[2], tolerance = 1e-4)
  expect_true(all(f$lower < f$estimate & f$estimate < f$upper))
  # complete separation still gives finite estimates
  s <- data.frame(x = 1:20, y = rep(0:1, each = 10))
  expect_true(is.finite(firth_logistic(y ~ x, s)$estimate[1]))
})

test_that("KM tables split censored rows and they add up", {
  st <- default_settings(); st$n_draws <- 20
  p <- prepare_tes(cl, ge, co, settings = st)
  r <- finalize_tes(p)
  e <- r$efficacy$primary
  km <- e[e$analysis == "KM" & e$method == "who_2of3", ]
  expect_true(all(c("cens_new", "cens_lpf", "cens_ind", "cens_other") %in% names(km)))
  expect_true(all(km$n == km$events + km$cens_new + km$cens_lpf + km$cens_ind + km$cens_other + km$acpr))
  expect_true(any(grepl("Censored: new infection", r$tables$t6$data$row)))
})

test_that("allele frequency grouping by arm and pooled works", {
  for (g in c("arm", "pooled")) {
    st <- default_settings(); st$group <- g; st$n_draws <- 10
    p <- prepare_tes(cl, ge, co, settings = st)
    expect_s3_class(finalize_tes(p)$efficacy$primary, "data.frame")
  }
})

test_that("outlier checks flag implausible values and the summary counts them", {
  c2 <- sim$clinical; c2$weight_kg[1] <- 680; c2$hb_d0[2] <- 5000
  cl2 <- clinical_from_df(c2)
  p <- prepare_tes(cl2, settings = default_settings())
  iss <- p$issues
  expect_true(all(c2$id[1:2] %in% iss$id))
  os <- outlier_summary(p$base, p$settings$limits)
  expect_gte(sum(os$excluded_high), 2)
})

test_that("Portuguese output translates tables and labels", {
  st <- default_settings(); st$output_lang <- "pt"; st$n_draws <- 10
  p <- prepare_tes(cl, ge, co, settings = st)
  r <- finalize_tes(p)
  expect_match(r$tables$t1$title, "^Tabela 1")
  expect_true(any(grepl("RPCA", unlist(lapply(r$tables, function(t) t$data$row)))))
  expect_equal(tr("Kaplan-Meier: probability of ACPR (x)", "pt"), "Kaplan-Meier: probabilidade de RPCA (x)")
  expect_identical(tr("anything", "en"), "anything")
})

test_that("exports produce Excel, Word and PDF files", {
  st <- default_settings(); st$n_draws <- 10
  r <- finalize_tes(prepare_tes(cl, ge, co, settings = st))
  d <- tempfile(); dir.create(d)
  export_xlsx(r, file.path(d, "a.xlsx"))
  export_tables_docx(r, file.path(d, "t.docx"))
  export_table(r$tables$t5, file.path(d, "t5.xlsx"))
  save_figure(plot_forest(r), file.path(d, "f.pdf"), 7, 5, "pdf")
  expect_true(all(file.exists(file.path(d, c("a.xlsx", "t.docx", "t5.xlsx", "f.pdf")))))
  expect_true("outlier_summary" %in% openxlsx::getSheetNames(file.path(d, "a.xlsx")))
})

test_that("every figure is exported as PNG and PDF, with or without titles", {
  st <- default_settings(); st$n_draws <- 10
  r <- finalize_tes(prepare_tes(cl, ge, co, settings = st))
  f <- all_figures(r)
  expect_true(all(c("allele_frequencies", "method_heatmap", "concentration_outcome_genotyped_all_sites",
                    "concentration_outcome_genotyped_by_site", "plausibility_checks") %in% names(f)))
  expect_null(all_figures(r, titles = FALSE)$allele_frequencies$plot$labels$title)
  z <- tempfile(fileext = ".zip")
  export_figures(r, z)
  expect_setequal(utils::unzip(z, list = TRUE)$Name, as.vector(outer(names(f), c(".pdf", ".png"), paste0)))
})

test_that("interface dictionary is complete in the three languages", {
  d <- TESefficacy:::.ui_dict
  expect_false(any(duplicated(d$key)))
  expect_true(all(nzchar(d$en) & nzchar(d$pt) & nzchar(d$fr)))
  expect_equal(TESefficacy:::.class_abbr(c("ACPR", "ETF", "LCF", "LPF"), "fr"), c("RCPA", "ETP", "ECT", "EPT"))
  expect_equal(TESefficacy:::.ui("data_line", "pt", 10L, 2L, 3L, 1L, 0L),
               "10 pacientes em 2 braços; 3 falhas terapêuticas tardias, 1 com genótipos do dia 0 e da recorrência; 0 aviso(s).")
})

test_that("long-format and amplicon allele files are read; percentage match rules apply", {
  s <- simulate_tes(15, seed = 8)
  cl <- clinical_from_df(s$clinical)
  # long template example round trip
  f <- tempfile(fileext = ".xlsx"); write_template("genotypes", f, "pt")
  g <- genotypes_from_df(TESefficacy:::.read_any(f))
  expect_equal(nrow(g$samples), 2); expect_true(all(c("msp1", "msp2", "POLYA") %in% g$alleles$locus))
  # amplicon allele table with sample sheet
  smp <- unique(s$genotypes[, c("id", "day")])
  tg <- paste0("T", 1:30)
  al <- do.call(rbind, lapply(seq_len(nrow(smp)), function(i) {
    set.seed(if (smp$day[i] == 0) i else i * 7)
    data.frame(sample_name = paste0("S", i), target_name = tg, pseudocigar_masked = sample(c(NA, "10A", "20T", "33G"), 30, TRUE),
               asv_masked = "x", reads = 50)
  }))
  sh <- data.frame(sample_name = paste0("S", seq_len(nrow(smp))), id = smp$id, day = smp$day)
  conv <- ampseq_to_long(al, sh)
  expect_true(any(conv$data$allele == "."))   # empty pseudoCIGAR = reference allele
  ge <- genotypes_from_df(conv$data, clinical_ids = cl$data$id)
  expect_equal(length(unique(ge$alleles$locus)), 30)
  p <- prepare_tes(cl, ge, settings = default_settings())
  expect_identical(attr(p$match, "rule"), "percent")
  expect_true(all(p$match$call_strict %in% c("R", "NI", "IND")))
  expect_match(method_labels(p)[["who_3of3"]], "98%")
})

test_that("Table 10e reports the model and collinearity", {
  s <- simulate_tes(40, seed = 3)
  cl <- clinical_from_df(s$clinical); co <- concentration_from_df(s$concentration, cl$data$id)
  r <- finalize_tes(prepare_tes(cl, NULL, co, settings = default_settings()))
  expect_true("GVIF^(1/(2 df))" %in% names(r$tables$t10e$data))
  expect_true(any(grepl("^Adjusted model: log\\(", r$tables$t10e$footnote)))
})

test_that("Table 1 rows, Table 3 days and table image exports follow the options", {
  s <- simulate_tes(30, seed = 9); cl <- clinical_from_df(s$clinical)
  st <- default_settings(); st$t1_group <- c("WTH", "VIO", "SPP"); st$t1_rows <- "LFU"; st$t3_days <- 3
  r <- finalize_tes(prepare_tes(cl, settings = st))
  expect_true("Withdrawn (WTH, VIO, SPP)" %in% r$tables$t1$data$row)
  expect_false("Protocol violation" %in% r$tables$t1$data$row)
  expect_equal(r$tables$t3$data$row, "Day 3")
  expect_match(r$tables$t2$data[[3]][grep("Age", r$tables$t2$data$row)[1]], "\n(", fixed = TRUE)
  f <- tempfile(fileext = ".pdf"); export_table(r$tables$t1, f); expect_true(file.size(f) > 0)
})

test_that("table images are drawn at the requested page width", {
  st <- default_settings(); st$n_draws <- 10
  r <- finalize_tes(prepare_tes(cl, ge, co, settings = st))
  a <- arm_order(r$who, r$drugs)
  for (id in c("t1", "t5", "t8")) {
    ft <- table_flextable_fixed(r$tables[[id]], a, width = 6.5)
    expect_equal(sum(attr(ft, "tes_layout")$widths), 6.5, tolerance = 1e-6)
    expect_gte(attr(ft, "tes_layout")$size, 7)
  }
  f <- tempfile(fileext = ".png"); export_table(r$tables$t5, f, a, width = 6.5)
  expect_true(file.exists(f))
  f2 <- tempfile(fileext = ".pdf"); export_table(r$tables$t5, f2, a, width = 9)
  expect_true(file.exists(f2))
})

test_that("Supplementary File is written in Word and PDF", {
  st <- default_settings(); st$n_draws <- 10
  r <- finalize_tes(prepare_tes(cl, ge, co, settings = st))
  d <- tempfile(); dir.create(d)
  supplementary_file(r, file.path(d, "s.docx"), title = "Test")
  supplementary_file(r, file.path(d, "s.pdf"), sections = c("methods", "recurrence"))
  expect_true(all(file.exists(file.path(d, c("s.docx", "s.pdf")))))
  b <- TESefficacy:::.supp_blocks(r, supplementary_sections(), NULL, 6.5)
  titles <- unlist(lapply(b, function(x) if (x$type == "table") x$tab$title))
  expect_match(titles[1], "^Table SM1\\. ")
  expect_true(any(grepl("^Table S1\\. ", titles)))
  expect_equal(length(unique(sub("\\..*", "", titles))), length(titles))
  st$output_lang <- "pt"
  rp <- finalize_tes(prepare_tes(cl, ge, co, settings = st))
  bp <- TESefficacy:::.supp_blocks(rp, "methods", NULL, 6.5)
  expect_match(bp[[1]]$text, "^Ficheiro suplementar")
})

test_that("a failure observed before the exclusion stands", {
  s <- simulate_tes(30, seed = 5)
  d <- s$clinical
  ids <- d$id[1:6]
  d$exclusion_code[d$id %in% ids] <- c("WTH", "VIO", "SPP", "WTH", "LFU", "SPP")
  d$exclusion_day <- NA
  d$exclusion_day[d$id == ids[3]] <- 21   # other species on the day of the recurrence
  d$exclusion_day[d$id == ids[4]] <- 7    # withdrawn before the recurrence
  d$exclusion_day[d$id == ids[6]] <- 28   # other species after the recurrence
  for (v in c("d0", "d1", "d2", "d3", "d7", "d14", "d21", "d28")) {
    d[d$id %in% ids, paste0("parasitemia_", v)] <- if (v == "d0") 50000 else 0
    d[d$id %in% ids, paste0("fever_", v)] <- 0
  }
  d$parasitemia_d14[d$id %in% ids[c(1, 2, 4, 5)]] <- 3000
  d$parasitemia_d21[d$id %in% ids[c(3, 6)]] <- 3000
  cl <- clinical_from_df(d)
  w <- classify_who(cl$data)
  cls <- setNames(w$who_class, w$id)[ids]
  expect_equal(unname(cls), c("LPF", "VIO", "SPP", "WTH", "LPF", "LPF"))
  expect_equal(w$failure_day[w$id == ids[1]], 14)
  iss <- exclusion_issues(w)
  expect_true(ids[2] %in% iss$id[iss$level == "warning"])
  expect_true(all(ids[c(1, 5, 6)] %in% iss$id[iss$level == "info"]))
  expect_false(any(ids[c(3, 4)] %in% iss$id))
})
