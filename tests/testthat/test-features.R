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

test_that("interface dictionary is complete in the three languages", {
  d <- TESefficacy:::.ui_dict
  expect_false(any(duplicated(d$key)))
  expect_true(all(nzchar(d$en) & nzchar(d$pt) & nzchar(d$fr)))
  expect_equal(TESefficacy:::.class_abbr(c("ACPR", "ETF", "LCF", "LPF"), "fr"), c("RCPA", "ETP", "ECT", "EPT"))
  expect_equal(TESefficacy:::.ui("data_line", "pt", 10L, 2L, 3L, 1L, 0L),
               "10 pacientes em 2 braços; 3 falhas terapêuticas tardias, 1 com genótipos do dia 0 e da recorrência; 0 aviso(s).")
})
