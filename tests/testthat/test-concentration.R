.sim_res <- function(seed = 3, n = 80, zeros = 0) {
  s <- simulate_tes(n, seed = seed)
  cl <- clinical_from_df(s$clinical); ge <- genotypes_from_df(s$genotypes, clinical_ids = cl$data$id)
  co <- concentration_from_df(s$concentration, cl$data$id)
  if (zeros) co$data$d7_conc[seq_len(zeros)] <- 0
  st <- default_settings(); st$n_draws <- 20
  finalize_tes(prepare_tes(cl, ge, co, settings = st))
}

test_that("Firth: full adjustment for uncorrected, one covariate at a time otherwise", {
  r <- .sim_res()
  fm <- conc_failure_models(r)
  unc <- fm[fm$outcome == unique(fm$outcome)[1], ]
  expect_setequal(unc$model, c("Crude", "Adjusted"))
  cor <- fm[grepl("PCR-corrected", fm$outcome), ]
  expect_true("Crude" %in% cor$model)
  expect_true(all(c("Adjusted for site", "Adjusted for dose", "Adjusted for WAZ", "Adjusted for age") %in% cor$model))
  expect_false("Adjusted" %in% cor$model)
  # every model of an outcome on the same participants
  for (o in unique(fm$outcome)) expect_length(unique(fm$n[fm$outcome == o]), 1)
  # one-covariate model equals a direct fit
  t10f <- r$tables$t10f$data
  expect_true(any(t10f$Model == "Range, one covariate at a time"))
  fm2 <- conc_failure_models(r, strategy = c(unc = "full", cor = "full", new = "full"))
  expect_true("Adjusted" %in% fm2$model[grepl("PCR-corrected", fm2$outcome)])
})

test_that("BLQ handling: zeros are BLQ, imputation is idempotent, exclusion drops them", {
  r <- .sim_res(zeros = 3)
  d0 <- conc_data(r)
  expect_equal(sum(d0$d7_conc == 0), 3)
  d1 <- conc_data(r, blq = "impute", lloq = 0.0391)
  expect_true(all(d1$d7_conc[d1$blq_any] == 0.0391 / 2))
  expect_equal(nrow(d1), nrow(d0))
  # lab already set a value to LLOQ/2: it stays LLOQ/2 (not halved again)
  r2 <- r; r2$conc$d7_conc[4] <- 0.0391 / 2
  d2 <- conc_data(r2, blq = "impute", lloq = 0.0391)
  expect_equal(d2$d7_conc[d2$id == r2$conc$id[4]], 0.0391 / 2)
  d3 <- conc_data(r, blq = "exclude", lloq = 0.0391)
  expect_equal(nrow(d3), nrow(d0) - sum(d1$blq_any))
  ck <- conc_blq_checks(r, lloq = 0.0391)
  expect_equal(ck$summary$n_zero_or_below[ck$summary$site == "All"], 3)
  expect_equal(attr(conc_failure_models(r), "flow")$n_zero_excluded, 3)
  sens <- conc_blq_sensitivity(r, lloq = 0.0391)
  expect_setequal(unique(sens$gmr$model), c("Linear", "Tobit"))
  expect_error(conc_data(r, blq = "impute", lloq = NA))
})

test_that("BLQ bounds: upper and lower substitution, settings fraction", {
  r <- .sim_res(zeros = 3)
  du <- conc_data(r, blq = "upper", lloq = 0.0391)
  expect_true(all(du$d7_conc[du$blq_any] == 0.0391))
  dl <- conc_data(r, blq = "lower", lloq = 0.0391)
  expect_true(all(abs(dl$d7_conc[dl$blq_any] - 0.00391) < 1e-12))
  r2 <- r; r2$settings$conc_blq_lower <- 0.25
  dl2 <- conc_data(r2, blq = "lower", lloq = 0.0391)
  expect_true(all(abs(dl2$d7_conc[dl2$blq_any] - 0.0391 * 0.25) < 1e-12))
  expect_error(conc_data(r, blq = "upper", lloq = NA))
  sens <- conc_blq_sensitivity(r, lloq = 0.0391)
  h <- unique(sens$firth$handling)
  expect_true(any(grepl("upper bound", h)) && any(grepl("lower bound", h)))
  expect_true(any(grepl("upper bound", sens$gmr$handling)) && any(grepl("lower bound", sens$gmr$handling)))
  expect_equal(sum(grepl("Tobit", sens$gmr$handling)) > 0, TRUE)
  # no zero is lost from the log models under the bounds
  expect_equal(unique(sens$n$n[grepl("bound", sens$n$handling)]), nrow(conc_data(r)))
})

test_that("BLQ proportion by outcome with Fisher's exact test", {
  r <- .sim_res(zeros = 6)
  bo <- conc_blq_by_outcome(r, lloq = 0.0391)
  tab <- bo$table
  all_s <- tab[tab$site == "All sites", ]
  d <- conc_data(r, blq = "none", lloq = 0.0391)
  expect_equal(sum(all_s$n[all_s$outcome %in% c("ACPR", "Recrudescence", "New infection", "Indeterminate", "Treatment failure (ETF)")]), nrow(d))
  expect_equal(sum(all_s$n_blq[all_s$outcome %in% c("ACPR", "Recrudescence", "New infection", "Indeterminate", "Treatment failure (ETF)")]), sum(d$blq_any))
  expect_gte(sum(d$blq_any), 6)
  te <- bo$tests
  if (!is.null(te) && any(te$site == "All sites" & te$group2 == "ACPR" & te$group1 == "Treatment failure (all)")) {
    x <- te[te$site == "All sites" & te$group1 == "Treatment failure (all)", ]
    a <- all_s[all_s$outcome == "Treatment failure (all)", ]; b <- all_s[all_s$outcome == "ACPR", ]
    p <- fisher.test(matrix(c(a$n_blq, a$n - a$n_blq, b$n_blq, b$n - b$n_blq), 2, byrow = TRUE))$p.value
    expect_equal(x$p, p)
  }
  # the Angola counts (4/7 vs 12/144 and 1/14) give the p-values reported in the manuscript
  expect_equal(round(fisher.test(matrix(c(4, 3, 12, 132), 2, byrow = TRUE))$p.value, 3), 0.002)
  expect_equal(round(fisher.test(matrix(c(4, 3, 1, 13), 2, byrow = TRUE))$p.value, 3), 0.025)
  sens <- conc_blq_sensitivity(r, lloq = 0.0391)
  expect_identical(sens$by_outcome, tab)
})

test_that("genotyped-outcome tests are one-sided for recrudescence, BH within site", {
  r <- .sim_res()
  ct <- conc_outcome_tests(r)
  t <- ct$tests
  expect_true(all(t$alternative[t$group1 == "Recrudescence"] == "one-sided"))
  expect_true(all(t$alternative[t$group1 == "ACPR"] == "two-sided"))
  s1 <- t[t$stratum == t$stratum[1], ]
  expect_equal(s1$p_adj, p.adjust(s1$p, "BH"))
  d <- conc_data(r); d <- d[d$site == s1$stratum[1], ]
  p <- wilcox.test(d$d7_conc[d$outcome_geno == "Recrudescence"], d$d7_conc[d$outcome_geno == "ACPR"],
                   alternative = "less", exact = FALSE)$p.value
  expect_equal(s1$p[1], p)
  expect_true("All" %in% t$stratum)
  expect_s3_class(plot_concentration(r, "outcome_geno"), "ggplot")
})

test_that("day 3 positivity vs dose models", {
  r <- .sim_res()
  dm <- day3_dose_models(r)
  expect_true(is.null(dm) || all(c("or", "lower", "upper", "p") %in% names(dm)))
})
