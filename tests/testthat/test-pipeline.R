test_that("pipeline runs on simulated data and recovers the truth", {
  s <- simulate_tes(60, seed = 3)
  cl <- clinical_from_df(s$clinical)
  expect_false(any(cl$issues$level == "error"))
  ge <- genotypes_from_df(s$genotypes, clinical_ids = cl$data$id)
  co <- concentration_from_df(s$concentration, cl$data$id)
  st <- default_settings(); st$n_draws <- 50
  prep <- prepare_tes(cl, ge, co, settings = st)
  tr <- s$truth
  w <- merge(prep$who, tr[, c("id", "true_outcome")])
  expect_true(all(w$who_class[w$true_outcome %in% c("REC", "NEW")] %in% c("LCF", "LPF", "WTH", "VIO", "LFU")))
  res <- finalize_tes(prep)
  expect_true(all(c("t1", "t2", "t3", "t4", "t4b", "t5", "t6", "t7", "t8", "t10a") %in% names(res$tables)))
  # concentration analysis follows the settings (drug and analyte)
  prep$settings$conc_drug <- "DHAP"; prep$settings$conc_name <- "piperaquine"
  expect_null(conc_data(prep))
  rt <- merge(res$recurrences, tr[, c("id", "true_outcome")])
  expect_lte(sum(rt$who_3of3 == "R"), sum(rt$who_2of3 == "R"))
  expect_gt(mean(rt$who_3of3[rt$true_outcome == "REC"] == "R"), mean(rt$who_3of3[rt$true_outcome == "NEW"] == "R"))
  e <- res$efficacy$primary
  expect_true(all(e$est[e$method != "uncorrected"] >= 0 & e$est[e$method != "uncorrected"] <= 1))
  # corrected efficacy is never below uncorrected (same arm, KM)
  km <- e[e$analysis == "KM", ]
  for (a in unique(km$arm)) expect_gte(min(km$est[km$arm == a & km$method != "uncorrected"]),
                                       km$est[km$arm == a & km$method == "uncorrected"] - 1e-9)
  f <- tempfile(fileext = ".xlsx"); export_xlsx(res, f); expect_true(file.exists(f))
})

test_that("templates are written and read back in the three languages", {
  for (lang in c("en", "pt", "fr")) {
    f <- tempfile(fileext = ".xlsx")
    write_template("clinical", f, lang)
    r <- read_clinical(f)
    expect_equal(r$lang, lang)
    expect_false(any(r$issues$level == "error"))
    expect_equal(nrow(r$data), 2)
    g <- tempfile(fileext = ".xlsx"); write_template("genotypes", g, lang)
    expect_equal(nrow(read_genotypes(g)$samples), 2)
    expect_equal(read_genotypes(g)$lang, lang)
    k <- tempfile(fileext = ".xlsx"); write_template("concentration", k, lang)
    expect_equal(nrow(read_concentration(k)$data), 2)
    d <- tempfile(fileext = ".xlsx"); write_template("drugs", d, lang)
    expect_equal(nrow(read_drugs(d)$bands), nrow(default_dosing_bands()))
    a <- tempfile(fileext = ".xlsx"); write_template("ampseq_samples", a, lang)
    expect_true(file.exists(a))
  }
  # French messages for French templates
  expect_match(TESefficacy:::.msg("dup_id", "fr", "X"), "^Code patient en double")
})

test_that("ASTER runs when available", {
  skip_if_not(aster_available())
  s <- simulate_tes(60, seed = 4)
  cl <- clinical_from_df(s$clinical); ge <- genotypes_from_df(s$genotypes, clinical_ids = cl$data$id)
  prep <- prepare_tes(cl, ge)
  a <- run_aster(prep$pairs, prep$geno, prep$who, prep$clin)
  x <- merge(a$prob, s$truth)
  expect_gt(mean(x$p_rec[x$true_outcome == "REC"]), mean(x$p_rec[x$true_outcome == "NEW"]))
})
