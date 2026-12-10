.sim_res_b <- function(...) {
  s <- simulate_tes(60, seed = 4)
  cl <- clinical_from_df(s$clinical); ge <- genotypes_from_df(s$genotypes, clinical_ids = cl$data$id)
  co <- concentration_from_df(s$concentration, cl$data$id)
  st <- default_settings(); st$n_draws <- 20
  st <- utils::modifyList(st, list(...))
  finalize_tes(prepare_tes(cl, ge, co, settings = st))
}

test_that("KM table: no new-infection row in uncorrected block, no % in cells", {
  r <- .sim_res_b()
  d <- r$tables$t6$data
  expect_false(any(d$group == "Uncorrected" & d$row == "Censored: new infection"))
  expect_true(any(d$row == "Censored: withdrawn or lost to follow-up"))
  eff <- d[d$row == "KM efficacy % (95% CI)", 3]
  expect_false(any(grepl("%", eff)))
  expect_null(r$tables$t7)
  expect_null(r$efficacy$secondary)
  r2 <- .sim_res_b(secondary_outcome = TRUE)
  expect_false(is.null(r2$tables$t7))
})

test_that("Table 2 tests and Table 3 format", {
  r <- .sim_res_b()
  d <- r$tables$t2$data
  expect_true("p, sites" %in% names(d))
  expect_true(any(startsWith(names(d), "p, arms: ")))
  bt <- baseline_tests(r)
  b <- r$base; b$site <- r$who$site[match(b$id, r$who$id)]
  expect_equal(bt[["p, sites"]][bt$row == "Age (years)"], TESefficacy:::.fp(kruskal.test(b$age_years, factor(b$site))$p.value))
  t3 <- r$tables$t3$data
  expect_true(all(grepl("^[0-9]+/[0-9]+, [0-9]+%\u00a0\\([0-9]+\u2013[0-9]+\\)$", t3[[3]])))
})

test_that("indeterminate reasons", {
  r <- .sim_res_b(t4_ind_reasons = TRUE)
  ir <- indeterminate_reasons(r)
  expect_true(all(ir$reason %in% c("Recurrence sample negative or failed", "Day 0 sample missing, negative or failed",
                                   "Recurrence not genotyped", "Marker needed for the call not typed")))
})
