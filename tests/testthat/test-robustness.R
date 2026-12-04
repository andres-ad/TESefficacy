s <- simulate_tes(40, seed = 7)
st <- default_settings(); st$n_draws <- 20
run_all <- function(clin, geno = s$genotypes, conc = s$concentration, settings = st, bands = default_dosing_bands()) {
  cl <- clinical_from_df(clin)
  expect_false(any(cl$issues$level == "error"))
  ge <- if (!is.null(geno)) genotypes_from_df(geno, clinical_ids = cl$data$id)
  co <- if (!is.null(conc)) concentration_from_df(conc, cl$data$id)
  res <- finalize_tes(prepare_tes(cl, ge, co, bands = bands, settings = settings))
  for (t in res$tables) expect_s3_class(tes_flextable(t, arm_order(res$who, res$drugs)), "flextable")
  for (p in list(plot_km(res), plot_forest(res), plot_probabilities(res), plot_concentration(res)))
    if (!is.null(p)) expect_s3_class(p, "ggplot")
  f <- tempfile(fileext = ".xlsx"); export_xlsx(res, f); expect_true(file.exists(f))
  res
}
drop_cols <- function(df, pat) df[, !grepl(pat, names(df)), drop = FALSE]

test_that("analysis runs when optional data are missing", {
  C <- s$clinical
  r <- run_all(C, geno = NULL, conc = NULL); expect_length(r$methods, 0)
  run_all(drop_cols(C, "^hb_"))
  run_all(drop_cols(C, "^(age_years|sex|weight_kg)$"))
  r <- run_all(drop_cols(C, "^site$")); expect_equal(unique(r$who$site), "All")
  run_all(drop_cols(C, "^fever_"))
  run_all(C[C$drug == "ASAQ", ], conc = NULL)
  run_all(C, geno = transform(s$genotypes, id = paste0("X", id)))
  run_all(C, geno = drop_cols(s$genotypes, "pcr_density"))
  run_all(C, bands = default_dosing_bands()[default_dosing_bands()$drug != "AL", ])
  run_all(C, geno = drop_cols(s$genotypes, "^(K1|MAD20|RO33|FC27|IC)_"))
  N <- C; for (k in grep("^parasitemia_d(7|14|21|28|35|42)$", names(N), value = TRUE)) N[[k]][!is.na(N[[k]])] <- 0
  r <- run_all(N); expect_false(any(r$who$who_class %in% c("LCF", "LPF")))
})

test_that("parasitaemia recorded as positive/negative only", {
  P <- s$clinical
  for (k in grep("^parasitemia_", names(P), value = TRUE)) P[[k]] <- ifelse(is.na(P[[k]]), NA, ifelse(P[[k]] > 0, "pos", "neg"))
  full <- classify_who(clinical_from_df(s$clinical)$data)
  pos <- classify_who(clinical_from_df(P)$data)
  # late failures are identical; only density-based ETF can differ
  late <- full$who_class %in% c("LCF", "LPF")
  expect_equal(pos$who_class[late], full$who_class[late])
  expect_equal(pos$failure_day[late], full$failure_day[late])
})

test_that("multivariable concentration model", {
  r <- run_all(s$clinical)
  t <- r$tables$t10e
  expect_false(is.null(t))
  expect_true(any(grepl("global", t$data$Variable)))
  expect_true(any(grepl("Dose", t$data$Variable)))
  st2 <- st; st2$conc_covariates <- c("age", "sex"); st2$conc_mvr_pop <- "all"
  r2 <- run_all(s$clinical, settings = st2)
  expect_true(any(grepl("Outcome", r2$tables$t10e$data$Variable)))
  # GMR from lm on log scale
  d <- conc_data(r); d <- d[d$outcome == "ACPR" & d$d7_conc > 0, ]
  m <- lm(log(d7_conc) ~ factor(site), data = d)
  expect_equal(r$tables$t10e$data$`Crude GMR (95% CI)`[2] != "", TRUE)
})
