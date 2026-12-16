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

test_that("Supplementary File: fixed numbering, landscape wide tables, abbreviations", {
  r <- .sim_res_b()
  b <- TESefficacy:::.supp_blocks(r, setdiff(supplementary_sections(), "main"), NULL, 6.5)
  tabs <- Filter(function(x) x$type == "table", b)
  nums <- vapply(tabs, function(x) x$number, "")
  expect_true(all(c("S1", "S2", "S3", "S4", "S5", "S6", "S7", "S8") %in% nums))
  expect_equal(nums[nums %in% sprintf("S%d", 1:9)], sort(nums[nums %in% sprintf("S%d", 1:9)]))   # in order of appearance
  expect_equal(nums[1:2], c("SM1", "SM2"))
  expect_true(all(vapply(tabs[nums %in% c("S2", "S3", "S5", "S6")], function(x) isTRUE(x$landscape), TRUE)))
  s5 <- tabs[[which(nums == "S5")]]
  expect_true(any(grepl("^Abbreviations: ", s5$tab$footnote)))
  figs <- vapply(Filter(function(x) x$type == "figure", b), function(x) x$label, "")
  expect_true(all(c("Figure S1. ", "Figure S2. ", "Figure S4. ") %in% figs))
  fn <- sub("^Figure (S[0-9]+)[a-z]?\\. $", "\\1", figs[grepl("^Figure S[0-9]", figs)])
  expect_equal(fn, fn[order(as.integer(sub("S", "", fn)))])                                    # in order of appearance
  expect_false(any(grepl("iterations|0, 10, 1000", vapply(Filter(function(x) x$type == "p", b), function(x) x$text, ""))))
})

test_that("italics split", {
  sp <- TESefficacy:::.split_ital("Alleles of msp1 and msp2, n/N, p-values; Np no")
  expect_equal(sp$txt[sp$ital], c("msp1", "msp2", "n", "N", "p"))
})

test_that("Table 2: comparisons to show and multiple-testing correction", {
  r <- .sim_res_b()
  raw <- attr(baseline_tests(r), "raw")
  bh <- baseline_tests(r, adjust = "holm")
  m <- as.matrix(raw[, -(1:2)]); ok <- !is.na(m)
  expect_equal(attr(bh, "n_tests"), sum(ok))
  adj <- m; adj[ok] <- p.adjust(m[ok], "holm")
  expect_equal(bh[["p, sites"]], ifelse(is.na(adj[, "p, sites"]), "", vapply(adj[, "p, sites"], TESefficacy:::.fp, "")))
  only_sites <- baseline_tests(r, compare = "sites")
  expect_equal(setdiff(names(only_sites), c("group", "row")), "p, sites")
  r2 <- .sim_res_b(t2_compare = "arms", p_adjust = "BH")
  expect_false("p, sites" %in% names(r2$tables$t2$data))
  expect_true(any(grepl("Benjamini-Hochberg", r2$tables$t2$footnote)))
  # Table 10g correction follows the setting
  r3 <- .sim_res_b(conc_outcome_adjust = "none")
  ct <- conc_outcome_tests(r3)
  expect_equal(ct$tests$p_adj, ct$tests$p)
})

test_that("Table 2: exact Fisher test, sites within one drug, dose only within a drug, expected-difference mark", {
  r <- .sim_res_b()
  b <- r$base; b$site <- r$who$site[match(b$id, r$who$id)]; b$drug <- r$who$drug[match(b$id, r$who$id)]
  bt <- baseline_tests(r, compare = c("sites", "sites_drug", "arms"))
  # sex between sites: exact Fisher test, same value on every call
  ok <- !is.na(b$sex)
  expect_equal(attr(bt, "raw")[["p, sites"]][1], fisher.test(table(b$site[ok], b$sex[ok]))$p.value)
  # between sites within AL
  al <- b$drug == "AL"
  expect_equal(attr(bt, "raw")[["p, sites: AL"]][bt$row == "Age (years)"], kruskal.test(b$age_years[al], factor(b$site[al]))$p.value)
  # dose: tested between sites within AL, not when drugs are mixed
  dose <- bt$row == "Artemisinin dose (mg/kg/day)"
  expect_true(nzchar(bt[["p, sites: AL"]][dose]))
  expect_equal(bt[["p, sites"]][dose], "")
  arm_cols <- grep("^p, arms: ", names(bt), value = TRUE)
  expect_true(all(bt[dose, arm_cols] == ""))
  # "*" on expected differences with p < 0.05, footnote added
  r2 <- .sim_res_b(t2_compare = c("sites_drug", "arms"), t2_site_expected = "Age (years)",
                   t2_site_expected_note = c(en = "Expected.", pt = "Esperada."))
  d <- r2$tables$t2$data
  pa <- attr(baseline_tests(r2, compare = c("sites_drug", "arms")), "p")[, "p, sites: AL"]
  age_p <- d[["p, sites: AL"]][d$row == "Age (years)" & d$group == "Median (IQR)"]
  expect_equal(endsWith(age_p, "*"), pa[2] < 0.05)
  expect_equal(any(grepl("^\\* Expected\\.$", r2$tables$t2$footnote)), pa[2] < 0.05)
  expect_true(any(grepl("AL arms only", r2$tables$t2$footnote)))
  expect_false("p, sites" %in% names(d))
})

test_that("Supplementary: dosing weight bands", {
  r <- .sim_res_b()
  bl <- TESefficacy:::.supp_blocks(r, sections = "methods", title = "x", cw = 6.5)
  tb <- Filter(function(x) identical(x$type, "table") && grepl("Dosing weight bands", x$tab$title), bl)
  expect_length(tb, 1)
  d <- tb[[1]]$tab$data
  expect_equal(nrow(d), sum(default_dosing_bands()$drug %in% unique(r$who$drug)))
  # AL 15 to < 25 kg: 40 mg twice a day, 3.2-5.3 mg/kg/day
  expect_equal(unname(unlist(d[d[[1]] == "AL" & d[[2]] == "15 to < 25", 3:6])), c("40", "2", "80", "3.2\u20135.3"))
})

test_that("Table 4: total rows for recrudescences and new infections", {
  r <- .sim_res_b()
  d <- r$tables$t4$data
  for (g in c("Recrudescences by day", "New infections by day")) {
    x <- d[d$group == g, ]
    expect_equal(x$row[1], "Total")
    num <- function(v) suppressWarnings(as.numeric(v))
    for (k in setdiff(names(x), c("group", "row"))) {
      expect_equal(num(x[[k]][1]), sum(num(x[[k]][-1]), na.rm = TRUE))
    }
  }
})

test_that("Recurrence samples are taken from day 4 onwards", {
  s <- simulate_tes(60, seed = 4)
  cl <- clinical_from_df(s$clinical); ge <- genotypes_from_df(s$genotypes, clinical_ids = cl$data$id)
  who <- classify_who(cl$data)
  pr <- recurrence_pairs(who, ge, 7)
  id <- pr$id[pr$status == "paired"][1]
  g2 <- ge
  rd <- pr$rec_day[pr$id == id]
  g2$samples$day[g2$samples$id == id & g2$samples$day == rd] <- 2   # recurrence sample mislabelled as day 2
  pr2 <- recurrence_pairs(who, g2, 7)
  expect_true(is.na(pr2$rec_day[pr2$id == id]) || pr2$rec_day[pr2$id == id] >= 4)
  expect_equal(pr2$status[pr2$id == id], "no recurrence sample")
})

test_that("Concentration by genotyped outcome: all sites only, or by site only", {
  r <- .sim_res_b()
  pa <- plot_concentration(r, "outcome_geno", panels = "all")
  ps <- plot_concentration(r, "outcome_geno", panels = "sites")
  pb <- plot_concentration(r, "outcome_geno")
  np <- function(p) if (is.null(p)) NA else length(unique(p$data$panel))
  expect_equal(np(pa), 1)
  expect_gt(np(ps), 1)
  expect_equal(np(pb), np(ps) + 1)
})
