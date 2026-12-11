test_that("exact vs tolerance matching", {
  mk <- default_markers()
  al0 <- data.frame(id = "p1", day = 0, marker = c("K1", "FC27", "POLYA"), locus = c("msp1", "msp2", "POLYA"),
                    allele = c("200", "300", "150"), size = c(200, 300, 150))
  alr <- transform(al0, day = 14, size = c(202, 300, 153), allele = c("202", "300", "153"))
  loci <- c("msp1", "msp2", "POLYA")
  mt <- mk; mt$match_tol_bp <- mt$tolerance_bp
  expect_equal(unname(TESefficacy:::.compare_pair(al0, alr, mt, loci)), c("R", "R", "R"))
  me <- mk; me$match_tol_bp <- 0
  expect_equal(unname(TESefficacy:::.compare_pair(al0, alr, me, loci)), c("NI", "R", "NI"))
  # binned detection
  g <- list(alleles = rbind(al0, alr), markers = mk)
  g$alleles$size <- c(200, 300, 150, 209, 312, 153)
  ck <- allele_size_check(g, mk)
  expect_true(all(ck$sizes == "binned"))
  g$alleles$size[1] <- 200.4
  expect_equal(allele_size_check(g, mk)$sizes[ck$marker == "K1"], "raw")
  m2 <- matching_markers(mk, g, "auto")
  expect_equal(m2$match_tol_bp[m2$marker == "K1"], 2)
  expect_equal(m2$match_tol_bp[m2$marker == "POLYA"], 0)
  expect_equal(m2$tolerance_bp, mk$tolerance_bp)   # MalReBay repeat lengths unchanged
})

test_that("pairwise bins are never wider than the tolerance; chained can be", {
  mk <- default_markers(); mk$match_tol_bp <- mk$tolerance_bp
  al <- data.frame(id = paste0("s", 1:5), day = 0, marker = "K1", locus = "msp1", allele = NA,
                   size = c(200, 202, 204, 206, 220))
  bp <- attr(bin_alleles(al, mk, "pairwise"), "bins")
  bc <- attr(bin_alleles(al, mk, "chained"), "bins")
  expect_true(all(bp$width <= 2))
  expect_equal(max(bc$width), 6)
  expect_equal(nrow(bp), 3)
})

test_that("diversity: sample-size corrected He and matching sensitivity", {
  s <- simulate_tes(60, seed = 2)
  cl <- clinical_from_df(s$clinical); ge <- genotypes_from_df(s$genotypes, clinical_ids = cl$data$id)
  st <- default_settings(); st$n_draws <- 20
  prep <- prepare_tes(cl, ge, NULL, settings = st)
  dv <- marker_diversity(prep)
  fr <- attr(dv, "freq")
  x <- fr[fr$site == dv$site[1] & fr$locus == dv$locus[1] & fr$family == dv$family[1], ]
  N <- dv$n_detections[1]
  expect_equal(N, sum(x$n))
  expect_equal(dv$he[1], N / (N - 1) * (1 - sum(x$freq^2)))
  expect_true(all(dv$he <= 1, na.rm = TRUE))
  expect_true("All sites" %in% dv$site)
  expect_true(all(c("K1", "MAD20", "FC27") %in% dv$family))
  # family frequencies sum to 1 within each unit
  sm <- aggregate(freq ~ site + locus + family, fr, sum)
  expect_true(all(abs(sm$freq - 1) < 1e-9))
  ms <- matching_sensitivity(prep)
  expect_true(all(c("loci", "pairs", "efficacy") %in% names(ms)))
  expect_true(all(c("who_2of3_exact", "who_2of3_tolerance", "who_3of3_one_bin_msp") %in% ms$efficacy$method))
  # exact is never more permissive than a tolerance
  expect_false(any(ms$loci$call_exact == "R" & ms$loci$call_variant == "NI"))
  # one-bin variant: poly-alpha exact, msp1/msp2 3 bp
  expect_equal(ms$tolerances$one_bin_msp[ms$tolerances$marker == "POLYA"], 0)
  expect_equal(ms$tolerances$one_bin_msp[ms$tolerances$marker == "K1"], 3)
  d <- matching_sensitivity(prep, ids = ms$pairs$id[1])$detail
  expect_equal(unique(d$id), ms$pairs$id[1])
  # grid check and snapping
  g <- prep$geno; g$alleles$size[1] <- g$alleles$size[1] + 1
  og <- allele_grid_check(g, step = 3)
  expect_true(nrow(og) >= 1)
  sn <- snap_alleles(g, step = 3)
  expect_equal(nrow(allele_grid_check(sn, step = 3)), sum(!og$within_window))
  bs <- allele_bin_summary(prep$geno)
  expect_true(all(bs$widest_pairwise <= bs$tolerance_bp))
  p2 <- with_allele_matching(prep, "tolerance")
  expect_true(all(p2$markers$match_tol_bp[p2$markers$binning_method != "exact"] == p2$markers$tolerance_bp[p2$markers$binning_method != "exact"]))
  skip_if_not(aster_available())
  a1 <- run_aster_prep(prep); a2 <- run_aster_prep(prep, coi = "highest")
  expect_equal(a2$params[[1]]$coi_rule, "highest")
  expect_true(all(a2$prob$p_rec >= 0 & a2$prob$p_rec <= 1))
})

test_that("sensitivity bundle, Excel export, snapping in prepare_tes, Sites template", {
  s <- simulate_tes(60, seed = 2)
  cl <- clinical_from_df(s$clinical); ge <- genotypes_from_df(s$genotypes, clinical_ids = cl$data$id)
  co <- concentration_from_df(s$concentration, cl$data$id)
  st <- default_settings(); st$n_draws <- 20; st$conc_lloq <- 0.0391; st$conc_blq <- "none"
  r <- finalize_tes(prepare_tes(cl, ge, co, settings = st))
  x <- sensitivity_analyses(r)
  expect_true(all(c("size_check", "allele_bins", "matching", "blq_checks", "blq") %in% names(x)))
  f <- tempfile(fileext = ".xlsx"); export_sensitivity(x, f)
  expect_true(all(c("matching_efficacy", "blq_firth") %in% openxlsx::getSheetNames(f)))
  expect_true(is.data.frame(matching_efficacy_wide(x$matching$efficacy)))
  # main analysis unchanged by giving the LLOQ when values are kept as reported
  st2 <- st; st2$conc_lloq <- NA
  r2 <- finalize_tes(prepare_tes(cl, ge, co, settings = st2))
  expect_equal(conc_failure_models(r)$or, conc_failure_models(r2)$or)
  # snapping
  ge2 <- ge; ge2$alleles$size[1] <- ge2$alleles$size[1] + 1
  st3 <- st; st3$snap_alleles <- TRUE
  p3 <- prepare_tes(cl, ge2, NULL, settings = st3)
  expect_true(any(grepl("moved to it", p3$issues$message)))
  expect_true(nrow(attr(p3$geno, "snapped")) >= 1)
  # Sites sheet in the clinical template
  ft <- tempfile(fileext = ".xlsx"); write_template("clinical", ft, "en")
  expect_true("Sites" %in% readxl::excel_sheets(ft))
  expect_true(all(c("site", "transmission_stratum", "age_eligibility") %in% names(read_site_info(ft))))
})

test_that("allele grid offset is estimated per allelic family", {
  al <- data.frame(id = paste0("s", 1:8), day = 0,
                   marker = c(rep("K1", 4), rep("FC27", 4)), locus = c(rep("msp1", 4), rep("msp2", 4)),
                   allele = NA, size = c(184, 187, 193, 195, 300, 303, 309, 310))
  al$allele <- as.character(al$size)
  g <- list(alleles = al, markers = default_markers())
  og <- allele_grid_check(g)
  # K1 sizes are 3n + 1 (184, 187, 193): only 195 is off; FC27 3n: only 310 is off
  expect_setequal(og$size, c(195, 310))
  expect_equal(og$nearest[og$size == 195], 196)
  off <- attr(og, "offsets")
  expect_equal(off$offset[off$group == "K1"], 1)
  expect_equal(off$offset[off$group == "FC27"], 0)
  sn <- snap_alleles(g)
  expect_equal(nrow(allele_grid_check(sn)), 0)
})

test_that("diversity and ASTER frequency settings", {
  skip_if_not(requireNamespace("dcifer", quietly = TRUE))
  s <- simulate_tes(60, seed = 2)
  cl <- clinical_from_df(s$clinical); ge <- genotypes_from_df(s$genotypes, clinical_ids = cl$data$id)
  st <- default_settings(); st$n_draws <- 20; st$diversity_freq <- "mle"
  prep <- prepare_tes(cl, ge, NULL, settings = st)
  dv <- marker_diversity(prep)
  expect_equal(attr(dv, "freq_method"), "mle")
  fr <- attr(dv, "freq")
  sm <- aggregate(freq ~ site + locus + family, fr, sum)
  expect_true(all(abs(sm$freq - 1) < 1e-6))
  expect_true(all(dv$he <= 1, na.rm = TRUE))
  dv2 <- marker_diversity(prep, freq = "detection")
  expect_false(isTRUE(all.equal(dv$he, dv2$he)))
  # detection frequencies from dcifer-formatted data
  d <- dcifer::formatDat(data.frame(s = c("a", "a", "b"), l = "x", a = c("1", "2", "1")), svar = "s", lvar = "l", avar = "a")
  f <- allele_freqs(d, c(2, 1), "detection")
  expect_equal(unname(f$x[c("1", "2")]), c(2, 1) / 3)
  skip_if_not(aster_available())
  a <- run_aster_prep(prep, freq = "detection")
  expect_equal(a$params[[1]]$freq_method, "detection")
})
