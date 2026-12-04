mk_patient <- function(...) {
  d <- clinical_dictionary()
  r <- setNames(as.list(rep(NA, nrow(d))), d$key)
  r$id <- "P1"; r$site <- "S"; r$drug <- "AL"; r$age_years <- 5; r$sex <- "F"; r$weight_kg <- 18
  for (v in c("d0", "d1", "d2", "d3", "d7", "d14", "d21", "d28")) {
    r[[paste0("parasitemia_", v)]] <- if (v == "d0") 10000 else if (v == "d1") 2000 else 0
    r[[paste0("fever_", v)]] <- 0
  }
  args <- list(...)
  for (k in names(args)) r[[k]] <- args[[k]]
  as.data.frame(r, stringsAsFactors = FALSE)
}
cls <- function(...) classify_who(clinical_from_df(mk_patient(...))$data)

test_that("WHO classification", {
  expect_equal(cls()$who_class, "ACPR")
  expect_equal(cls(parasitemia_d2 = 20000)$who_class, "ETF")
  expect_equal(cls(parasitemia_d3 = 3000)$who_class, "ETF")                  # >= 25% of D0
  expect_equal(cls(parasitemia_d3 = 100, fever_d3 = 1)$who_class, "ETF")
  expect_equal(cls(parasitemia_d3 = 100)$who_class, "ACPR")                  # D3 low, afebrile: not ETF
  x <- cls(parasitemia_d14 = 500, fever_d14 = 1); expect_equal(c(x$who_class, x$failure_day), c("LCF", "14"))
  x <- cls(parasitemia_d14 = 500); expect_equal(c(x$who_class, x$failure_day), c("LPF", "14"))
  # earliest event wins: LPF day 7 then LCF day 14 -> LPF day 7
  x <- cls(parasitemia_d7 = 200, parasitemia_d14 = 500, fever_d14 = 1)
  expect_equal(c(x$who_class, x$failure_day), c("LPF", "7"))
  # unscheduled febrile visit day 5 before scheduled LCF day 7 -> LCF day 5
  x <- cls(day_u1 = 5, parasitemia_u1 = 300, fever_u1 = 1, parasitemia_d7 = 400, fever_d7 = 1)
  expect_equal(c(x$who_class, x$failure_day), c("LCF", "5"))
  x <- cls(parasitemia_d28 = NA, fever_d28 = NA); expect_equal(c(x$who_class, x$time), c("LFU", "21"))
  expect_equal(cls(exclusion_code = "WTH")$who_class, "WTH")
})

test_that("visits beyond day 42 and extra unscheduled visits are detected", {
  df <- mk_patient(drug = "MQ")
  df$day_d63 <- 63; df$parasitemia_d63 <- 0; df$fever_d63 <- 0
  df$day_u5 <- 50; df$parasitemia_u5 <- 800; df$fever_u5 <- 1
  drugs <- rbind(default_drugs(), data.frame(drug = "MQ", name = "AS-MQ", follow_up_days = 63,
                                             artemisinin = "artesunate", doses_per_day = 1))
  r <- clinical_from_df(df, drugs)
  expect_false(any(r$issues$level == "error"))
  x <- classify_who(r$data, drugs)
  expect_equal(c(x$who_class, x$failure_day), c("LCF", "50"))
  # missing end-of-follow-up visit column is an error
  r2 <- clinical_from_df(mk_patient(drug = "MQ"), drugs)
  expect_true(any(r2$issues$level == "error"))
})

test_that("categorical (amplicon) markers are matched exactly", {
  g <- data.frame(id = c("A", "A", "B", "B"), day = c(0, 21, 0, 28),
                  cpmp_1 = c("cpmp-1", "cpmp-1", "cpmp-3", "cpmp-7"), cpmp_2 = c("cpmp-4", NA, NA, NA),
                  csp_1 = c("csp-2", "csp-2", "csp-1", "csp-5"),
                  ama1_1 = c("ama-9", "ama-9", "ama-2", "ama-2"))
  ge <- genotypes_from_df(g)
  expect_true(all(c("cpmp", "csp", "ama1") %in% ge$markers$marker[ge$markers$binning_method == "exact"]))
  who <- data.frame(id = c("A", "B"), site = "S", drug = "AL", arm = "S - AL", who_class = "LPF",
                    failure_day = c(21, 28), end_day = 28, time = c(21, 28))
  pr <- recurrence_pairs(who, ge)
  mc <- match_counting(pr, ge)
  expect_equal(mc$call_loose, c("R", "NI"))
  expect_equal(mc$call_strict, c("R", "NI"))
})

test_that("KM censoring follows WHO 2009 appendix 9", {
  s <- simulate_tes(20, seed = 2)$clinical
  s$exclusion_code <- NA; s$exclusion_day <- NA
  s$exclusion_code[1] <- "WTH"; s$exclusion_day[1] <- 16
  s$exclusion_code[2] <- "SPP"; s$exclusion_day[2] <- 21
  for (v in c("d1", "d2", "d3", "d7", "d14")) s[2, paste0("parasitemia_", v)] <- 0   # no failure before the other species
  s$exclusion_code[3] <- "VIO"; s$day_u1[3] <- 17; s$parasitemia_u1[3] <- 0
  w <- classify_who(clinical_from_df(s)$data)
  expect_equal(w$time[1], 14)                       # last scheduled visit on or before withdrawal
  expect_equal(w$time[2], 21)                       # day of other-species infection
  expect_true(w$time[3] %in% c(0, 1, 2, 3, 7, 14, 21, 28))  # unscheduled day 17 not used
})
