test_that("km_at reproduces survfit (log-log)", {
  set.seed(5)
  for (k in 1:50) {
    n <- sample(20:120, 1)
    t <- sample(1:42, n, replace = TRUE); e <- rbinom(n, 1, 0.15); te <- 28
    if (sum(e[t <= te]) == 0) next
    a <- km_at(t, e, te)
    s <- summary(survival::survfit(survival::Surv(t, e) ~ 1, conf.type = "log-log"), times = te, extend = TRUE)
    expect_equal(unname(a[c("surv", "lower", "upper", "n_risk")]), c(s$surv, s$lower, s$upper, s$n.risk), tolerance = 1e-10)
  }
})

test_that("no events gives exact one-sided lower bound", {
  a <- km_at(rep(28, 50), rep(0, 50), 28)
  expect_equal(a[["surv"]], 1)
  expect_equal(a[["lower"]], 0.025^(1 / 50))
})

test_that("Clopper-Pearson interval", {
  ci <- cp_interval(45, 50)
  expect_equal(unname(ci), c(0.9, stats::qbeta(0.025, 45, 6), stats::qbeta(0.975, 46, 5)))
})
