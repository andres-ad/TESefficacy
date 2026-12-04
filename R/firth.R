# Firth's penalised logistic regression (Heinze & Schemper 2002), with
# profile penalised-likelihood confidence intervals and likelihood-ratio
# p-values, as in the logistf package.

.firth_pll <- function(X, y, beta, off = 0) {
  eta <- drop(X %*% beta) + off
  p <- stats::plogis(eta)
  w <- p * (1 - p)
  inf <- crossprod(X * sqrt(w))
  ld <- determinant(inf, logarithm = TRUE)$modulus
  sum(y * stats::plogis(eta, log.p = TRUE) + (1 - y) * stats::plogis(-eta, log.p = TRUE)) + 0.5 * as.numeric(ld)
}

# Fit with optional coefficient `fix` held at `value` (penalty uses the full design)
.firth_fit <- function(X, y, fix = NULL, value = 0, maxit = 100, tol = 1e-8) {
  k <- ncol(X)
  beta <- rep(0, k); if (!is.null(fix)) beta[fix] <- value
  free <- setdiff(seq_len(k), fix)
  pll <- .firth_pll(X, y, beta)
  for (it in seq_len(maxit)) {
    eta <- drop(X %*% beta); p <- stats::plogis(eta); w <- p * (1 - p)
    inf <- crossprod(X * sqrt(w))
    inv <- tryCatch(solve(inf), error = function(e) MASS_ginv(inf))
    h <- rowSums((X %*% inv) * X) * w
    U <- crossprod(X, y - p + h * (0.5 - p))
    step <- rep(0, k)
    step[free] <- tryCatch(solve(inf[free, free, drop = FALSE], U[free]), error = function(e) MASS_ginv(inf[free, free, drop = FALSE]) %*% U[free])
    mx <- max(abs(step)); if (mx > 5) step <- step * 5 / mx
    s <- 1
    repeat {
      nb <- beta + s * step
      npll <- .firth_pll(X, y, nb)
      if (is.finite(npll) && npll >= pll - 1e-12 || s < 1e-6) break
      s <- s / 2
    }
    beta <- nb; conv <- abs(npll - pll) < tol && max(abs(s * step)) < 1e-6
    pll <- npll
    if (conv) break
  }
  list(beta = beta, pll = pll, vcov = tryCatch(solve(inf), error = function(e) MASS_ginv(inf)))
}

MASS_ginv <- function(m) { s <- svd(m); d <- ifelse(s$d > 1e-10 * max(s$d), 1 / s$d, 0); s$v %*% (d * t(s$u)) }

#' Firth logistic regression
#'
#' @param formula model formula; @param data data frame
#' @param terms coefficients for which profile CIs and LR p-values are computed
#'   (default: all but the intercept)
#' @return data.frame(term, estimate, lower, upper, p) on the log-odds scale
#' @export
firth_logistic <- function(formula, data, terms = NULL, level = 0.95) {
  mf <- stats::model.frame(formula, data)
  X <- stats::model.matrix(formula, mf); y <- stats::model.response(mf)
  y <- as.numeric(if (is.factor(y)) y == levels(y)[2] else y)
  full <- .firth_fit(X, y)
  if (is.null(terms)) terms <- setdiff(colnames(X), "(Intercept)")
  crit <- stats::qchisq(level, 1)
  out <- lapply(terms, function(tm) {
    j <- match(tm, colnames(X))
    b <- full$beta[j]; se <- sqrt(full$vcov[j, j])
    dev <- function(v) 2 * (full$pll - .firth_fit(X, y, fix = j, value = v)$pll)
    f <- function(v) dev(v) - crit
    find <- function(dir) {
      lo <- b; hi <- b + dir * max(se, 0.1)
      for (k in 1:30) { if (f(hi) > 0) break; lo <- hi; hi <- b + dir * max(se, 0.1) * 2^k }
      if (f(hi) <= 0) return(dir * Inf)
      stats::uniroot(f, sort(c(lo, hi)), tol = 1e-6)$root
    }
    data.frame(term = tm, estimate = b, lower = find(-1), upper = find(1),
               p = stats::pchisq(max(dev(0), 0), 1, lower.tail = FALSE), stringsAsFactors = FALSE)
  })
  res <- do.call(rbind, out)
  attr(res, "n") <- length(y); attr(res, "events") <- sum(y); attr(res, "k") <- ncol(X) - 1
  res
}
