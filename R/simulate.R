# Simulated TES data in the template format (for demos and tests).

#' Simulate a TES with clinical, genotype and day 7 concentration data
#'
#' @param n_per_arm patients per arm
#' @param seed random seed
#' @return list(clinical, genotypes, concentration, truth); data frames use
#'   internal keys (equivalent to the English template headers)
#' @export
simulate_tes <- function(n_per_arm = 80, seed = 1) {
  set.seed(seed)
  arms <- data.frame(site = c("Site A", "Site A", "Site B", "Site B", "Site C", "Site C"),
                     drug = c("AL", "DHAP", "AL", "ASAQ", "AL", "ASPY"),
                     p_rec = c(0.04, 0.01, 0.06, 0.03, 0.10, 0.02),
                     p_new = c(0.10, 0.06, 0.15, 0.12, 0.20, 0.08),
                     stringsAsFactors = FALSE)
  drugs <- default_drugs()
  sched <- c(d0 = 0, d1 = 1, d2 = 2, d3 = 3, d7 = 7, d14 = 14, d21 = 21, d28 = 28, d35 = 35, d42 = 42)
  dict <- clinical_dictionary()

  # genotype population: allele sizes per marker
  pop <- list(K1 = seq(150, 300, by = 9), MAD20 = seq(160, 270, by = 9), RO33 = c(126, 129),
              FC27 = seq(300, 480, by = 12), IC = seq(450, 600, by = 9), POLYA = seq(144, 183, by = 3))
  fam1 <- c("K1", "MAD20", "RO33"); fam2 <- c("FC27", "IC")
  new_strain <- function() {
    f1 <- sample(fam1, 1, prob = c(.45, .35, .2)); f2 <- sample(fam2, 1)
    list(msp1 = c(f1, sample(pop[[f1]], 1)), msp2 = c(f2, sample(pop[[f2]], 1)),
         POLYA = sample(pop$POLYA, 1))
  }

  clin <- list(); geno <- list(); truth <- list(); conc <- list()
  k <- 0
  for (a in seq_len(nrow(arms))) {
    ed <- drugs$follow_up_days[drugs$drug == arms$drug[a]]
    pref <- paste0(substr(arms$site[a], 6, 6), "-", arms$drug[a], "-")
    for (j in seq_len(n_per_arm)) {
      k <- k + 1
      id <- paste0(pref, formatC(j, width = 3, flag = "0"))
      row <- setNames(as.list(rep(NA, nrow(dict))), dict$key)
      row$id <- id; row$site <- arms$site[a]; row$drug <- arms$drug[a]
      row$enrol_date <- format(as.Date("2023-11-01") + sample(0:200, 1))
      age <- round(runif(1, 0.6, 12), 2); row$age_years <- age
      row$sex <- sample(c("F", "M"), 1)
      row$weight_kg <- round(max(6, 3.5 + 2.3 * age + rnorm(1, 0, 2)), 1)
      if (runif(1) < 0.01) row$weight_kg <- 68           # implausible outlier
      p0 <- round(exp(rnorm(1, log(20000), 1.2)))
      row$hb_d0 <- round(rnorm(1, 10, 1.5), 1)
      if (runif(1) < 0.01) row$hb_d0 <- 5000              # implausible outlier
      u <- runif(1)
      outcome <- if (u < 0.02) "ETF" else if (u < 0.02 + arms$p_rec[a]) "REC" else
        if (u < 0.02 + arms$p_rec[a] + arms$p_new[a]) "NEW" else "ACPR"
      # exclusions / losses
      ex <- sample(c(NA, "WTH", "VIO", "LFU"), 1, prob = c(.93, .02, .02, .03))
      fday <- if (outcome == "REC") sample(c(14, 21, 28, if (ed == 42) 35), 1) else
        if (outcome == "NEW") sample(c(14, 21, 28, if (ed == 42) c(35, 42)), 1) else NA
      stop_day <- if (!is.na(ex)) sample(c(3, 7, 14, 21), 1) else ed
      para <- setNames(rep(NA_real_, length(sched)), names(sched))
      fev <- para
      for (v in names(sched)) {
        d <- sched[[v]]
        if (d > ed || d > stop_day) next
        if (!is.na(fday) && d > fday) next
        para[v] <- if (d == 0) p0 else if (d == 1) round(p0 * 0.2) else if (d == 2) round(p0 * runif(1, 0, 0.02)) else 0
        if (d == 2 && runif(1) < 0.5) para[v] <- 0
        fev[v] <- if (d == 0) 1 else 0
        if (outcome == "ETF" && d == 3) { para[v] <- round(p0 * 0.4) }
        if (!is.na(fday) && d == fday) {
          para[v] <- round(exp(rnorm(1, log(3000), 1)))
          fev[v] <- as.numeric(runif(1) < 0.4)
        }
      }
      if (outcome == "ETF") { para[(which(names(sched) == "d3") + 1):length(sched)] <- NA; fev[(which(names(sched) == "d3") + 1):length(sched)] <- NA }
      for (v in names(sched)) {
        row[[paste0("day_", v)]] <- if (!is.na(para[v])) sched[[v]] else NA
        row[[paste0("parasitemia_", v)]] <- para[[v]]
        row[[paste0("fever_", v)]] <- fev[[v]]
      }
      row$exclusion_code <- if (!is.na(ex) && ex != "LFU") ex else NA
      clin[[k]] <- as.data.frame(row, stringsAsFactors = FALSE, check.names = FALSE)

      truth[[k]] <- data.frame(id = id, true_outcome = outcome, failure_day = fday,
                               excluded = !is.na(ex), stop_day = stop_day)
      # genotypes for recurrences (and their day 0)
      if (outcome %in% c("REC", "NEW") && (is.na(ex) || stop_day >= fday)) {
        coi0 <- sample(1:3, 1, prob = c(.5, .35, .15))
        s0 <- replicate(coi0, new_strain(), simplify = FALSE)
        sr <- if (outcome == "REC") s0[sample(seq_len(coi0), sample(seq_len(coi0), 1))] else
          replicate(sample(1:2, 1), new_strain(), simplify = FALSE)
        mk_row <- function(strains, day, dens) {
          r <- list(id = id, day = day, pcr_density = dens)
          al <- list()
          for (s in strains) {
            al[[s$msp1[1]]] <- c(al[[s$msp1[1]]], as.numeric(s$msp1[2]) + sample(-1:1, 1))
            al[[s$msp2[1]]] <- c(al[[s$msp2[1]]], as.numeric(s$msp2[2]) + sample(-1:1, 1))
            al[["POLYA"]] <- c(al[["POLYA"]], s$POLYA)
          }
          for (m in names(al)) {
            vals <- unique(al[[m]])
            if (dens < 200) vals <- vals[runif(length(vals)) > 0.25]   # dropout at low density
            for (q in seq_along(vals)) r[[paste0(m, "_", q)]] <- vals[q]
          }
          as.data.frame(r, check.names = FALSE)
        }
        geno[[length(geno) + 1]] <- mk_row(s0, 0, round(exp(rnorm(1, log(20000), 1)), 1))
        geno[[length(geno) + 1]] <- mk_row(sr, fday, round(exp(rnorm(1, log(1500), 1.5)), 1))
      }
      if (arms$drug[a] == "AL" && outcome != "ETF" && runif(1) < 0.8) {
        lv <- exp(rnorm(1, log(if (outcome == "REC") 0.15 else 0.35), 0.7))
        conc[[length(conc) + 1]] <- data.frame(id = id, d7_conc = round(lv, 3), blq = FALSE)
      }
    }
  }
  clin <- do.call(rbind, clin)
  allcols <- unique(unlist(lapply(geno, names)))
  geno <- do.call(rbind, lapply(geno, function(g) { for (m in setdiff(allcols, names(g))) g[[m]] <- NA; g[allcols] }))
  mcols <- setdiff(allcols, c("id", "day", "pcr_density"))
  mcols <- mcols[order(sub("_[0-9]+$", "", mcols), as.integer(sub(".*_", "", mcols)))]
  geno <- geno[, c("id", "day", "pcr_density", mcols)]
  list(clinical = clin, genotypes = geno, concentration = do.call(rbind, conc),
       truth = do.call(rbind, truth))
}
