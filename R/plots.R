# Figures.

.theme_tes <- function() {
  ggplot2::theme_classic(base_size = 11) +
    ggplot2::theme(plot.title = ggplot2::element_text(size = 11, face = "bold"),
                   plot.subtitle = ggplot2::element_text(size = 9, colour = "#555555"),
                   plot.caption = ggplot2::element_text(size = 8, colour = "#555555", hjust = 0),
                   strip.background = ggplot2::element_blank(),
                   strip.text = ggplot2::element_text(face = "bold"),
                   legend.position = "bottom")
}

# KM step data for one arm
.km_steps <- function(time, event, end_day) {
  ok <- !is.na(time) & !is.na(event)
  f <- survival::survfit(survival::Surv(time[ok], event[ok]) ~ 1, conf.type = "log-log")
  data.frame(time = c(0, f$time), surv = c(1, f$surv),
             lower = c(1, ifelse(is.na(f$lower), f$surv, f$lower)),
             upper = c(1, ifelse(is.na(f$upper), f$surv, f$upper))) |>
    (\(x) rbind(x, data.frame(time = end_day, surv = utils::tail(x$surv, 1), lower = utils::tail(x$lower, 1),
                              upper = utils::tail(x$upper, 1))))()
}

#' Kaplan-Meier curves by drug (sites as colours) for one method
#'
#' Probabilistic methods are drawn with recurrences dichotomised at the
#' probability threshold.
#' @param method "uncorrected" or a method name in `res$methods`
#' @export
plot_km <- function(res, method = "uncorrected", outcome = "any", risk_table = TRUE) {
  s <- res$settings; w <- res$who
  r <- NULL; lbl <- "Uncorrected"
  if (method != "uncorrected") {
    m <- res$methods[[method]]
    r <- m$p; r <- ifelse(is.na(r), NA, as.numeric(r >= s$prob_threshold)); names(r) <- names(m$p)
    lbl <- m$label
  }
  st <- .patient_status(w, r, corrected = method != "uncorrected", outcome, s$early_day, s$ind)
  st <- cbind(st, w[, c("arm", "site", "drug", "end_day")])
  st <- st[st$km_in, ]
  dd <- do.call(rbind, lapply(unique(st$arm), function(a) {
    x <- st[st$arm == a, ]
    cbind(.km_steps(x$km_time, x$km_event, x$end_day[1]), site = x$site[1], drug = x$drug[1])
  }))
  ymin <- max(0.5, floor(min(dd$lower, na.rm = TRUE) * 20) / 20)
  sites <- sort(unique(st$site))
  pal <- stats::setNames(RColorBrewer::brewer.pal(max(3, length(sites)), "Set1")[seq_along(sites)], sites)
  drugs <- intersect(res$drugs$drug, unique(st$drug)); drugs <- c(drugs, setdiff(unique(st$drug), drugs))
  # same height of the number-at-risk table in every panel (the largest number of sites of
  # any drug), so the survival plots of all panels have the same height
  n_rows <- max(vapply(drugs, function(dg) length(unique(st$site[st$drug == dg])), numeric(1)))
  panel <- function(dg) {
    x <- dd[dd$drug == dg, ]; ed <- max(st$end_day[st$drug == dg])
    br <- c(0, 7, 14, 21, 28, 35, 42, 49, 56, 63); br <- br[br <= ed]
    p <- ggplot2::ggplot(x, ggplot2::aes(time, surv, colour = site)) +
      ggplot2::geom_step(ggplot2::aes(y = lower), linetype = "dotted", linewidth = 0.4, show.legend = FALSE) +
      ggplot2::geom_step(ggplot2::aes(y = upper), linetype = "dotted", linewidth = 0.4, show.legend = FALSE) +
      # show.legend = TRUE draws every site in every panel, so the legends are identical and collected once
      ggplot2::geom_step(linewidth = 0.8, show.legend = TRUE) +
      ggplot2::scale_y_continuous(labels = scales::percent_format(), limits = c(ymin, 1)) +
      ggplot2::scale_x_continuous(breaks = br, limits = c(0, ed)) +
      ggplot2::scale_colour_manual(values = pal, limits = sites, drop = FALSE) +
      ggplot2::labs(subtitle = dg, x = NULL, y = NULL, colour = "Site") +
      .theme_tes() + ggplot2::theme(plot.subtitle = ggplot2::element_text(face = "bold", colour = "black", size = 10))
    if (!risk_table) return(p + ggplot2::labs(x = "Days of follow-up"))
    sx <- st[st$drug == dg, ]
    rk <- do.call(rbind, lapply(unique(sx$site), function(si) data.frame(site = si, time = br,
            n = vapply(br, function(t) sum(sx$km_time[sx$site == si] >= t), numeric(1)))))
    rk$site <- factor(rk$site, levels = rev(sites))
    rt <- ggplot2::ggplot(rk, ggplot2::aes(time, site, label = n, colour = site)) +
      ggplot2::geom_text(size = 3, show.legend = FALSE) +
      ggplot2::scale_x_continuous(breaks = br, limits = c(0, ed)) +
      ggplot2::scale_colour_manual(values = pal, guide = "none") +
      ggplot2::labs(x = "Days of follow-up", y = NULL, subtitle = "Number at risk") +
      ggplot2::theme_classic(base_size = 9) +
      ggplot2::theme(axis.line.y = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank(),
                     plot.subtitle = ggplot2::element_text(size = 8, colour = "#555555"))
    patchwork::wrap_plots(p, rt, ncol = 1, heights = c(3, 0.55 + 0.3 * n_rows))
  }
  plots <- lapply(drugs, panel)
  out <- patchwork::wrap_plots(plots, ncol = min(2, length(plots)), guides = "collect") +
    patchwork::plot_annotation(
      title = paste0("Kaplan-Meier: probability of ACPR (", lbl, ")"),
      subtitle = if (outcome == "clinical") "Secondary outcome: clinical failure (ETF, LCF)" else NULL,
      caption = "Dotted lines: 95% CI (log-log); not shown for arms without failures (see the efficacy table).",
      theme = ggplot2::theme(plot.title = ggplot2::element_text(size = 11, face = "bold"),
                             plot.caption = ggplot2::element_text(size = 8, colour = "#555555", hjust = 0))) &
    ggplot2::theme(legend.position = "bottom")
  .tr_plot(out, s$output_lang)
}

#' Forest plot of PCR-corrected efficacy by method
#' @export
plot_forest <- function(res, analysis = c("KM", "PP"), threshold = 0.9) {
  analysis <- match.arg(analysis)
  e <- res$efficacy$primary
  e <- e[e$analysis == analysis, ]
  arms <- arm_order(res$who, res$drugs)
  e$arm <- factor(e$arm, levels = rev(arms$arm))
  e$method_label <- factor(e$method_label, levels = unique(e$method_label))
  p <- ggplot2::ggplot(e, ggplot2::aes(est, arm, colour = method_label)) +
    ggplot2::geom_vline(xintercept = threshold, linetype = "dashed", colour = "#8C1C1C") +
    ggplot2::geom_pointrange(ggplot2::aes(xmin = lower, xmax = upper),
                             position = ggplot2::position_dodge(width = 0.7), size = 0.3) +
    ggplot2::scale_x_continuous(labels = scales::percent_format()) +
    ggplot2::scale_colour_brewer(palette = "Dark2") +
    ggplot2::labs(title = paste0("Efficacy by classification method (", if (analysis == "KM") "Kaplan-Meier" else "per protocol", ")"),
                  x = "Efficacy (95% CI)", y = NULL, colour = NULL,
                  caption = paste0("Dashed line: ", 100 * threshold, "% threshold.")) +
    .theme_tes() + ggplot2::guides(colour = ggplot2::guide_legend(ncol = 2))
  .tr_plot(p, res$settings$output_lang)
}

#' Recrudescence probability per recurrence, by method
#' @export
plot_probabilities <- function(res) {
  rt <- res$recurrences
  if (is.null(rt) || !nrow(rt)) return(NULL)
  labs <- method_labels(res)
  long <- list()
  for (k in c("who_2of3", "who_3of3")) {
    if (k %in% names(rt) && any(!is.na(rt[[k]]))) long[[k]] <- data.frame(id = rt$id, arm = rt$arm, method = labs[[k]], p = call_to_p(rt[[k]]))
  }
  if ("malrebay_p" %in% names(rt)) long$m <- data.frame(id = rt$id, arm = rt$arm, method = labs[["malrebay"]], p = rt$malrebay_p)
  if ("aster_p" %in% names(rt)) long$a <- data.frame(id = rt$id, arm = rt$arm, method = labs[["aster"]], p = rt$aster_p)
  d <- do.call(rbind, long)
  if (is.null(d)) return(NULL)
  d <- d[!is.na(d$p), ]
  if (!nrow(d)) return(NULL)
  ord <- stats::aggregate(p ~ id, d, mean)
  d$id <- factor(d$id, levels = ord$id[order(ord$p)])
  p <- ggplot2::ggplot(d, ggplot2::aes(p, id, colour = method, shape = method)) +
    ggplot2::geom_vline(xintercept = res$settings$prob_threshold, linetype = "dashed", colour = "grey60") +
    ggplot2::geom_point(size = 2.2, stroke = 0.9) +
    ggplot2::scale_shape_manual(values = c(1, 2, 0, 5, 6, 4)[seq_along(unique(d$method))]) +
    ggplot2::facet_grid(arm ~ ., scales = "free_y", space = "free_y") +
    ggplot2::scale_colour_brewer(palette = "Dark2") +
    ggplot2::labs(title = "Recrudescence classification by method", x = "P(recrudescence) (calls: R = 1, NI = 0)",
                  y = NULL, colour = NULL, shape = NULL) +
    .theme_tes() + ggplot2::theme(axis.text.y = ggplot2::element_text(size = 6),
                                  strip.text.y = ggplot2::element_text(angle = 0),
                                  panel.grid.major.y = ggplot2::element_line(colour = "grey75", linetype = "dashed", linewidth = 0.3))
  .tr_plot(p, res$settings$output_lang)
}

