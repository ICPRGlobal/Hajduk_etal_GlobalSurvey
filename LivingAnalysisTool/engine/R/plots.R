# R/plots.R ------------------------------------------------------------
# Shared figure theme and palettes.
#
# The colour ramps interpolate between fixed endpoints to however many groups
# are in the current pool, so adding a site never requires editing a list of
# colours by hand.

suppressMessages({
  library(ggplot2)
  library(dplyr)
})

ICPR_REF_RAMP <- c("#012929", "#00383D", "#005E66", "#00838F",
                   "#00A8B8", "#00CEE0", "#0AEBFF", "#99F7FF")
ICPR_PER_RAMP <- c("#290410", "#3D0500", "#660800", "#8F0C00",
                   "#B81000", "#E01200", "#FF1E0A", "#FFA199")

#' Country colours that stretch to however many groups are present.
icpr_palette <- function(groups, ramp = ICPR_REF_RAMP) {
  n <- length(groups)
  cols <- grDevices::colorRampPalette(ramp)(max(n, 2))[seq_len(n)]
  setNames(cols, groups)
}

#' Colour that marks a newly contributed site against the published baseline.
ICPR_NEW_SITE  <- "#FF9F1C"   # orange

theme_icpr <- function(base_size = 15) {
  theme_minimal(base_size = base_size) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major = element_line(linewidth = 0.25, colour = "grey92"),
          strip.text  = element_text(face = "bold"),
          plot.title  = element_text(face = "bold", size = base_size + 1),
          plot.subtitle = element_text(colour = "grey35", size = base_size - 1))
}

#' Ridgeline distributions of R-GPTS subscale totals by country, with the
#' Freeman et al. (2021) non-clinical reference band shaded behind.
plot_score_distributions <- function(df, score = c("refSum", "perSum"),
                                     norms = NULL, highlight = NULL) {
  score <- match.arg(score)
  if (!requireNamespace("ggridges", quietly = TRUE)) {
    stop("Package 'ggridges' is required for the distribution figure.", call. = FALSE)
  }

  lab  <- if (score == "refSum") "Ideas of reference" else "Persecutory ideation"
  ramp <- if (score == "refSum") ICPR_REF_RAMP else ICPR_PER_RAMP

  d <- df %>%
    filter(!is.na(.data[[score]])) %>%
    mutate(country = forcats::fct_reorder(country, .data[[score]], .fun = stats::median))

  pal <- icpr_palette(levels(d$country), ramp)
  if (!is.null(highlight)) pal[names(pal) %in% highlight] <- ICPR_NEW_SITE

  p <- ggplot(d, aes(x = .data[[score]], y = country, fill = country))

  if (!is.null(norms)) {
    m  <- if (score == "refSum") norms$ref_mean else norms$per_mean
    s  <- if (score == "refSum") norms$ref_sd   else norms$per_sd
    p <- p + annotate("rect", xmin = max(0, m - s), xmax = m + s,
                      ymin = -Inf, ymax = Inf, fill = "black", alpha = 0.10)
  }

  p +
    ggridges::geom_density_ridges(
      jittered_points = TRUE, quantile_lines = TRUE, quantiles = 2,
      point_shape = "|", point_size = 1, point_alpha = 0.4, alpha = 0.75,
      vline_color = "black",
      position = ggridges::position_points_jitter(width = 0.05, height = 0)
    ) +
    scale_fill_manual(values = pal) +
    scale_x_continuous(limits = c(0, max(d[[score]], na.rm = TRUE))) +
    labs(x = lab, y = NULL,
         caption = if (!is.null(norms)) "Shaded band: Freeman et al. (2021) non-clinical mean ± 1 SD" else NULL) +
    ggridges::theme_ridges() +
    theme(legend.position = "none", panel.grid = element_blank())
}

#' Horizontal bar of by-country random slopes, optionally highlighting a site.
plot_country_slopes <- function(slopes, value, xlab, highlight = NULL) {
  slopes <- slopes %>%
    mutate(is_new = country %in% (highlight %||% character(0)))
  ggplot(slopes, aes(x = forcats::fct_reorder(country, .data[[value]]),
                     y = .data[[value]], fill = is_new)) +
    geom_col(colour = "black", linewidth = 0.3) +
    coord_flip() +
    scale_fill_manual(values = c(`FALSE` = "grey80", `TRUE` = ICPR_NEW_SITE),
                      guide = "none") +
    labs(x = NULL, y = xlab) +
    theme_icpr()
}

# Network figures -------------------------------------------------------------

#' Draw one estimated network, optionally on a shared layout.
#'
#' Node size is scaled by expected influence, as in the published figures, and
#' colour marks the sign of the node's expected influence.
plot_icpr_network <- function(net, layout = NULL, title = NULL, threshold = 0.05) {
  if (is.null(net)) {
    plot.new(); title(main = paste0(title, "\n(not estimated)")); return(invisible(NULL))
  }
  g    <- net$graph
  ei   <- qgraph::centrality(g)$OutExpectedInfluence
  rng  <- range(ei, na.rm = TRUE)
  vsz  <- if (diff(rng) > 0) 5 + (ei - rng[1]) / diff(rng) * 8 else rep(7, length(ei))

  qgraph::qgraph(g,
                 layout    = if (is.null(layout)) "spring" else layout,
                 labels    = colnames(g),
                 title     = title,
                 threshold = threshold,
                 vsize     = vsz,
                 color     = ifelse(ei >= 0, "#BFD7EA", "#F3D9DA"),
                 border.color = "grey30",
                 label.cex = 1.1,
                 repulsion = 0.9,
                 DoNotPlot = FALSE)
}

#' Shared spring layout so several networks can be compared node for node.
shared_layout <- function(net) {
  if (is.null(net)) return(NULL)
  qgraph::qgraph(net$graph, layout = "spring", DoNotPlot = TRUE)$layout
}

#' The published "every country, with the pooled network picked out" line plot.
plot_group_profile <- function(tbl, value, focal, pooled_label = "ALL",
                               ylab = value, order_by = pooled_label) {
  ord <- tbl %>%
    filter(group == order_by) %>%
    arrange(.data[[value]]) %>%
    pull(code)
  if (!length(ord)) ord <- sort(unique(tbl$code))

  d <- tbl %>%
    mutate(code = factor(code, levels = ord),
           kind = case_when(group == focal        ~ "This site",
                            group == pooled_label ~ "All sites",
                            TRUE                  ~ "Other sites"),
           kind = factor(kind, levels = c("This site", "All sites", "Other sites")))

  ggplot(d, aes(code, .data[[value]], group = group)) +
    geom_hline(yintercept = 0, linewidth = 0.4, colour = "grey60") +
    geom_line(data = ~ filter(.x, kind == "Other sites"),
              colour = "grey75", linewidth = 0.4, alpha = 0.8) +
    geom_point(data = ~ filter(.x, kind == "Other sites"),
               colour = "grey70", size = 1.1) +
    geom_line(data = ~ filter(.x, kind == "All sites"),
              colour = "black", linewidth = 1.1) +
    geom_point(data = ~ filter(.x, kind == "All sites"),
               colour = "black", size = 2.6) +
    geom_line(data = ~ filter(.x, kind == "This site"),
              colour = ICPR_NEW_SITE, linewidth = 1.1) +
    geom_point(data = ~ filter(.x, kind == "This site"),
               colour = ICPR_NEW_SITE, size = 2.6) +
    coord_flip() +
    labs(x = NULL, y = ylab,
         caption = "Orange: this site. Black: all sites pooled. Grey: each other site.") +
    theme_icpr()
}

#' Forest plot of an estimate with a confidence interval, one row per comparison.
#'
#' Rows in `focal_rows` are drawn in orange, rows in `emphasis_rows` in black,
#' the rest in grey. With `facet`, each panel has its own rows, sorted by the
#' estimate within that panel.
plot_forest <- function(d, y, est, lo, hi, focal_rows = NULL, emphasis_rows = NULL,
                        xlab = "Estimate", vline = 0, facet = NULL, base_size = 15) {
  sep <- "\u001f"
  d <- d %>%
    mutate(.kind = case_when(.data[[y]] %in% focal_rows    ~ "focal",
                             .data[[y]] %in% emphasis_rows ~ "emph",
                             TRUE                          ~ "other"),
           .row  = if (is.null(facet)) as.character(.data[[y]])
                   else paste(.data[[y]], .data[[facet]], sep = sep))

  p <- ggplot(d, aes(.data[[est]], stats::reorder(.row, .data[[est]]))) +
    geom_vline(xintercept = vline, linetype = 2, colour = "grey55") +
    geom_errorbarh(aes(xmin = .data[[lo]], xmax = .data[[hi]], colour = .kind),
                   height = 0.22, linewidth = 0.5) +
    geom_point(aes(colour = .kind, size = .kind)) +
    scale_y_discrete(labels = function(x) sub(paste0(sep, ".*$"), "", x)) +
    scale_colour_manual(values = c(other = "grey45", emph = "black", focal = ICPR_NEW_SITE),
                        guide = "none") +
    scale_size_manual(values = c(other = 1.6, emph = 2.6, focal = 3.1), guide = "none") +
    labs(x = xlab, y = NULL) +
    theme_icpr(base_size)
  if (!is.null(facet)) p <- p + facet_wrap(stats::as.formula(paste("~", facet)), scales = "free")
  p
}
