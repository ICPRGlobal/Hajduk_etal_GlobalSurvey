# R/compare.R ----------------------------------------------------------
# Positioning one site against every other site, and against the pooled norm.
#
# Two kinds of comparison, kept separate because they support different claims:
#
#   * Distributions and regression slopes have standard errors, so the focal
#     site can be tested against each other site and against a random-effects
#     pooling of the others. These are tests, FDR-corrected across sites.
#   * Network centralities and edge weights have no standard error without
#     bootstrapping the whole network, which is out of scope for a per-site run.
#     Those are reported descriptively: the focal value, the spread of the other
#     sites, and the focal site's rank. See position_against_others() in
#     network.R.

suppressMessages({
  library(dplyr); library(tibble); library(purrr); library(tidyr)
})

# Distributions ---------------------------------------------------------------

#' Hedges-corrected standardised mean difference with a confidence interval.
.smd <- function(m1, s1, n1, m2, s2, n2, conf = 0.95) {
  if (any(is.na(c(m1, s1, n1, m2, s2, n2))) || n1 < 2 || n2 < 2) {
    return(list(d = NA_real_, lo = NA_real_, hi = NA_real_))
  }
  sp <- sqrt(((n1 - 1) * s1^2 + (n2 - 1) * s2^2) / (n1 + n2 - 2))
  if (is.na(sp) || sp == 0) return(list(d = NA_real_, lo = NA_real_, hi = NA_real_))
  d  <- (m1 - m2) / sp
  J  <- 1 - 3 / (4 * (n1 + n2) - 9)          # small-sample correction
  g  <- d * J
  se <- sqrt((n1 + n2) / (n1 * n2) + g^2 / (2 * (n1 + n2)))
  z  <- stats::qnorm(1 - (1 - conf) / 2)
  list(d = g, lo = g - z * se, hi = g + z * se)
}

#' Compare one site's R-GPTS subscale distributions with every other site.
#'
#' @param scores named vector of columns to compare; the default is the two
#'   R-GPTS subscales, labelled as in the instrument (Part A / Part B).
compare_distributions <- function(data, focal, group = "country",
                                  scores = c("R-GPTS A (ideas of reference)" = "refSum",
                                             "R-GPTS B (persecutory ideation)" = "perSum")) {

  d <- analysis_sample(data)
  g <- d[[group]]

  map_dfr(names(scores), function(lab) {
    col <- scores[[lab]]
    if (!col %in% names(d)) return(NULL)

    x_focal <- d[[col]][g == focal]
    x_focal <- x_focal[!is.na(x_focal)]
    if (length(x_focal) < 3) return(NULL)

    others <- setdiff(sort(unique(stats::na.omit(g))), focal)

    per_site <- map_dfr(others, function(o) {
      x_o <- d[[col]][g == o]; x_o <- x_o[!is.na(x_o)]
      if (length(x_o) < 3) return(NULL)
      tt <- stats::t.test(x_focal, x_o)
      ks <- suppressWarnings(stats::ks.test(x_focal, x_o))
      es <- .smd(mean(x_focal), stats::sd(x_focal), length(x_focal),
                 mean(x_o),     stats::sd(x_o),     length(x_o))
      tibble(scale = lab, comparison = o, kind = "site",
             n_focal = length(x_focal), n_other = length(x_o),
             mean_focal = mean(x_focal), mean_other = mean(x_o),
             sd_focal = stats::sd(x_focal), sd_other = stats::sd(x_o),
             diff = mean(x_focal) - mean(x_o),
             d = es$d, d_lo = es$lo, d_hi = es$hi,
             t = unname(tt$statistic), p = tt$p.value, ks_p = ks$p.value)
    })

    # ...and against every other site pooled, which is the norm the paper reports
    x_norm <- d[[col]][g != focal]; x_norm <- x_norm[!is.na(x_norm)]
    tt <- stats::t.test(x_focal, x_norm)
    es <- .smd(mean(x_focal), stats::sd(x_focal), length(x_focal),
               mean(x_norm),  stats::sd(x_norm),  length(x_norm))
    norm_row <- tibble(
      scale = lab, comparison = "All other sites", kind = "norm",
      n_focal = length(x_focal), n_other = length(x_norm),
      mean_focal = mean(x_focal), mean_other = mean(x_norm),
      sd_focal = stats::sd(x_focal), sd_other = stats::sd(x_norm),
      diff = mean(x_focal) - mean(x_norm),
      d = es$d, d_lo = es$lo, d_hi = es$hi,
      t = unname(tt$statistic), p = tt$p.value,
      ks_p = suppressWarnings(stats::ks.test(x_focal, x_norm)$p.value))

    # FDR across the site-by-site family only; the norm comparison is a single
    # pre-specified contrast, is not part of that family, and so carries only
    # its uncorrected p. It treats participants as independent and so ignores
    # clustering by country: read it as descriptive.
    per_site <- per_site %>% mutate(p_fdr = stats::p.adjust(p, "fdr"))
    bind_rows(per_site, norm_row %>% mutate(p_fdr = NA_real_))
  })
}

# Regression slopes -----------------------------------------------------------

#' Fit the paper's covariate-adjusted paranoia model separately within each site.
#'
#' The published model (Methods Eq. 1) is `parz ~ agez + eduz + substusez + sex +
#' minority + data_pop + (1 | country)`. Estimating the same fixed-effect
#' structure without pooling, once per group, gives a per-site slope for each
#' predictor that can be compared across sites on its own standard error.
#'
#' @param predictors registry rows to use; defaults to the Eq. 1 set. Passing a
#'   wider set gives mutually adjusted slopes, which are NOT the published model.
within_site_models <- function(data, predictors = eq1_predictors(), group = "country",
                               outcome = "parz", min_n = 60) {

  d <- analysis_sample(data, full_battery = TRUE)
  preds <- predictors$column[predictors$column %in% names(d)]
  preds <- setdiff(preds, outcome)
  if (!length(preds)) return(tibble())

  lookup <- setNames(predictors$code, predictors$column)
  labels <- setNames(predictors$label, predictors$column)

  map_dfr(sort(unique(stats::na.omit(d[[group]]))), function(gr) {
    sub <- d[d[[group]] == gr, , drop = FALSE]
    if (nrow(sub) < min_n) return(NULL)

    # Drop predictors with no variance in this site: a site that recruited only
    # students has no sample-type contrast to estimate.
    usable <- preds[vapply(preds, function(v) {
      dplyr::n_distinct(stats::na.omit(sub[[v]])) > 1
    }, logical(1))]
    if (!length(usable)) return(NULL)

    fit <- try(stats::lm(stats::as.formula(
      paste(outcome, "~", paste(usable, collapse = " + "))), data = sub), silent = TRUE)
    if (inherits(fit, "try-error")) return(NULL)

    s <- summary(fit)$coefficients
    tibble(group = gr, term = rownames(s), estimate = s[, 1], se = s[, 2],
           t = s[, 3], p = s[, 4], n = stats::nobs(fit)) %>%
      filter(term != "(Intercept)") %>%
      mutate(code  = unname(lookup[term]),
             label = unname(labels[term]),
             # factor predictors arrive as "data_popUndergraduate Students"
             code  = ifelse(is.na(code),  sub("z$", "", term), code),
             label = ifelse(is.na(label), term, label))
  })
}

#' Random-effects pooling of the other sites, and a test of the focal site
#' against the distribution of site slopes that pooling implies.
#'
#' The other sites are pooled with DerSimonian-Laird random effects. The focal
#' site is then compared on a predictive standard error,
#' sqrt(site_se^2 + others_se^2 + tau^2): a new site is expected to differ from
#' the pooled mean by the between-site spread tau as well as by sampling error.
#' A fixed-effect comparison ignores tau and, where sites genuinely differ
#' (high I^2), flags ordinary sites as different. The two estimates are
#' independent because no participant contributes to both.
compare_slopes <- function(slopes, focal) {

  others <- slopes %>% filter(group != focal, !is.na(se), se > 0)
  self   <- slopes %>% filter(group == focal)
  if (!nrow(self) || !nrow(others)) return(tibble())

  pooled <- others %>%
    group_by(term, code, label) %>%
    summarise(
      n_sites    = dplyr::n(),
      w          = list(1 / se^2),
      v          = list(se^2),
      est        = list(estimate),
      .groups = "drop"
    ) %>%
    mutate(
      fe_est     = map2_dbl(w, est, ~ sum(.x * .y) / sum(.x)),
      # Cochran's Q and tau^2 (DerSimonian-Laird)
      Q          = pmap_dbl(list(w, est, fe_est), function(w, e, m) sum(w * (e - m)^2)),
      tau2       = pmap_dbl(list(w, Q, n_sites), function(w, Q, k) {
        if (k < 2) return(0)
        C <- sum(w) - sum(w^2) / sum(w)
        max(0, (Q - (k - 1)) / C)
      }),
      w_re       = map2(v, tau2, ~ 1 / (.x + .y)),
      others_est = map2_dbl(w_re, est, ~ sum(.x * .y) / sum(.x)),
      others_se  = map_dbl(w_re, ~ sqrt(1 / sum(.x))),
      I2         = ifelse(n_sites > 1 & Q > 0, pmax(0, 100 * (Q - (n_sites - 1)) / Q), 0),
      others_sd  = map_dbl(est, ~ stats::sd(.x, na.rm = TRUE)),
      others_min = map_dbl(est, ~ min(.x, na.rm = TRUE)),
      others_max = map_dbl(est, ~ max(.x, na.rm = TRUE))
    ) %>%
    select(-w, -v, -w_re, -est, -fe_est)

  self %>%
    select(term, code, label, site_est = estimate, site_se = se,
           site_p = p, n_site = n) %>%
    left_join(pooled, by = c("term", "code", "label")) %>%
    mutate(
      pred_se = sqrt(site_se^2 + others_se^2 + tau2),
      z     = (site_est - others_est) / pred_se,
      p_vs_others = 2 * stats::pnorm(-abs(z)),
      p_fdr = stats::p.adjust(p_vs_others, "fdr"),
      # position in the other sites' spread, for readers who want the practical
      # rather than the inferential answer
      z_vs_spread = ifelse(is.na(others_sd) | others_sd == 0, NA_real_,
                           (site_est - others_est) / others_sd)
    ) %>%
    arrange(p_fdr)
}

#' Pairwise tests of the focal site against each other site, per predictor.
compare_slopes_pairwise <- function(slopes, focal) {
  self <- slopes %>% filter(group == focal)
  if (!nrow(self)) return(tibble())

  slopes %>%
    filter(group != focal) %>%
    inner_join(self %>% select(term, code, label,
                               site_est = estimate, site_se = se),
               by = c("term", "code", "label")) %>%
    mutate(diff = site_est - estimate,
           z    = diff / sqrt(site_se^2 + se^2),
           p    = 2 * stats::pnorm(-abs(z))) %>%
    group_by(term) %>%
    mutate(p_fdr = stats::p.adjust(p, "fdr")) %>%
    ungroup() %>%
    select(code, label, comparison = group, site_est, site_se,
           other_est = estimate, other_se = se, diff, z, p, p_fdr)
}

# Demographic description ------------------------------------------------------

#' Site-by-site demographic table, for checking comparability of the samples.
demographic_comparison <- function(data, focal, group = "country") {
  d <- analysis_sample(data)
  d %>%
    group_by(across(all_of(group))) %>%
    summarise(
      n            = dplyr::n(),
      age_mean     = mean(age_num, na.rm = TRUE),
      age_sd       = stats::sd(age_num, na.rm = TRUE),
      pct_female   = 100 * mean(sex == 2, na.rm = TRUE),
      edu_mean     = mean(edu_num, na.rm = TRUE),
      pct_minority = 100 * mean(minority == 1, na.rm = TRUE),
      urban_mean   = mean(urban, na.rm = TRUE),
      ladder_mean  = mean(ladder, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(is_focal = .data[[group]] == focal) %>%
    arrange(desc(is_focal), .data[[group]])
}
