# R/network.R ----------------------------------------------------------
# Variable-level network analysis, reproducing the method of the published
# analysis.
#
# The published method, reproduced here:
#   1. Restrict to participants with the full battery (RGPTS_only == 0).
#   2. Residualise every node on age, sex, education and sample type. For the
#      pooled network, country is added as a covariate; within a country it is
#      constant, and sample type is dropped where the country has only one.
#   3. Estimate a Gaussian graphical model with bootnet's ggmModSelect and
#      cor_auto, pairwise-complete.
#   4. Read expected influence and strength from qgraph::centrality(), and
#      standardise within network so networks of different density compare.
#
# Two node sets, as in the paper: a combined one with the R-GPTS total (PAR),
# and a split one with the two subscales separately (PER, REF), which is what
# the subscale-association results are read from.

suppressMessages({
  library(dplyr); library(tibble); library(purrr); library(tidyr)
})

#' Residualise the node variables on the covariates, as the paper does.
#'
#' Covariates that are absent or constant in the supplied data are dropped:
#' within a single country, country is constant, and a site that collected only
#' one kind of sample has no sample-type variance to remove.
residualise_nodes <- function(data, node_cols, node_names,
                              covariates = ICPR_NETWORK_COVARIATES) {

  covariates <- covariates[vapply(covariates, function(v) {
    v %in% names(data) && dplyr::n_distinct(stats::na.omit(data[[v]])) > 1
  }, logical(1))]

  keep <- intersect(c("age_num", "sex", "edu_num"), covariates)
  if (length(keep)) {
    data <- data[stats::complete.cases(data[keep]), , drop = FALSE]
  }
  if (!nrow(data)) return(NULL)

  if (!length(covariates)) {
    out <- as.data.frame(data[node_cols])
  } else {
    rhs <- paste(covariates, collapse = " + ")
    out <- as.data.frame(lapply(node_cols, function(v) {
      if (all(is.na(data[[v]]))) return(rep(NA_real_, nrow(data)))
      fit <- try(stats::lm(stats::as.formula(paste(v, "~", rhs)),
                           data = data, na.action = stats::na.exclude),
                 silent = TRUE)
      if (inherits(fit, "try-error")) as.numeric(data[[v]])
      else as.numeric(stats::residuals(fit))
    }))
  }

  names(out) <- node_names
  # Nodes with no usable variance after residualising would break the estimator.
  ok <- vapply(out, function(v) sum(!is.na(v)) > 2 &&
                 stats::sd(v, na.rm = TRUE) > .Machine$double.eps, logical(1))
  out[, ok, drop = FALSE]
}

#' Estimate one network.
#'
#' The returned graph always carries the full requested node set, in the
#' requested order. A node with no usable variance in this group cannot be
#' estimated; it is kept as an isolated node (a zero row and column) and named
#' in attr(, "dropped_nodes"), so that standardised centralities are always
#' normalised over the same nodes and a shared layout always fits.
#'
#' @param method "ggmModSelect" reproduces the paper. "EBICglasso" is offered
#'   for small samples, where ggmModSelect's stepwise search can be unstable;
#'   the two agree closely (r ~ .96 on these data) but are not identical, and
#'   the reports state which was used.
#' @param covariates partialled out of every node first; the pooled network
#'   adds the grouping column, as the paper adds country.
estimate_icpr_network <- function(data, nodes, method = c("ggmModSelect", "EBICglasso"),
                                  min_n = 60, quiet = TRUE,
                                  covariates = ICPR_NETWORK_COVARIATES) {
  method <- match.arg(method)

  nd <- residualise_nodes(data, nodes$column, nodes$code, covariates = covariates)
  if (is.null(nd) || ncol(nd) < 3) return(NULL)
  if (nrow(nd) < min_n) return(NULL)

  fit <- try(suppressWarnings(suppressMessages(
    bootnet::estimateNetwork(nd, default = method, corMethod = "cor_auto",
                             missing = "pairwise", verbose = !quiet)
  )), silent = TRUE)
  if (inherits(fit, "try-error")) return(NULL)

  full <- matrix(0, nrow(nodes), nrow(nodes), dimnames = list(nodes$code, nodes$code))
  full[names(nd), names(nd)] <- fit$graph[names(nd), names(nd)]
  fit$graph <- full

  attr(fit, "n")             <- nrow(nd)
  attr(fit, "method")        <- method
  attr(fit, "covariates")    <- covariates
  attr(fit, "dropped_nodes") <- setdiff(nodes$code, names(nd))
  fit
}

#' Centrality of one network, standardised within network.
#'
#' Expected influence is divided by the sum of absolute EI and strength by the
#' sum of strength, so that a sparser or denser network does not appear to have
#' systematically smaller or larger centralities. This is what the published
#' analysis plots as "Std. EI" and "Std. STR".
network_centrality <- function(net, group = NA_character_) {
  if (is.null(net)) return(NULL)
  cent <- qgraph::centrality(net$graph)
  tibble(
    group      = group,
    code       = colnames(net$graph),
    EI         = as.numeric(cent$OutExpectedInfluence),
    Strength   = as.numeric(cent$OutDegree),
    Closeness  = as.numeric(cent$Closeness),
    Betweenness= as.numeric(cent$Betweenness)
  ) %>%
    mutate(EI_std       = EI / sum(abs(EI)),
           Strength_std = Strength / sum(Strength),
           n            = attr(net, "n"))
}

#' Edge weights from one node to every other node.
network_edges_from <- function(net, from, group = NA_character_) {
  if (is.null(net)) return(NULL)
  g <- net$graph
  if (!from %in% colnames(g)) return(NULL)

  # Pull the row out before building the tibble. tibble() evaluates its
  # arguments in sequence with data masking, so a column named `from` would
  # shadow the `from` argument in any later expression.
  targets <- colnames(g)
  weights <- as.numeric(g[match(from, rownames(g)), ])

  tibble(group = group, from = from, code = targets, weight = weights) %>%
    filter(code != .env$from)
}

# Fitting across groups -------------------------------------------------------

#' Fit the networks the reports need: one per country, plus the pooled network.
#'
#' @param by  the grouping column; "country" reproduces the paper.
#' @return a list with `par` and `split` slots, each a named list of networks
#'   with an "ALL" entry for the pooled network.
fit_network_set <- function(data, selection, by = "country",
                            method = "ggmModSelect", min_n = 60, verbose = TRUE) {

  d <- analysis_sample(data, full_battery = TRUE)

  sets <- list(par = node_set_par(selection), split = node_set_split(selection))
  groups <- sort(unique(stats::na.omit(d[[by]])))

  out <- map(names(sets), function(which_set) {
    nodes <- sets[[which_set]]

    per_group <- map(groups, function(g) {
      if (verbose) message("  network [", which_set, "] ", g)
      estimate_icpr_network(d[d[[by]] == g, , drop = FALSE], nodes,
                            method = method, min_n = min_n)
    }) %>% setNames(groups)

    if (verbose) message("  network [", which_set, "] ALL")
    # The pooled network adds the grouping column as a covariate, as the paper
    # adds country. Fitted once; if it fails, ALL is NULL rather than silently
    # replaced by a network without that covariate.
    pooled <- estimate_icpr_network(d, nodes, method = method, min_n = min_n,
                                    covariates = c(ICPR_NETWORK_COVARIATES, by))

    c(per_group[!vapply(per_group, is.null, logical(1))], list(ALL = pooled))
  }) %>% setNames(names(sets))

  attr(out, "selection") <- selection
  attr(out, "method")    <- method
  out
}

# Summaries across the fitted set --------------------------------------------

#' Expected influence and strength for every group, long format.
centrality_table <- function(nets) {
  imap_dfr(nets$par, function(net, g) network_centrality(net, g))
}

#' Edge weights from the R-GPTS subscales to every other node, for every group.
#'
#' Read from the split network, exactly as the published analysis reads columns
#' 1 and 2 of each country's adjacency matrix.
subscale_association_table <- function(nets) {
  bind_rows(
    imap_dfr(nets$split, function(net, g) network_edges_from(net, "REF", g)),
    imap_dfr(nets$split, function(net, g) network_edges_from(net, "PER", g))
  )
}

#' Association of the combined R-GPTS total with every other node.
par_association_table <- function(nets) {
  imap_dfr(nets$par, function(net, g) network_edges_from(net, "PAR", g))
}

# Positioning one site against the others -------------------------------------

#' Where does one group sit in the distribution of the others?
#'
#' For each variable, compares the focal group's value against the spread of
#' the other groups (excluding the pooled "ALL" network) and against the pooled
#' value. The z-score is against the other groups' mean and SD; with a dozen
#' groups it is a descriptive position, not a test, and is reported as such.
position_against_others <- function(tbl, focal, value = "EI_std",
                                    by = c("code"), exclude = "ALL") {

  others <- tbl %>% filter(!group %in% c(focal, exclude))
  pooled <- tbl %>% filter(group == exclude)
  self   <- tbl %>% filter(group == focal)

  summ <- others %>%
    group_by(across(all_of(by))) %>%
    summarise(others_mean = mean(.data[[value]], na.rm = TRUE),
              others_sd   = stats::sd(.data[[value]], na.rm = TRUE),
              others_min  = min(.data[[value]], na.rm = TRUE),
              others_max  = max(.data[[value]], na.rm = TRUE),
              n_others    = sum(!is.na(.data[[value]])),
              .groups = "drop")

  self %>%
    select(all_of(by), site_value = all_of(value)) %>%
    left_join(summ, by = by) %>%
    left_join(pooled %>% select(all_of(by), pooled_value = all_of(value)), by = by) %>%
    mutate(
      z_vs_others = ifelse(is.na(others_sd) | others_sd == 0, NA_real_,
                           (site_value - others_mean) / others_sd)
    ) %>%
    # Rank among all non-pooled groups, so "3 of 13" is readable directly.
    left_join(
      tbl %>% filter(group != exclude) %>%
        group_by(across(all_of(by))) %>%
        mutate(r = rank(-.data[[value]], ties.method = "min"),
               n_groups = dplyr::n()) %>%
        filter(group == focal) %>%
        ungroup() %>%
        select(all_of(by), rank_of = r, n_groups),
      by = by
    ) %>%
    arrange(desc(pooled_value))
}

#' position_against_others(), labelled and rounded for a report table.
position_table <- function(tbl, focal, value, selection, digits = 4) {
  position_against_others(tbl, focal, value) %>%
    left_join(selection %>% select(code, label), by = "code") %>%
    mutate(across(c(site_value, others_mean, others_sd, others_min, others_max,
                    pooled_value, z_vs_others), ~ round(.x, digits)),
           Rank = sprintf("%d of %d", rank_of, n_groups)) %>%
    select(Code = code, Node = label, `This site` = site_value,
           `All sites` = pooled_value, `Others M` = others_mean,
           `Others SD` = others_sd, `Others min` = others_min,
           `Others max` = others_max, `SDs from others` = z_vs_others, Rank)
}

# Network Comparison Test ------------------------------------------------------
# A permutation test of whether two networks differ, from van Borkulo et al.
# (2022), Psychological Methods. It answers three questions:
#
#   M  network invariance   is the largest single edge difference bigger than
#                           permutation would produce by chance?
#   S  global strength      do the two networks differ in total connectivity?
#      edge invariance      which individual edges differ, FDR-corrected?
#      centrality invariance which nodes differ in strength or expected influence?
#
# Group membership is permuted, so the two samples must not overlap. The
# contributed site is therefore compared against every OTHER site rather than
# against the pooled data that contains it: a site tested against a pool it
# belongs to is compared partly with itself, which biases the test towards
# finding no difference.

#' Compare a site's network with the network of all other sites.
#'
#' @param data      the pooled data, carrying the grouping column
#' @param focal     the group to test
#' @param selection resolved variable selection
#' @param by        grouping column, normally ".group"
#' @param it        permutations. 1000 is the usual choice and takes about half
#'                  a minute here; fewer gives a coarser p-value.
#' @param match_estimator when TRUE, the permutations re-estimate with
#'                  ggmModSelect, matching the networks plotted elsewhere in the
#'                  report. That is roughly forty times slower. When FALSE (the
#'                  default) the test uses EBICglasso, which is what the method
#'                  was developed and validated with.
compare_networks <- function(data, focal, selection, by = ".group",
                             it = 1000, match_estimator = FALSE,
                             min_n = 60, seed = 1) {

  if (!requireNamespace("NetworkComparisonTest", quietly = TRUE)) {
    return(list(ok = FALSE,
                why = "The NetworkComparisonTest package is not installed."))
  }

  nodes <- node_set_par(selection)

  d <- analysis_sample(data, full_battery = TRUE)

  site_rows  <- d[[by]] == focal & !is.na(d[[by]])
  other_rows <- !site_rows & !is.na(d[[by]])
  if (!any(site_rows) || !any(other_rows)) {
    return(list(ok = FALSE, why = "One of the two groups is empty."))
  }

  # Residualise each group on its own covariates, exactly as the plotted
  # networks are. The comparison group spans countries, so country is
  # partialled out of it as well.
  d1 <- residualise_nodes(d[site_rows, , drop = FALSE], nodes$column, nodes$code)
  d2 <- residualise_nodes(d[other_rows, , drop = FALSE], nodes$column, nodes$code,
                          covariates = c(ICPR_NETWORK_COVARIATES, "country"))
  if (is.null(d1) || is.null(d2)) {
    return(list(ok = FALSE, why = "Could not residualise one of the groups."))
  }

  # NCT needs complete cases, and both groups must carry the same nodes.
  shared <- intersect(names(d1), names(d2))
  d1 <- d1[stats::complete.cases(d1[shared]), shared, drop = FALSE]
  d2 <- d2[stats::complete.cases(d2[shared]), shared, drop = FALSE]

  if (nrow(d1) < min_n || nrow(d2) < min_n || length(shared) < 3) {
    return(list(ok = FALSE,
                why = sprintf("Too few complete cases to compare (%d here, %d elsewhere; %d nodes).",
                              nrow(d1), nrow(d2), length(shared))))
  }

  # Called directly rather than through do.call: do.call inlines both data
  # frames into the call object, and NCT's handling of its own call then fails.
  est_fn <- function(x) {
    bootnet::estimateNetwork(x, default = "ggmModSelect", corMethod = "cor_auto",
                             missing = "pairwise", verbose = FALSE)$graph
  }

  set.seed(seed)
  res <- try(suppressWarnings(
    if (match_estimator) {
      NetworkComparisonTest::NCT(
        d1, d2, it = it, estimator = est_fn,
        test.edges = TRUE, edges = "all", p.adjust.methods = "fdr",
        test.centrality = TRUE, centrality = c("strength", "expectedInfluence"),
        progressbar = FALSE, verbose = FALSE)
    } else {
      NetworkComparisonTest::NCT(
        d1, d2, it = it, gamma = 0.5,
        test.edges = TRUE, edges = "all", p.adjust.methods = "fdr",
        test.centrality = TRUE, centrality = c("strength", "expectedInfluence"),
        progressbar = FALSE, verbose = FALSE)
    }
  ), silent = TRUE)

  if (inherits(res, "try-error")) {
    return(list(ok = FALSE,
                why = paste("The comparison test failed:",
                            conditionMessage(attr(res, "condition")))))
  }

  list(ok = TRUE, nct = res, n_site = nrow(d1), n_other = nrow(d2),
       nodes = shared, it = it,
       estimator = if (match_estimator) "ggmModSelect" else "EBICglasso")
}

#' The headline invariance results as a tidy table.
nct_summary <- function(cmp) {
  if (!isTRUE(cmp$ok)) return(tibble())
  r <- cmp$nct
  tibble(
    Test = c("Network structure (M)", "Global strength (S)"),
    Meaning = c("Largest difference in any single edge",
                "Difference in total absolute connectivity"),
    Statistic = c(r$nwinv.real, r$glstrinv.real),
    p = c(r$nwinv.pval, r$glstrinv.pval),
    `This site` = c(NA_real_, r$glstrinv.sep[1]),
    `Other sites` = c(NA_real_, r$glstrinv.sep[2])
  )
}

#' Edge-level differences, FDR-corrected, strongest first.
#'
#' NCT's edge statistic is the absolute difference |w_site - w_other|; it is
#' kept as `abs_difference`. `difference` is the signed w_site - w_other, which
#' is what the report plots.
nct_edges <- function(cmp) {
  if (!isTRUE(cmp$ok)) return(tibble())
  e <- cmp$nct$einv.pvals
  names(e) <- c("node1", "node2", "p_fdr", "abs_difference")

  # NCT returns the two weight matrices without dimnames, so look the edges up
  # by position in the node order the test was given.
  idx <- setNames(seq_along(cmp$nodes), cmp$nodes)

  as_tibble(e) %>%
    mutate(node1 = as.character(node1), node2 = as.character(node2),
           i = unname(idx[node1]), j = unname(idx[node2]),
           edge = paste(node1, node2, sep = " - "),
           w_site  = cmp$nct$nw1[cbind(i, j)],
           w_other = cmp$nct$nw2[cbind(i, j)],
           difference = w_site - w_other) %>%
    select(-i, -j) %>%
    arrange(p_fdr, desc(abs_difference))
}

#' Node-level centrality differences.
nct_centrality <- function(cmp) {
  if (!isTRUE(cmp$ok)) return(tibble())
  real <- cmp$nct$diffcen.real
  pval <- cmp$nct$diffcen.pval
  tibble(code = rownames(real)) %>%
    mutate(strength_diff = real[, "strength"],
           strength_p    = pval[, "strength"],
           EI_diff       = real[, "expectedInfluence"],
           EI_p          = pval[, "expectedInfluence"]) %>%
    arrange(pmin(strength_p, EI_p))
}
