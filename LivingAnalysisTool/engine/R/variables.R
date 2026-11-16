# R/variables.R --------------------------------------------------------
# The registry of analysis variables, and the selection mechanism.
#
# Everything downstream (regressions, network nodes, report tables) asks this
# file what to analyse, so selecting a subset changes every analysis
# consistently rather than needing edits in several places.
#
# This registry is closed: it contains exactly the variables the published
# analysis modelled, and nothing else. A selection can narrow it but cannot
# extend it. The survey collects more than this (generalised trust, the PHQ-4,
# hours of sleep), and those are still harmonised, validated and carried in the
# pooled data, but they are not analysis variables here: adding a node changes
# every other node's centrality, so a network containing them would not be
# comparable with the published figures.
#
# Roles:
#   outcome    the R-GPTS scores that paranoia analyses predict
#   node       a node in the variable-level network
#   predictor  a variable regressed against paranoia
#   covariate  partialled out before the network is estimated, as in the paper

suppressMessages({ library(tibble); library(dplyr) })

icpr_analysis_variables <- function() {
  tribble(
    ~code,  ~column,         ~label,                              ~outcome, ~node, ~predictor, ~covariate,
    # --- R-GPTS outcomes ----------------------------------------------------
    "PAR",  "parz",          "R-GPTS total",                       TRUE,   TRUE,  FALSE,      FALSE,
    "REF",  "refz",          "R-GPTS A: ideas of reference",       TRUE,   TRUE,  FALSE,      FALSE,
    "PER",  "perz",          "R-GPTS B: persecutory ideation",     TRUE,   TRUE,  FALSE,      FALSE,
    # --- network nodes and regression predictors ----------------------------
    "FNE",  "bfnez",         "Fear of negative evaluation (BFNE)", FALSE,  TRUE,  TRUE,       FALSE,
    "TRM",  "btqz",          "Trauma exposure (BTQ)",              FALSE,  TRUE,  TRUE,       FALSE,
    "SFQ",  "sfqz",          "Social dysfunction (SFQ)",           FALSE,  TRUE,  TRUE,       FALSE,
    "LON",  "lonz",          "Loneliness (UCLA-3)",                FALSE,  TRUE,  TRUE,       FALSE,
    "WHO",  "whoz",          "Wellbeing (WHO-5)",                  FALSE,  TRUE,  TRUE,       FALSE,
    "RES",  "brsz",          "Resilience (BRS)",                   FALSE,  TRUE,  TRUE,       FALSE,
    "LAD",  "ladderz",       "Subjective social status",           FALSE,  TRUE,  TRUE,       FALSE,
    "SLP",  "sleepqualz",    "Sleep quality",                      FALSE,  TRUE,  TRUE,       FALSE,
    "RSP",  "r_shipz",       "Social network size (LSNS)",         FALSE,  TRUE,  TRUE,       FALSE,
    "PYH",  "physhealthz",   "Physical health",                    FALSE,  TRUE,  TRUE,       FALSE,
    "MNH",  "menthealthz",   "Mental health",                      FALSE,  TRUE,  TRUE,       FALSE,
    "SUB",  "substusez",     "Substance use",                      FALSE,  TRUE,  TRUE,       FALSE,
    "MIN",  "minority",      "Minority status",                    FALSE,  TRUE,  TRUE,       FALSE,
    # --- demographics: regression predictors, network covariates ------------
    "AGE",  "agez",          "Age",                                FALSE,  FALSE, TRUE,       TRUE,
    "EDU",  "eduz",          "Education",                          FALSE,  FALSE, TRUE,       TRUE,
    "SEX",  "sex",           "Sex at birth",                       FALSE,  FALSE, TRUE,       TRUE,
    "URB",  "urbanz",        "Urbanicity",                         FALSE,  FALSE, TRUE,       FALSE,
    "POP",  "data_pop",      "Sample type",                        FALSE,  FALSE, TRUE,       TRUE
  )
}

# Which covariates the network residualises on, in the paper's order.
ICPR_NETWORK_COVARIATES <- c("age_num", "sex", "edu_num", "data_pop")

#' Is a variable usable in this data set?
#'
#' A column that is absent, entirely missing, or constant cannot enter any
#' analysis, so it is reported as unavailable rather than failing later.
variable_availability <- function(data, vars = icpr_analysis_variables()) {
  vars %>%
    mutate(
      present  = column %in% names(data),
      n_obs    = vapply(column, function(cl) {
        if (!cl %in% names(data)) 0L else sum(!is.na(data[[cl]]))
      }, integer(1)),
      n_levels = vapply(column, function(cl) {
        if (!cl %in% names(data)) 0L else dplyr::n_distinct(stats::na.omit(data[[cl]]))
      }, integer(1)),
      available = present & n_obs > 0 & n_levels > 1
    )
}

#' Resolve a variable selection into the table of variables to analyse.
#'
#' @param selection "all" (every published variable present in the data), or a
#'   character vector of codes such as c("PAR", "LON", "WHO"). Codes outside the
#'   published set are rejected: the registry cannot be extended.
#'   The R-GPTS outcomes and the network covariates are always kept, because
#'   every analysis here is defined in terms of them.
#' @param data the pooled data, used to check availability.
select_variables <- function(selection = "all", data, quiet = FALSE) {

  av <- variable_availability(data)

  chosen <- if (length(selection) == 1L && identical(tolower(selection), "all")) {
    av$code
  } else {
    sel <- toupper(trimws(as.character(selection)))
    unknown <- setdiff(sel, av$code)
    if (length(unknown)) {
      stop("Not a published analysis variable: ", paste(unknown, collapse = ", "),
           "\nThe registry is fixed to the variables the paper modelled. ",
           "Available codes:\n  ", paste(av$code, collapse = " "),
           call. = FALSE)
    }
    sel
  }

  chosen <- union(chosen, av$code[av$outcome | av$covariate])

  out <- av %>% filter(code %in% chosen)

  dropped <- out %>% filter(!available)
  if (nrow(dropped) && !quiet) {
    message("Not available in this data set, so excluded: ",
            paste(sprintf("%s (%s)", dropped$code, dropped$column), collapse = ", "))
  }

  out %>% filter(available)
}

#' Print what can be analysed, and whether it is present in the data.
list_variables <- function(data = NULL) {
  v <- if (is.null(data)) {
    icpr_analysis_variables() %>% mutate(available = NA, n_obs = NA_integer_)
  } else {
    variable_availability(data)
  }
  v %>%
    mutate(roles = trimws(paste0(
      ifelse(outcome,   "outcome ",   ""), ifelse(node,      "node ",      ""),
      ifelse(predictor, "predictor ", ""), ifelse(covariate, "covariate ", "")
    ))) %>%
    select(Code = code, Column = column, Label = label, Roles = roles,
           Available = available, N = n_obs)
}

# Convenience selectors on a resolved selection table -------------------------

vars_nodes      <- function(sel) sel %>% filter(node, !outcome)
vars_predictors <- function(sel) sel %>% filter(predictor)

#' Node set for the combined-paranoia network: PAR plus the selected nodes.
node_set_par <- function(sel) {
  bind_rows(sel %>% filter(code == "PAR"), vars_nodes(sel))
}

#' Node set for the split network: PER and REF plus the selected nodes.
#' PER before REF, matching the column order the published analysis indexes.
node_set_split <- function(sel) {
  bind_rows(sel %>% filter(code == "PER"), sel %>% filter(code == "REF"),
            vars_nodes(sel))
}
