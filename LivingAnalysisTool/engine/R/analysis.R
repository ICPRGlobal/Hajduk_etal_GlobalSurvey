# R/analysis.R ---------------------------------------------------------
# The analysis sample, and the pre-registered multilevel models.
#
# Follows the published analysis, written as functions that take a data frame
# so the same code serves both reports.
#
# Three parts of the published analysis are not reproduced here: the
# differential item functioning stage, the downsampling bootstrap, and the word
# cloud and word network analyses. README.md explains why.

suppressMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(purrr)
  library(broom)
  library(ggplot2)
  library(forcats)
})

# Analysis sample -------------------------------------------------------------
# Matches the published pipeline: near-straight-line R-GPTS responders are
# dropped everywhere, and the RGPTS-only archival samples are dropped from any
# model that needs the wider battery.

analysis_sample <- function(df, full_battery = FALSE) {
  out <- df %>% filter(is.na(straight_line_flag) | straight_line_flag == 0)
  if (full_battery) out <- out %>% filter(is.na(RGPTS_only) | RGPTS_only == 0)
  out
}

# Pre-registered model and its random-slope expansions -----------------------
# As published (Methods Eq. 1 and Eq. 2):
#
#   fixed  parz ~ agez + eduz + substusez + sex + minority + data_pop + (1 | group)
#   age    parz ~ agez + eduz + substusez + sex + minority + (1 + agez | group)
#   edu    ... + (1 + eduz | group)
#   sub    ... + (1 + substusez | group)
#   min    ... + (1 + minority | group)
#
# data_pop enters the fixed model only where the data vary on it.

#' The fixed-effect predictors of Eq. 1, as registry codes. data_pop (POP)
#' enters only where the data actually vary on it.
ICPR_EQ1_CODES <- c("AGE", "EDU", "SUB", "SEX", "MIN", "POP")

#' Registry rows for the Eq. 1 predictors, independent of the variable
#' selection, so the per-site slopes always estimate the published model.
eq1_predictors <- function() {
  icpr_analysis_variables() %>% filter(code %in% ICPR_EQ1_CODES)
}

#' Random-slope terms of Eq. 2, named as the fitted models are.
ICPR_SLOPE_TERMS <- c(age = "agez", edu = "eduz", sub = "substusez", min = "minority")

#' Fit Eq. 1 (`fixed`) and its four random-slope expansions (`age`, `edu`,
#' `sub`, `min`).
#'
#' @param group the random-effect grouping column. The reports pass ".group",
#'   so a contributed site is its own group even in a country already in the
#'   baseline; "country" reproduces the paper on the baseline alone.
prereg_models <- function(df, group = if (".group" %in% names(df)) ".group" else "country") {
  d <- analysis_sample(df, full_battery = TRUE)
  d$.re <- factor(d[[group]])
  if (n_distinct(d$.re) < 3) return(NULL)

  # data_pop enters as a nuisance term only when the pool actually varies on it
  pop_term <- if (n_distinct(stats::na.omit(d$data_pop)) > 1) " + data_pop" else ""
  base <- "agez + eduz + substusez + sex + minority"

  fit <- function(rhs) {
    try(lmerTest::lmer(stats::as.formula(paste("parz ~", rhs)), data = d,
                       control = lme4::lmerControl(optimizer = "bobyqa")), silent = TRUE)
  }
  models <- c(
    list(fixed = fit(paste0(base, pop_term, " + (1 | .re)"))),
    lapply(ICPR_SLOPE_TERMS, function(x) fit(paste0(base, " + (1 + ", x, " | .re)")))
  )
  models[!vapply(models, function(m) inherits(m, "try-error"), logical(1))]
}

model_comparison <- function(models) {
  if (!length(models)) return(tibble())
  tibble(
    Model = names(models),
    df    = vapply(models, function(m) attr(stats::logLik(m), "df"), numeric(1)),
    AIC   = vapply(models, stats::AIC, numeric(1)),
    BIC   = vapply(models, stats::BIC, numeric(1))
  ) %>%
    mutate(dAIC = AIC - min(AIC), dBIC = BIC - min(BIC)) %>%
    arrange(AIC)
}

model_r2 <- function(model) {
  r <- try(performance::r2_nakagawa(model), silent = TRUE)
  if (inherits(r, "try-error")) return(tibble())
  tibble(marginal = as.numeric(r$R2_marginal), conditional = as.numeric(r$R2_conditional))
}

fixed_effects_table <- function(model) {
  s <- summary(model)$coefficients
  as_tibble(s, rownames = "term") %>%
    rename(estimate = Estimate, se = `Std. Error`) %>%
    rename_with(~ "df",      matches("^df$")) %>%
    rename_with(~ "t",       matches("t value")) %>%
    rename_with(~ "p",       matches("Pr\\(>\\|t\\|\\)")) %>%
    filter(term != "(Intercept)")
}

#' Per-group random slopes from one of the fitted random-slope models
#' (`models$age` for age, and so on), as in the published slope figures.
group_random_slopes <- function(model, predictor) {
  if (is.null(model)) return(NULL)
  coef(model)$.re %>%
    as_tibble(rownames = "country") %>%
    select(country, intercept = `(Intercept)`, slope = all_of(predictor)) %>%
    mutate(predictor = predictor)
}

`%||%` <- function(a, b) if (is.null(a)) b else a
