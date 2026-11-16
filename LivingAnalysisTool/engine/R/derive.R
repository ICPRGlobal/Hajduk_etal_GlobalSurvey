# R/derive.R -----------------------------------------------------------
# Missingness handling and derived-variable construction.
#
# Follows the published cleaning steps, so that a newly contributed site is
# processed exactly as the twelve published sites were. One difference: z-scores can be computed against a supplied reference
# (the published pooled sample) rather than against whatever data are in hand,
# so that a single site's scores sit on the same scale as the published
# results.

suppressMessages({
  library(dplyr)
  library(tibble)
  library(stringr)
  library(purrr)
})

# Free-text numbers -------------------------------------------------------------
# Several numeric fields arrive as free text: "15,5" years of education,
# "37 years", "7-8 hours". These are parsed rather than coerced, both here and
# in harmonise_site(), so a decimal comma or a unit does not silently become a
# missing value.

ICPR_TEXT_NUMERIC <- c("age", "edu", "sleephrs", "substuse_alc")

# Education free text -> years: "12", "15,5", "12 + 3".
# `max_years` drops numbers that are calendar years mistaken for durations; the
# harmoniser passes Inf so that it parses without judging plausibility.
clean_edu_years <- function(column, max_years = 30) {
  as.character(column) %>%
    str_replace_all(",", ".") %>%
    str_replace_all("einhalb", ".5") %>%
    str_replace_all("\\d{4}-\\d{4}", "") %>%
    str_extract_all("\\d+\\.?\\d*") %>%
    map_dbl(~ {
      nums <- as.numeric(.x)
      if (length(nums) == 0) return(NA)
      nums <- nums[nums < max_years]
      if (length(nums) == 0) return(NA)
      sum(nums)
    })
}

#' A free-text number as numeric: the first number in the text, decimal comma
#' accepted. Numeric input is returned unchanged.
parse_text_number <- function(x, var = "") {
  if (is.numeric(x)) return(x)
  if (identical(var, "edu")) return(clean_edu_years(x, max_years = Inf))
  x <- str_replace_all(as.character(x), ",", ".")
  suppressWarnings(as.numeric(str_extract(x, "-?\\d+(\\.\\d+)?")))
}

# Missingness ------------------------------------------------------------------
# Drop participants with >30% missing across the target block, then impute the
# remainder with predictive mean matching, as in the published pipeline.

.impute_targets <- function() {
  vars <- icpr_variables()
  c(vars$name[vars$kind %in% c("numeric", "categorical")], icpr_items())
}

handle_missing <- function(x, threshold = 30, seed = 100, verbose = TRUE) {

  target_cols <- intersect(.impute_targets(), names(x))
  target_cols <- target_cols[vapply(x[target_cols], is.numeric, logical(1))]

  # A column the site never collected is not a missing answer. Counting it
  # would push every participant of a site without an optional instrument over
  # the threshold, so it is left out of the per-row missingness. It cannot be
  # imputed either.
  all_na  <- function(cols) cols[vapply(x[cols], function(v) all(is.na(v)), logical(1))]
  skipped <- all_na(target_cols)
  usable  <- setdiff(target_cols, skipped)
  if (!nrow(x) || !length(usable)) {
    stop("No item or demographic column contains any data, so there is nothing to analyse.",
         call. = FALSE)
  }

  row_miss_pct <- rowMeans(is.na(x[, usable, drop = FALSE])) * 100
  initial_n    <- nrow(x)
  x            <- x[row_miss_pct <= threshold, , drop = FALSE]
  removed_n    <- initial_n - nrow(x)

  if (verbose && removed_n > 0) {
    message(sprintf("Dropped %d row(s) with >%g%% missingness. %d remain.",
                    removed_n, threshold, nrow(x)))
  }
  if (!nrow(x)) {
    stop(sprintf("Every participant is missing more than %g%% of the columns this site collected, so nothing is left to analyse.",
                 threshold), call. = FALSE)
  }

  # A column can also become empty once the incomplete rows are gone.
  late    <- all_na(usable)
  usable  <- setdiff(usable, late)
  skipped <- c(skipped, late)
  if (verbose && length(skipped)) {
    message(sprintf("Not imputing %d entirely-missing column(s): %s",
                    length(skipped), paste(skipped, collapse = ", ")))
  }

  total_missing_pct <- mean(is.na(x[, usable, drop = FALSE])) * 100

  if (total_missing_pct > 0) {
    if (!requireNamespace("mice", quietly = TRUE)) {
      stop("Package 'mice' is required to impute missing values. install.packages('mice')",
           call. = FALSE)
    }
    if (verbose) {
      message(sprintf("Total missing in target block: %.2f%%. Running imputation...",
                      total_missing_pct))
    }
    set.seed(seed)
    mice_obj <- mice::mice(x[, usable, drop = FALSE], m = 5, method = "pmm",
                           printFlag = FALSE)
    x[, usable] <- mice::complete(mice_obj)
  } else if (verbose) {
    message("No missing data in target columns. Skipping imputation.")
  }

  x$missing        <- round(total_missing_pct, 2)
  x$n_dropped_miss <- removed_n
  x
}

# Derived variables -------------------------------------------------------------

# Scale totals and their z-scores, keyed by the names the published analysis
# uses. Items come from the codebook, with the bind-step renames applied to the
# trust and LSNS items (trust1 -> T_FAM, ...).
.scale_families <- local({
  family_of <- c(ref = "ref", per = "per", bfne = "bfne", trust = "trust",
                 friend = "frlsns", family = "flsns", btq = "btq", sfq = "sfq",
                 lon = "lon", who = "who", brs = "brs", phq = "phq")
  fams <- icpr_families()
  bind <- setNames(names(icpr_bind_renames), unname(icpr_bind_renames))
  lapply(setNames(nm = names(family_of)), function(key) {
    items <- fams$items[[match(family_of[[key]], fams$family)]]
    list(items = unname(ifelse(items %in% names(bind), bind[items], items)),
         sum = paste0(key, "Sum"), z = paste0(key, "z"))
  })
})

#' Every standardised column: names are the z columns to write, values the raw
#' columns they standardise. The one list that derive_variables(), the z
#' reference and pool_sites() all read.
icpr_z_targets <- function() {
  c(setNames(vapply(.scale_families, `[[`, character(1), "sum"),
             vapply(.scale_families, `[[`, character(1), "z")),
    parz = "par_total", r_shipz = "r_ship_total", eduz = "edu_num", agez = "age_num",
    ladderz = "ladder", physhealthz = "phys_rev", menthealthz = "ment_rev",
    sleephrsz = "sleephrs_num", substusez = "substuse_drugs",
    sleepqualz = "sleepqual_rev", urbanz = "urban")
}

# Scale total, or NA when fewer than 80% of the scale's items were answered.
# A partial sum is not on the metric of a complete one: summing what is there
# would score a participant who skipped most items as low on the scale (this
# matters when IMPUTE <- FALSE; after imputation every collected item is
# filled). Items the site did not collect count as unanswered, so a truncated
# instrument yields NA rather than a total that only looks comparable.
.rowsum_complete <- function(df, items, min_prop = 0.8) {
  present <- intersect(items, names(df))
  if (!length(present)) return(rep(NA_real_, nrow(df)))
  m   <- as.matrix(df[present])
  out <- rowSums(m, na.rm = TRUE)
  out[rowSums(!is.na(m)) < min_prop * length(items)] <- NA_real_
  out
}

# Reference moments for z-scoring. Built once from the published pooled sample
# and reused so that every site's z-scores sit on the same metric.
build_z_reference <- function(df) {
  zvars <- intersect(unique(unname(icpr_z_targets())), names(df))
  tibble(
    variable = zvars,
    mean     = vapply(df[zvars], function(v) mean(as.numeric(v), na.rm = TRUE), numeric(1)),
    sd       = vapply(df[zvars], function(v) stats::sd(as.numeric(v),  na.rm = TRUE), numeric(1))
  )
}

.z <- function(x, var, reference) {
  x <- as.numeric(x)
  if (is.null(reference)) return(as.numeric(scale(x)))
  i <- match(var, reference$variable)
  if (is.na(i) || is.na(reference$sd[i]) || reference$sd[i] == 0) {
    return(as.numeric(scale(x)))
  }
  (x - reference$mean[i]) / reference$sd[i]
}

#' Build the analysis variables from a harmonised site dataset.
#'
#' @param df        harmonised site data (site-level codebook coding)
#' @param reference optional z-score reference from build_z_reference(); when
#'                  supplied, z-scores are expressed on the published pooled
#'                  metric rather than recomputed within the supplied data.
derive_variables <- function(df, reference = NULL) {

  # Bind-step renames, if the site data still carry the raw item names.
  for (new in names(icpr_bind_renames)) {
    old <- icpr_bind_renames[[new]]
    if (old %in% names(df) && !new %in% names(df)) {
      names(df)[names(df) == old] <- new
    }
  }

  out <- df %>%
    mutate(
      sleephrs_num = parse_text_number(sleephrs, "sleephrs"),
      sleephrs_num = ifelse(sleephrs_num == 88, 8, sleephrs_num),
      edu_num      = clean_edu_years(edu),
      age_num      = parse_text_number(age, "age"),
      # sex codes 3 (prefer not to say) and 4 (other) are not ordinal and are
      # dropped when sex is used as a numeric covariate downstream
      sex          = ifelse(sex %in% c(1, 2), sex, NA_real_),
      gender       = ifelse(gender %in% c(1, 2, 3), gender, NA_real_),
      substuse_alc = parse_text_number(substuse_alc, "substuse_alc"),
      substuse_alc = ifelse(substuse_alc > 200, NA_real_, substuse_alc),
      age          = age_num,
      # health ratings: codebook 1=Excellent .. 5=Poor -> 0..4 with high = better
      phys_rev      = ((5 + 1) - physhealth) - 1,
      ment_rev      = ((5 + 1) - menthealth) - 1,
      sleepqual_rev = ((5 + 1) - sleepqual)  - 1,
      # BRS: codebook 1-5 -> 0-4
      across(any_of(paste0("brs", 1:6)), ~ .x - 1)
    )

  # Scale totals
  for (f in .scale_families) out[[f$sum]] <- .rowsum_complete(out, f$items)
  out$par_total    <- out$refSum + out$perSum
  out$r_ship_total <- out$friendSum + out$familySum

  # z-scores
  z_targets <- icpr_z_targets()
  for (zname in names(z_targets)) {
    out[[zname]] <- .z(out[[z_targets[[zname]]]], z_targets[[zname]], reference)
  }

  # Careless responding
  out$straight_line_flag <- straight_line_flag(out)

  # Participants outside the codebook's age range are excluded.
  ab <- icpr_variables()[icpr_variables()$name == "age", ]
  bad_age <- !is.na(out$age_num) & (out$age_num < ab$lo | out$age_num > ab$hi)
  if (any(bad_age)) {
    warning(sprintf("Excluded %d participant(s) whose age is outside the codebook range [%g, %g].",
                    sum(bad_age), ab$lo, ab$hi), call. = FALSE)
  }
  out[!bad_age, , drop = FALSE]
}

#' Run a contributed site from raw file to analysis-ready rows.
#'
#' @param harmonised the output of harmonise_site(spec), when the caller has
#'   already produced it (RUN_ME.R has, to run the checks); read afresh if NULL.
process_site <- function(spec, site_dir = dirname(spec$file),
                         reference = NULL, impute = TRUE, verbose = TRUE,
                         harmonised = NULL) {

  harmonised <- harmonised %||% harmonise_site(spec, site_dir)

  imputed <- if (isTRUE(impute)) {
    handle_missing(harmonised, verbose = verbose)
  } else {
    harmonised$missing <- round(mean(is.na(harmonised[intersect(.impute_targets(),
                                                                 names(harmonised))])) * 100, 2)
    harmonised$n_dropped_miss <- 0
    harmonised
  }

  derived <- derive_variables(imputed, reference = reference)

  list(
    site_id     = spec$site_id,
    spec        = spec,
    harmonised  = harmonised,
    data        = derived,
    log         = attr(harmonised, "log"),
    warnings    = attr(harmonised, "warnings"),
    missingness = missingness_by_family(harmonised)
  )
}
