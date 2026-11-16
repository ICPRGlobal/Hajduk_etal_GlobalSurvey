# R/validate.R ---------------------------------------------------------
# Quality control and automatic diagnosis for a harmonised site dataset.
#
# Two jobs:
#   validate_site()  - hard checks against the codebook (structure, ranges, types)
#   diagnose_site()  - psychometric checks for the problems a range check cannot
#                      see: items keyed the wrong way round, and scales shifted
#                      by a constant because a platform exported 1-based codes
#                      for a 0-based scale.
#
# Both return a tidy issues table with a `fix` column holding the change that
# resolves the problem, ready to paste into the `transform` list in RUN_ME.R.

suppressMessages({
  library(dplyr)
  library(tibble)
  library(purrr)
})

.issue <- function(severity, check, variable, detail, fix = NA_character_) {
  tibble(severity = severity, check = check, variable = variable,
         detail = detail, fix = fix)
}


# Collapse repetition ---------------------------------------------------------
# A scale exported on the wrong range produces the identical issue for all
# eighteen of its items. Reporting that eighteen times buries everything else,
# so issues that differ only in which item they name are merged into one
# family-level row carrying a single combined fix.

.consolidate_issues <- function(issues) {
  if (!nrow(issues)) return(issues)

  tbl <- icpr_item_table()
  fam_of <- setNames(tbl$family, tbl$name)

  issues$.family   <- unname(fam_of[issues$variable])
  # The fix template with the item list blanked out: two issues merge only when
  # the remedy is genuinely the same.
  issues$.template <- gsub("items: \\[[^]]*\\]", "items: [...]", issues$fix)
  issues$.template[is.na(issues$fix)] <- paste0("<none>", issues$check[is.na(issues$fix)])
  # ...and the detail with counts and observed values blanked out.
  issues$.detail_t <- gsub("[-+]?[0-9]*\\.?[0-9]+", "#", issues$detail)

  key <- paste(issues$severity, issues$check, issues$.family,
               issues$.template, issues$.detail_t, sep = "\r")

  out <- lapply(split(seq_len(nrow(issues)), key), function(idx) {
    if (length(idx) == 1L || is.na(issues$.family[idx[1]])) return(issues[idx, , drop = FALSE])
    vars <- issues$variable[idx]
    row  <- issues[idx[1], , drop = FALSE]
    row$variable <- sprintf("%s (%d items: %s)", issues$.family[idx[1]],
                            length(vars), paste(vars, collapse = ", "))
    row$detail   <- sprintf("%s Same for all %d listed items.",
                            issues$detail[idx[1]], length(vars))
    if (!is.na(row$fix)) {
      row$fix <- sub("items: \\[[^]]*\\]",
                     sprintf("items: [%s]", paste(vars, collapse = ", ")), row$fix)
    }
    row
  })

  dplyr::bind_rows(out) %>%
    dplyr::select(-.family, -.template, -.detail_t) %>%
    dplyr::arrange(match(severity, c("error", "warning", "note")), check, variable)
}

.no_issues <- function() {
  tibble(severity = character(), check = character(), variable = character(),
         detail = character(), fix = character())
}

# Structural and range validation --------------------------------------------

# Categorical variables that enter the regressions or the network. A code
# outside the codebook in one of these changes the results, so it is an error;
# elsewhere it is a warning.
ICPR_ANALYSED_CATEGORICAL <- c("minority", "sex", "urban", "substuse_drugs",
                               "physhealth", "menthealth", "sleepqual")

# "ref (8 items: ref1, ..., ref8)", or the item itself when there is only one.
.family_label <- function(family, items) {
  if (length(items) == 1L) items
  else sprintf("%s (%d items: %s)", family, length(items), paste(items, collapse = ", "))
}

.offset_fix <- function(items, by) {
  sprintf("transform:\n  - items: [%s]\n    op: offset\n    by: %+g",
          paste(items, collapse = ", "), by)
}

validate_site <- function(df) {

  issues <- list()
  vars   <- icpr_variables()
  items  <- icpr_item_table()
  num    <- function(v) suppressWarnings(as.numeric(as.character(v)))

  # -- values lost when read as numbers ---------------------------------------
  loss <- attr(df, "coercion_loss")
  for (i in seq_len(NROW(loss))) {
    issues[[length(issues) + 1]] <- .issue(
      "error", "not a number", loss$column[i],
      sprintf("%d value(s) could not be read as numbers and would silently become missing, e.g. %s.",
              loss$n[i], loss$examples[i]),
      "Correct these in your file, or map text labels to codebook numbers with\n# op: recode, e.g. map = list(`Yes` = 1, `No` = 0)."
    )
  }

  # -- required columns -------------------------------------------------------
  # A site that gave only the R-GPTS (RGPTS_only = 1) is not expected to carry
  # the rest of the battery.
  rgpts_only <- "RGPTS_only" %in% names(df) &&
    any(!is.na(df$RGPTS_only)) && all(num(df$RGPTS_only) == 1, na.rm = TRUE)
  req     <- icpr_required_columns(rgpts_only)
  all_na  <- req[vapply(req, function(v) !v %in% names(df) || all(is.na(df[[v]])),
                        logical(1))]
  for (v in all_na) {
    is_item <- v %in% items$name
    issues[[length(issues) + 1]] <- .issue(
      if (is_item) "error" else "warning",
      "required column",
      v,
      "Required column is absent or entirely missing.",
      sprintf("rename:\n  <your column name>: %s", v)
    )
  }

  # -- duplicate ids ----------------------------------------------------------
  if ("participant_id" %in% names(df)) {
    dup <- sum(duplicated(df$participant_id))
    if (dup > 0) {
      issues[[length(issues) + 1]] <- .issue(
        "error", "duplicate ids", "participant_id",
        sprintf("%d duplicated participant_id value(s).", dup),
        "Deduplicate before submitting, or exclude the repeats via exclude_ids."
      )
    }
  }

  # -- item ranges ------------------------------------------------------------
  # Checked per scale, not per item. A scale exported one point high pushes out
  # of range only the items someone answered at the top option; on a rarely
  # endorsed scale that may be a few items, and fixing only those would leave
  # the rest silently shifted. So the shift is read from the whole scale's
  # range and the fix covers every item in it.
  fam_shift <- list()
  for (fam in unique(items$family)) {
    fi <- items[items$family == fam, ]
    lo <- fi$lo[1]; hi <- fi$hi[1]
    xs <- lapply(setNames(nm = intersect(fi$name, names(df))), function(v) num(df[[v]]))
    xs <- Filter(function(x) !all(is.na(x)), xs)
    if (!length(xs)) next

    n_out <- vapply(xs, function(x) sum(x < lo | x > hi, na.rm = TRUE), numeric(1))
    obs   <- sort(unique(stats::na.omit(unlist(xs, use.names = FALSE))))
    f_lo  <- min(obs); f_hi <- max(obs)

    if (sum(n_out) > 0) {
      fix <- if (hi - lo == 1) {
        # A binary item shifted onto other codes is almost always a yes/no
        # exported as 1/2. An offset would preserve the range but silently
        # invert which answer counts as endorsement, so spell out the recode -
        # and only when exactly two codes are in use, since with three there
        # is no telling which two mean yes and no.
        if (length(obs) == 2L) {
          sprintf(paste0("transform:\n  - items: [%s]\n    op: recode\n    map: {%g: %g, %g: %g}\n",
                         "# CHECK THE DIRECTION: this assumes %g means yes/endorsed and %g means no.\n",
                         "# A plain offset would keep the range but invert the meaning."),
                  paste(names(xs), collapse = ", "), obs[1], hi, obs[2], lo, obs[1], obs[2])
        } else {
          sprintf("Values must be %g or %g; observed {%s}. Check the response options\n# used at your site, then use op: recode.",
                  lo, hi, paste(obs, collapse = ", "))
        }
      } else if (isTRUE(all.equal(f_hi - f_lo, hi - lo))) {
        # A whole-scale shift is the common cause and has a clean fix.
        fam_shift[[fam]] <- lo - f_lo
        .offset_fix(names(xs), lo - f_lo)
      } else {
        sprintf("Values must lie in [%g, %g]; observed [%g, %g]. Check the response\n# options used at your site, then use op: recode or op: rescale.",
                lo, hi, f_lo, f_hi)
      }

      out_items <- names(xs)[n_out > 0]
      issues[[length(issues) + 1]] <- .issue(
        "error", "out of range", .family_label(fam, names(xs)),
        sprintf("%d value(s) outside [%g, %g] in %d of %d item(s) (%s); observed range across the scale [%g, %g].",
                sum(n_out), lo, hi, length(out_items), length(xs),
                paste(out_items, collapse = ", "), f_lo, f_hi),
        fix
      )
    }

    for (v in names(xs)) {
      x <- xs[[v]]
      non_int <- sum(!is.na(x) & x != round(x))
      if (non_int > 0) {
        issues[[length(issues) + 1]] <- .issue(
          "warning", "non-integer", v,
          sprintf("%d non-integer value(s) on a categorical item.", non_int),
          "Check for averaged or imputed scores; items should be whole numbers."
        )
      }

      vals <- unique(x[!is.na(x)])
      if (length(vals) == 1L) {
        # Everyone at the bottom option is plausible for a rarely endorsed item
        # in a small sample; any other constant is almost always a mapping error.
        floor <- vals == lo
        issues[[length(issues) + 1]] <- .issue(
          if (floor) "warning" else "error", "no variance", v,
          if (floor) sprintf("Every participant gave the lowest response (%g). Plausible for a rarely endorsed item in a small sample.", lo)
          else "Item has a single value across all participants.",
          "Usually a column-mapping error; check this maps to the item you think."
        )
      }
    }
  }

  # The R-GPTS is one instrument exported as one block, so a shift found in one
  # part almost certainly applies to the other. A part with nothing out of
  # range is still included when no participant used its lowest option on any
  # item: on these rarely endorsed scales that is the signature of the same
  # shift falling short of the top option.
  for (parts in ICPR_COMPOSITES) {
    shifted <- intersect(names(fam_shift), parts)
    if (length(shifted) != 1L) next
    s <- fam_shift[[shifted]]
    for (o in setdiff(parts, shifted)) {
      fi <- items[items$family == o, ]
      present <- intersect(fi$name, names(df))
      x <- num(unlist(df[present], use.names = FALSE))
      x <- x[!is.na(x)]
      if (!length(x) || any(x < fi$lo[1] | x > fi$hi[1])) next
      if (min(x) + s < fi$lo[1] || max(x) + s > fi$hi[1]) next
      issues[[length(issues) + 1]] <- .issue(
        "error", "out of range", .family_label(o, present),
        sprintf("No value is out of range, but no participant used the lowest option (%g) on any %s item, and %s needs an offset of %+g. Both are parts of the R-GPTS, exported as one block, so %s is almost certainly shifted too.",
                fi$lo[1], o, shifted, s, o),
        .offset_fix(present, s)
      )
    }
  }

  # -- non-item variables -----------------------------------------------------
  for (i in seq_len(nrow(vars))) {
    v <- vars$name[i]
    if (!v %in% names(df)) next
    # Coerce before comparing: several of these arrive as free text (e.g. edu,
    # sleephrs), and comparing a character vector against a bound is a string
    # comparison, which silently reports nonsense.
    x <- num(df[[v]])
    if (all(is.na(x))) next

    if (vars$kind[i] == "numeric" && !is.na(vars$lo[i])) {
      n_out <- sum(x < vars$lo[i] | x > vars$hi[i], na.rm = TRUE)
      if (n_out > 0) {
        issues[[length(issues) + 1]] <- .issue(
          "warning", "out of range", v,
          sprintf("%d value(s) outside [%g, %g]: %s", n_out, vars$lo[i], vars$hi[i],
                  vars$label[i]),
          sprintf("transform:\n  - items: [%s]\n    op: na_if\n    values: [<sentinel values>]", v)
        )
      }
    }

    if (vars$kind[i] == "categorical" && !is.na(vars$codes[i])) {
      allowed <- as.numeric(strsplit(vars$codes[i], ",")[[1]])
      bad     <- setdiff(unique(x[!is.na(x)]), allowed)
      if (length(bad)) {
        analysed <- v %in% ICPR_ANALYSED_CATEGORICAL
        issues[[length(issues) + 1]] <- .issue(
          if (analysed) "error" else "warning", "off-codebook code", v,
          sprintf("Value(s) {%s} are not in the codebook {%s}. %s%s",
                  paste(bad, collapse = ", "), vars$codes[i], vars$label[i],
                  if (analysed) ". This variable is analysed, so the wrong codes change the results." else ""),
          sprintf("transform:\n  - items: [%s]\n    op: recode\n    map: {%s: <codebook value>}",
                  v, bad[1])
        )
      }
    }
  }

  # -- ISO-A3 country ---------------------------------------------------------
  if ("country" %in% names(df)) {
    cc <- unique(stats::na.omit(df$country))
    bad <- cc[!grepl("^[A-Z]{3}$", cc)]
    if (length(bad)) {
      issues[[length(issues) + 1]] <- .issue(
        "error", "country code", "country",
        sprintf("Not ISO-A3: %s", paste(bad, collapse = ", ")),
        "meta:\n  country: GBR   # three capitals, see https://en.wikipedia.org/wiki/ISO_3166-1_alpha-3"
      )
    }
  }

  if (!length(issues)) return(.no_issues())
  .consolidate_issues(bind_rows(issues))
}

# Psychometric diagnosis ------------------------------------------------------

# Item-rest correlation, anchored on the positively-worded items.
#
# A plain item-rest correlation tells you that a family's polarity is wrong but
# not which items to flip: when half a scale is reversed, the rest-score is
# itself incoherent and the check can indict the correct items. So the reference
# score is built from the items the codebook words in the family's own direction
# (family members that are not in icpr_reverse_keyed). Those items define which
# way "up" is, and anything correlating negatively with them needs reversing.
.item_rest_r <- function(df, items, family = NULL) {
  items <- intersect(items, names(df))
  if (length(items) < 3) return(NULL)
  m <- as.matrix(df[items])
  if (all(is.na(m))) return(NULL)

  rev_items <- if (is.null(family)) character(0) else (icpr_reverse_keyed[[family]] %||% character(0))
  anchor    <- setdiff(items, rev_items)
  # Fall back to the whole family if the anchor would be too thin to be stable.
  if (length(anchor) < 2) anchor <- items

  vapply(seq_along(items), function(j) {
    ref_cols <- setdiff(anchor, items[j])
    if (!length(ref_cols)) return(NA_real_)
    ref <- rowSums(m[, ref_cols, drop = FALSE], na.rm = FALSE)
    suppressWarnings(stats::cor(m[, j], ref, use = "pairwise.complete.obs"))
  }, numeric(1)) |> setNames(items)
}

#' @param baseline the stored baseline reference (`load_baseline()$reference`).
#'   Its per-scale alpha is the yardstick for internal consistency; without it
#'   a fixed alpha of 0.60 is used.
diagnose_site <- function(df, baseline = NULL) {

  issues <- list()
  fams   <- icpr_families()

  for (k in seq_len(nrow(fams))) {
    fam   <- fams$family[k]
    items <- intersect(fams$items[[k]], names(df))
    if (!length(items)) next
    if (all(vapply(df[items], function(v) all(is.na(v)), logical(1)))) next

    # -- polarity -------------------------------------------------------------
    r <- .item_rest_r(df, items, family = fam)
    if (!is.null(r)) {
      expected_rev <- icpr_reverse_keyed[[fam]] %||% character(0)
      flipped <- names(r)[!is.na(r) & r < 0]
      for (it in flipped) {
        note <- if (it %in% expected_rev) {
          sprintf("%s is reverse-worded and should already have been flipped into codebook direction.", it)
        } else {
          sprintf("%s is not a reverse-worded item, so a negative item-rest correlation points to a coding or translation error.", it)
        }
        issues[[length(issues) + 1]] <- .issue(
          "error", "polarity", it,
          sprintf("Item-rest r = %+.2f (%s scale, expected positive). %s", r[[it]], fam, note),
          sprintf("transform:\n  - items: [%s]\n    op: reverse", it)
        )
      }

      weak <- names(r)[!is.na(r) & r >= 0 & r < 0.15]
      for (it in weak) {
        issues[[length(issues) + 1]] <- .issue(
          "warning", "weak item", it,
          sprintf("Item-rest r = %+.2f (%s scale). Very low; check the translation and the response options.",
                  r[[it]], fam),
          NA_character_
        )
      }
    }

    # -- floor/ceiling: a scale that never uses its top or bottom option -------
    # Only meaningful once the values are inside the codebook range. A scale on
    # the wrong range already fails the range check with a better diagnosis, and
    # repeating it here would offer a second, worse fix for the same problem.
    lo <- fams$lo[k]; hi <- fams$hi[k]
    obs <- suppressWarnings(as.numeric(unlist(df[items], use.names = FALSE)))
    obs <- obs[!is.na(obs)]
    in_range <- length(obs) && min(obs) >= lo && max(obs) <= hi
    if (in_range) {
      if (min(obs) > lo) {
        issues[[length(issues) + 1]] <- .issue(
          "note", "unused option", fam,
          sprintf("No participant used the lowest option (%g); minimum observed is %g across the %s items. Check the response options if that is unexpected.",
                  lo, min(obs), fam),
          NA_character_
        )
      }
      if (max(obs) < hi) {
        issues[[length(issues) + 1]] <- .issue(
          "note", "unused option", fam,
          sprintf("No participant used the highest option (%g); maximum observed is %g across the %s items. Expected on a low-endorsement scale, but check the response options if that is unexpected.",
                  hi, max(obs), fam),
          NA_character_
        )
      }
    }

    # -- internal consistency vs the published baseline -----------------------
    if (length(items) >= 3) {
      a <- try(suppressWarnings(psych::alpha(df[items], check.keys = FALSE,
                                             warnings = FALSE)$total$raw_alpha),
               silent = TRUE)
      if (!inherits(a, "try-error") && !is.na(a)) {
        base_a <- if (!is.null(baseline)) baseline$alpha[[fam]] else NULL
        if (!is.null(base_a) && a < base_a - 0.15) {
          issues[[length(issues) + 1]] <- .issue(
            "warning", "low reliability", fam,
            sprintf("Cronbach's alpha = %.2f, against a pooled baseline of %.2f.", a, base_a),
            NA_character_
          )
        } else if (is.null(base_a) && a < 0.60) {
          issues[[length(issues) + 1]] <- .issue(
            "warning", "low reliability", fam,
            sprintf("Cronbach's alpha = %.2f.", a), NA_character_
          )
        }
      }
    }
  }

  # -- cross-scale anchors ----------------------------------------------------
  # These relationships are robust in the pooled data; a sign flip in one of
  # them is a strong signal that a whole scale is coded backwards.
  anchors <- list(
    list(a = paste0("who", 1:5), b = paste0("phq", 1:4),  sign = -1,
         label = "WHO-5 wellbeing vs PHQ-4 distress"),
    list(a = paste0("sfq", 1:8), b = paste0("phq", 1:4),  sign =  1,
         label = "SFQ social dysfunction vs PHQ-4 distress"),
    list(a = paste0("brs", 1:6), b = paste0("phq", 1:4),  sign = -1,
         label = "BRS resilience vs PHQ-4 distress"),
    list(a = paste0("lon", 1:3), b = paste0("per", 1:10), sign =  1,
         label = "Loneliness vs persecutory ideation"),
    list(a = paste0("ref", 1:8), b = paste0("per", 1:10), sign =  1,
         label = "Ideas of reference vs persecutory ideation"),
    list(a = paste0("bfne",1:8), b = paste0("ref", 1:8),  sign =  1,
         label = "Fear of negative evaluation vs ideas of reference")
  )

  for (an in anchors) {
    ia <- intersect(an$a, names(df)); ib <- intersect(an$b, names(df))
    if (length(ia) < 2 || length(ib) < 2) next
    sa <- rowSums(df[ia], na.rm = FALSE)
    sb <- rowSums(df[ib], na.rm = FALSE)
    if (sum(!is.na(sa) & !is.na(sb)) < 30) next
    r <- suppressWarnings(stats::cor(sa, sb, use = "pairwise.complete.obs"))
    if (is.na(r)) next
    if (sign(r) != an$sign && abs(r) > 0.10) {
      issues[[length(issues) + 1]] <- .issue(
        "error", "anchor correlation", an$label,
        sprintf("r = %+.2f, but this association is %s in every site collected so far. One of the two scales is probably coded in the wrong direction.",
                r, ifelse(an$sign > 0, "positive", "negative")),
        "Re-check the response options for both scales against the codebook, then use op: reverse on the affected family."
      )
    }
  }

  # -- careless responding ----------------------------------------------------
  flag <- straight_line_flag(df)
  n_sl <- sum(flag, na.rm = TRUE)
  if (n_sl > 0) {
    issues[[length(issues) + 1]] <- .issue(
      "note", "careless responding", "R-GPTS",
      sprintf("%d participant(s) (%.1f%%) meet the near-straight-line criterion on the R-GPTS and are excluded from analysis, matching the published pipeline.",
              n_sl, 100 * n_sl / nrow(df)),
      NA_character_
    )
  }

  if (!length(issues)) return(.no_issues())
  .consolidate_issues(bind_rows(issues))
}

# Near-straight-line responding on the R-GPTS.
# Applied exactly as in the published analysis, so that a contributed site
# excludes the same kind of participant the published sites did.
straight_line_flag <- function(df) {
  dominant <- function(M) {
    t(apply(M, 1, function(r) {
      r <- r[!is.na(r)]
      if (!length(r)) return(c(NA, NA))
      tb <- table(r)
      c(max(tb), as.numeric(names(tb)[which.max(tb)]))
    }))
  }
  ref_cols <- intersect(paste0("ref", 1:8),  names(df))
  per_cols <- intersect(paste0("per", 1:10), names(df))
  if (length(ref_cols) < 8 || length(per_cols) < 10) return(rep(0L, nrow(df)))

  rd <- dominant(as.matrix(df[ref_cols]))
  pd <- dominant(as.matrix(df[per_cols]))
  as.integer(rd[, 1] >= 6 & rd[, 2] %in% c(2, 3) &
             pd[, 1] >= 8 & pd[, 2] %in% c(2, 3))
}

# Missingness summary by scale family ----------------------------------------

missingness_by_family <- function(df) {
  fams <- icpr_families()
  purrr::map_dfr(seq_len(nrow(fams)), function(k) {
    items <- intersect(fams$items[[k]], names(df))
    if (!length(items)) return(NULL)
    m <- as.matrix(df[items])
    tibble(
      family        = fams$family[k],
      n_items       = length(items),
      pct_cells_na  = 100 * mean(is.na(m)),
      n_complete    = sum(stats::complete.cases(m)),
      pct_complete  = 100 * mean(stats::complete.cases(m))
    )
  })
}

# Console reporting -----------------------------------------------------------

#' Print an issues table to the console, grouped by severity, with fixes.
print_issues <- function(issues, show_fixes = TRUE) {
  if (!nrow(issues)) {
    message("      All checks passed.")
    return(invisible(issues))
  }

  n_err <- sum(issues$severity == "error")
  message(sprintf("      %d issue(s): %d error(s), %d warning(s), %d note(s)",
                  nrow(issues), n_err,
                  sum(issues$severity == "warning"),
                  sum(issues$severity == "note")))

  for (sev in c("error", "warning", "note")) {
    sub <- issues[issues$severity == sev, , drop = FALSE]
    if (!nrow(sub)) next
    message("\n      ", toupper(sev), " (", nrow(sub), ")")
    for (i in seq_len(nrow(sub))) {
      message(sprintf("        [%s] %s", sub$check[i], sub$variable[i]))
      message("            ", sub$detail[i])
      if (show_fixes && !is.na(sub$fix[i]) && sev != "note") {
        for (ln in strsplit(sub$fix[i], "\n")[[1]]) message("            | ", ln)
      }
    }
  }
  invisible(issues)
}

#' Translate a fix into the R list syntax the `transform` list in RUN_ME.R uses.
#'
#' The checks describe a fix compactly; this renders the same thing as R code
#' that can be pasted straight into RUN_ME.R. A fix with a `<placeholder>` for a
#' value only the contributor knows is not code yet, so it returns NA and is
#' shown as advice instead.
fix_as_r <- function(fix) {
  if (is.na(fix) || grepl("<[^>]+>", fix)) return(NA_character_)
  items <- regmatches(fix, regexpr("items: \\[[^]]*\\]", fix))
  op    <- regmatches(fix, regexpr("op: [a-z_]+", fix))
  if (!length(items) || !length(op)) return(NA_character_)

  it <- sub("^items: \\[", "", sub("\\]$", "", items))
  it <- trimws(strsplit(it, ",")[[1]])
  it_r <- if (length(it) == 1) sprintf('"%s"', it)
          else sprintf('c(%s)', paste(sprintf('"%s"', it), collapse = ", "))
  op_r <- sub("^op: ", "", op)

  extra <- ""
  by <- regmatches(fix, regexpr("by: [-+0-9.]+", fix))
  if (length(by)) extra <- sprintf(", by = %s", sub("^by: ", "", by))
  mp <- regmatches(fix, regexpr("map: \\{[^}]*\\}", fix))
  if (length(mp)) {
    pairs <- strsplit(gsub("[{}]", "", sub("^map: ", "", mp)), ",")[[1]]
    pairs <- vapply(trimws(pairs), function(pp) {
      kv <- trimws(strsplit(pp, ":")[[1]])
      sprintf("`%s` = %s", kv[1], kv[2])
    }, character(1))
    extra <- sprintf(", map = list(%s)", paste(pairs, collapse = ", "))
  }
  vl <- regmatches(fix, regexpr("values: \\[[^]]*\\]", fix))
  if (length(vl)) {
    v <- trimws(strsplit(sub("^values: \\[", "", sub("\\]$", "", vl)), ",")[[1]])
    extra <- sprintf(", values = c(%s)", paste(v, collapse = ", "))
  }

  sprintf('list(items = %s, op = "%s"%s)', it_r, op_r, extra)
}

#' The fixes in an issues table as lines of R for the `transform` list.
#'
#' Every line parses as R. Fixes that need a value only the contributor knows
#' follow the list as comments, to be completed and moved into it by hand.
fixes_as_r_block <- function(issues) {
  fx <- issues$fix[issues$severity != "note" & !is.na(issues$fix)]
  if (!length(fx)) return(character())
  code <- unique(stats::na.omit(vapply(fx, fix_as_r, character(1), USE.NAMES = FALSE)))
  todo <- unique(fx[grepl("<[^>]+>", fx) & grepl("op: ", fx, fixed = TRUE)])
  c(if (length(code)) c("transform = list(",
                        paste0("  ", code, c(rep(",", length(code) - 1L), "")),
                        ")"),
    if (length(todo)) c("# Need a value only you know; complete, then add to the list:",
                        paste0("#   ", sub("^#\\s*", "", unlist(strsplit(todo, "\n"))))))
}
