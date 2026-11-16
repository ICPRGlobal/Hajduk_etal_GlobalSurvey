# R/mapping.R ----------------------------------------------------------
# Proposes the `rename` map for a contributed export.
#
# Writing that map by hand is the largest single source of error in onboarding a
# site: roughly thirty lines, each of which silently corrupts the analysis if it
# is wrong. This proposes it, states how confident it is about each column, and
# says plainly which ones a human has to decide.
#
# It never maps on name similarity alone. Names are an unreliable guide: a
# column called `RGPTS_1` resembles `RGPTS_only` at least as much as it
# resembles `ref1`, and a confident wrong match produces a plausible dataset
# that is nonsense. The strategies below are therefore ordered from most to
# least certain, and stop as soon as one of them is sure:
#
#   exact      the column already uses its codebook name
#   alias      a rename seen in a real export (see ICPR_ALIASES)
#   stem       a numbered block whose stem names a known instrument
#              (RGPTS_1..18, UCLA_1..3, Resilienz.RES1..6), confirmed by size
#              and observed range
#   shape      an unnamed contiguous block of numeric columns whose count,
#              range and internal coherence fit exactly one scale
#   ambiguous  fits, but more than one scale fits equally well
#   none       no proposal; the contributor decides
#
# Nothing here writes to the data. It emits a proposal for a human to confirm.

suppressMessages({
  library(dplyr); library(tibble); library(purrr)
})

.norm <- function(x) gsub("[^a-z0-9]", "", tolower(x))

# Single-column renames seen in the exports collected so far. Keys are
# normalised, so case and punctuation do not matter.
ICPR_ALIASES <- c(
  prolificid = "participant_id", responseid = "participant_id",
  respondentid = "participant_id", participantpublicid = "participant_id",
  id = "participant_id", subjectid = "participant_id",
  startdate = "start_date", enddate = "end_date", datestamp = "end_date",
  ledder = "ladder", education = "edu", urbancoding = "urban",
  psyshealth = "physhealth", paraassoc = "par_assoc", parexpa = "par_exp",
  substancealc = "substuse_alc", substancedrugs = "substuse_drugs",
  frlnsn2 = "frlsns2", re3 = "ref3", stq4 = "sfq4", btp9 = "btq9"
)

# Instrument stems seen in real exports, mapped to the scale they name.
# `rgpts` is the two subscales as one 18-item instrument, which is how every
# platform exports it.
ICPR_STEMS <- list(
  rgpts   = c("rgpts", "gpts", "gptsgpts", "rgptsrgpts", "paranoia"),
  trust   = c("trust"),
  frlsns  = c("lsnsfriendships", "lsnsfriends", "lsnsfs", "fs", "friendships",
              "frlsns", "lsnsfr"),
  flsns   = c("lsnsfamily", "lsnsfa", "fa", "family", "flsns", "lsnsfam"),
  brs     = c("brs", "res", "resilienz", "resilience", "resilienzres"),
  bfne    = c("bfne", "bfnebfne", "fne"),
  lon     = c("ucla", "uclaucla", "lon", "loneliness", "ucla3"),
  phq     = c("phq", "phq4", "phqphq"),
  btq     = c("btq", "btqbtq", "trauma"),
  who     = c("who", "who5", "whowho", "wellbeing"),
  sfq     = c("sfq", "sfqsfq")
)

# Composite instruments (one exported block that splits into several scales)
# are ICPR_COMPOSITES, in codebook.R.

.family_spec <- function(fam) {
  f <- icpr_families()
  i <- match(fam, f$family)
  if (is.na(i)) return(NULL)
  list(family = fam, items = f$items[[i]], n = length(f$items[[i]]),
       lo = f$lo[i], hi = f$hi[i])
}

#' Expand a scale name (or composite) into its ordered canonical item names.
.target_items <- function(key) {
  if (!is.null(ICPR_COMPOSITES[[key]])) {
    return(unlist(lapply(ICPR_COMPOSITES[[key]],
                         function(f) .family_spec(f)$items), use.names = FALSE))
  }
  s <- .family_spec(key)
  if (is.null(s)) NULL else s$items
}

.target_range <- function(key) {
  fams <- if (!is.null(ICPR_COMPOSITES[[key]])) ICPR_COMPOSITES[[key]] else key
  specs <- lapply(fams, .family_spec)
  list(lo = min(vapply(specs, `[[`, numeric(1), "lo")),
       hi = max(vapply(specs, `[[`, numeric(1), "hi")))
}

# Column profiling -------------------------------------------------------------

.profile_columns <- function(df) {
  map_dfr(seq_along(df), function(i) {
    v <- df[[i]]
    num <- suppressWarnings(as.numeric(as.character(v)))
    obs <- num[!is.na(num)]
    tibble(
      position  = i,
      header    = names(df)[i],
      n_obs     = length(obs),
      numeric   = length(obs) > 0 && mean(!is.na(num)) > 0.8,
      integerish= length(obs) > 0 && all(obs == round(obs)),
      lo        = if (length(obs)) min(obs) else NA_real_,
      hi        = if (length(obs)) max(obs) else NA_real_,
      n_levels  = length(unique(obs))
    )
  })
}

# Mean pairwise correlation: a real scale block hangs together.
.coherence <- function(df, cols) {
  m <- suppressWarnings(as.matrix(sapply(df[cols], function(v) as.numeric(as.character(v)))))
  m <- m[stats::complete.cases(m), , drop = FALSE]
  if (nrow(m) < 20 || ncol(m) < 2) return(NA_real_)
  if (any(apply(m, 2, stats::sd) == 0)) return(NA_real_)
  cc <- suppressWarnings(stats::cor(m))
  diag(cc) <- NA
  mean(cc, na.rm = TRUE)
}

# Stem detection ---------------------------------------------------------------
# Splits "RGPTS_12" into ("rgpts", 12); "GPTS.GPTS9." into ("gptsgpts", 9).

.split_stem <- function(header) {
  h <- gsub("[^A-Za-z0-9]+$", "", header)          # trailing punctuation
  m <- regmatches(h, regexec("^(.*?)([0-9]+)$", h))[[1]]
  if (length(m) != 3) return(NULL)
  list(stem = .norm(m[2]), index = as.integer(m[3]))
}

.match_stem <- function(stem) {
  for (key in names(ICPR_STEMS)) {
    if (stem %in% ICPR_STEMS[[key]]) return(key)
  }
  NULL
}

# Orientation of the R-GPTS block ---------------------------------------------
# Part A (ideas of reference, 8 items) is endorsed more than Part B
# (persecutory, 10 items): item means 0.89 against 0.58 in the pooled data, and
# fear of negative evaluation correlates more with A (.50) than B (.35). Both
# signals are used; when they disagree the block is flagged rather than guessed.

.orient_rgpts <- function(df, cols, bfne_cols = NULL) {
  num <- function(cs) suppressWarnings(as.matrix(sapply(df[cs], function(v) as.numeric(as.character(v)))))
  first8 <- num(cols[1:8]); last10 <- num(cols[9:18])

  m1 <- mean(first8, na.rm = TRUE); m2 <- mean(last10, na.rm = TRUE)
  by_mean <- if (is.na(m1) || is.na(m2) || isTRUE(all.equal(m1, m2))) NA else m1 > m2

  by_fne <- NA
  if (!is.null(bfne_cols) && length(bfne_cols) >= 4) {
    f <- rowSums(num(bfne_cols), na.rm = FALSE)
    r1 <- suppressWarnings(stats::cor(f, rowSums(first8), use = "pairwise.complete.obs"))
    r2 <- suppressWarnings(stats::cor(f, rowSums(last10), use = "pairwise.complete.obs"))
    if (!is.na(r1) && !is.na(r2)) by_fne <- r1 > r2
  }

  votes <- c(by_mean, by_fne)
  votes <- votes[!is.na(votes)]
  if (!length(votes)) {
    return(list(forward = TRUE, confidence = "ambiguous",
                note = "Could not tell Part A from Part B; assuming file order (A then B). Verify against your questionnaire."))
  }
  if (length(unique(votes)) > 1) {
    return(list(forward = TRUE, confidence = "ambiguous",
                note = "Part A/B orientation signals disagree; assuming file order (A then B). Verify against your questionnaire."))
  }
  list(forward = votes[1], confidence = if (length(votes) == 2) "stem" else "shape",
       note = if (votes[1]) NA_character_
              else "The first eight items look like Part B, not Part A: this block appears to be in reverse order. Verify against your questionnaire.")
}

# Main entry point -------------------------------------------------------------

#' Propose a `rename` map for a raw export.
#'
#' @param df the raw data, read but not renamed.
#' @return a tibble with one row per column: `header`, `proposed` (the codebook
#'   name, or NA), `confidence`, `basis` and a `note` wherever a human has to
#'   decide something.
suggest_mapping <- function(df) {

  canon  <- c(icpr_variables()$name, icpr_items())
  canon_n <- .norm(canon)
  prof   <- .profile_columns(df)

  proposed   <- rep(NA_character_, ncol(df))
  confidence <- rep("none", ncol(df))
  basis      <- rep(NA_character_, ncol(df))
  note       <- rep(NA_character_, ncol(df))
  names(proposed) <- names(df)

  take <- function(idx, to, conf, why, msg = NA_character_) {
    proposed[idx]   <<- to
    confidence[idx] <<- conf
    basis[idx]      <<- why
    note[idx]       <<- msg
  }

  # --- 1. the codebook name, exactly or up to case and punctuation ----------
  # "exact" is reserved for a literally identical name, because the harmoniser
  # matches column names as strings: `Trust_1` is not `trust1`, and a column
  # left out of the rename block on the grounds that it "already matches" would
  # be silently dropped from the analysis.
  hn <- .norm(names(df))
  for (i in seq_along(df)) {
    j <- match(hn[i], canon_n)
    if (is.na(j) || canon[j] %in% proposed) next
    if (identical(names(df)[i], canon[j])) {
      take(i, canon[j], "exact", "codebook name")
    } else {
      take(i, canon[j], "alias", "codebook name, differing only in case or punctuation")
    }
  }

  # --- 2. curated aliases ----------------------------------------------------
  for (i in which(is.na(proposed))) {
    # [[ ]] errors on a missing name for a character vector; match() does not
    a <- unname(ICPR_ALIASES[match(hn[i], names(ICPR_ALIASES))])
    if (!is.na(a) && !a %in% proposed) take(i, a, "alias", "known export alias")
  }

  # --- 3. numbered blocks whose stem names an instrument --------------------
  stems <- lapply(seq_along(df), function(i) if (is.na(proposed[i])) .split_stem(names(df)[i]) else NULL)
  have  <- which(!vapply(stems, is.null, logical(1)))

  if (length(have)) {
    key_of <- vapply(have, function(i) {
      k <- .match_stem(stems[[i]]$stem); if (is.null(k)) NA_character_ else k
    }, character(1))

    for (key in unique(stats::na.omit(key_of))) {
      idx <- have[which(key_of == key)]
      idx <- idx[order(vapply(stems[idx], `[[`, integer(1), "index"))]
      items <- .target_items(key)
      if (is.null(items)) next

      if (length(idx) != length(items)) {
        note[idx] <- sprintf("Stem '%s' suggests the %s (%d items) but %d columns carry it. Map these by hand.",
                             stems[[idx[1]]]$stem, key, length(items), length(idx))
        confidence[idx] <- "ambiguous"
        basis[idx] <- "stem, wrong count"
        next
      }

      rng <- .target_range(key)
      obs <- prof[idx, ]
      fits <- all(is.na(obs$lo) | (obs$lo >= rng$lo - 1 & obs$hi <= rng$hi + 1))

      if (key == "rgpts") {
        bfne_cols <- names(df)[which(proposed %in% paste0("bfne", 1:8))]
        or <- .orient_rgpts(df, names(df)[idx], bfne_cols)
        if (!or$forward) items <- c(paste0("per", 1:10), paste0("ref", 1:8))
        for (k in seq_along(idx)) {
          take(idx[k], items[k],
               if (or$confidence == "ambiguous") "ambiguous" else "stem",
               "instrument stem + item order", or$note)
        }
      } else {
        for (k in seq_along(idx)) {
          take(idx[k], items[k], if (fits) "stem" else "ambiguous",
               "instrument stem + item order",
               if (fits) NA_character_ else
                 sprintf("Values fall outside the codebook range [%g, %g] for %s; the mapping may still be right, and the data checks will say.",
                         rng$lo, rng$hi, key))
        }
      }
    }
  }

  # --- 4. unnamed contiguous blocks, matched on shape -----------------------
  # Matching on the observed range being *inside* the codebook range would miss
  # the common case: a scale exported one point high (0-4 recorded as 1-5) is
  # exactly what this pipeline exists to catch, and it still needs mapping. So
  # blocks are matched on the *span* of the range and the number of response
  # options used, not on absolute position. The data checks then catch the shift.
  .fits_shape <- function(key, run) {
    items <- .target_items(key)
    if (is.null(items) || length(items) != length(run)) return(FALSE)
    rng <- .target_range(key)
    obs_lo <- min(prof$lo[run], na.rm = TRUE); obs_hi <- max(prof$hi[run], na.rm = TRUE)
    if (!is.finite(obs_lo) || !is.finite(obs_hi)) return(FALSE)
    span_ok   <- (obs_hi - obs_lo) <= (rng$hi - rng$lo)
    levels_ok <- max(prof$n_levels[run]) <= (rng$hi - rng$lo + 2)
    span_ok && levels_ok
  }

  .assign_block <- function(run, key, coh, ambiguous_with = NULL) {
    items <- .target_items(key)
    if (key == "rgpts") {
      bfne_cols <- names(df)[which(proposed %in% paste0("bfne", 1:8))]
      or <- .orient_rgpts(df, names(df)[run], bfne_cols)
      if (!or$forward) items <- c(paste0("per", 1:10), paste0("ref", 1:8))
      extra <- or$note
    } else {
      extra <- NA_character_
    }
    obs_lo <- min(prof$lo[run], na.rm = TRUE); obs_hi <- max(prof$hi[run], na.rm = TRUE)
    why <- sprintf("block of %d, range [%g, %g]%s", length(run), obs_lo, obs_hi,
                   if (is.na(coh)) "" else sprintf(", mean item r = %.2f", coh))

    if (!is.null(ambiguous_with)) {
      msg <- sprintf("This block fits %s equally well and there is no signal to choose between them. Proposed %s on file order; confirm which it is.",
                     paste(ambiguous_with, collapse = " and "), key)
      conf <- "ambiguous"
    } else {
      msg <- sprintf("Matched on shape alone, not on the column name. Confirm this block is the %s.", key)
      conf <- "shape"
    }
    if (!is.na(extra)) msg <- paste(msg, extra)
    for (k in seq_along(run)) take(run[k], items[k], conf, why, msg)
    sub("[0-9]+$", "", items)
  }

  free <- which(is.na(proposed) & prof$numeric & prof$integerish & prof$n_levels > 1)
  if (length(free)) {
    runs <- split(free, cumsum(c(1, diff(free) != 1)))
    assigned_fams <- unique(sub("[0-9]+$", "", stats::na.omit(proposed)))
    all_keys <- c(names(ICPR_COMPOSITES), icpr_families()$family)

    for (run in runs) {
      if (length(run) < 3) next

      unclaimed <- function(key) {
        items <- .target_items(key)
        !is.null(items) && !any(sub("[0-9]+$", "", items) %in% assigned_fams)
      }

      # (a) the whole run as one scale
      cand <- Filter(function(k) unclaimed(k) && .fits_shape(k, run), all_keys)

      if (length(cand)) {
        coh <- .coherence(df, names(df)[run])
        if (!is.na(coh) && coh < 0.10) next   # not an internally coherent scale
        key <- cand[[1]]
        assigned_fams <- c(assigned_fams,
                           .assign_block(run, key, coh,
                                         ambiguous_with = if (length(cand) > 1) cand else NULL))
        next
      }

      # (b) two consecutive scales exported as one block, which is how the
      #     friendship and family LSNS usually arrive
      done <- FALSE
      if (length(run) < 6) next   # each part needs at least three columns
      for (cut in seq(3, length(run) - 3)) {
        r1 <- run[seq_len(cut)]; r2 <- run[-seq_len(cut)]
        c1 <- Filter(function(k) unclaimed(k) && .fits_shape(k, r1), all_keys)
        c2 <- Filter(function(k) unclaimed(k) && .fits_shape(k, r2), all_keys)
        c2 <- setdiff(c2, c1[1])
        if (!length(c1) || !length(c2)) next
        coh1 <- .coherence(df, names(df)[r1]); coh2 <- .coherence(df, names(df)[r2])
        if ((!is.na(coh1) && coh1 < 0.10) || (!is.na(coh2) && coh2 < 0.10)) next
        assigned_fams <- c(assigned_fams,
          .assign_block(r1, c1[[1]], coh1, ambiguous_with = if (length(c1) > 1) c1 else NULL),
          .assign_block(r2, c2[[1]], coh2, ambiguous_with = if (length(c2) > 1) c2 else NULL))
        done <- TRUE
        break
      }
      if (done) next
    }
  }

  tibble(position = seq_along(df), header = names(df),
         proposed = unname(proposed), confidence = confidence,
         basis = basis, note = note,
         n_obs = prof$n_obs, lo = prof$lo, hi = prof$hi) %>%
    mutate(confidence = factor(confidence,
                               levels = c("exact", "alias", "stem", "shape",
                                          "ambiguous", "none")))
}

# Output -----------------------------------------------------------------------

#' The `rename = list(...)` block to paste into RUN_ME.R.
#'
#' Columns that already carry their codebook name are omitted: renaming them to
#' themselves is noise. Proposals marked ambiguous carry a comment, so a block
#' pasted without reading the notes still shows which lines need a decision.
mapping_as_r <- function(mapping, include_exact = FALSE) {
  m <- mapping %>%
    filter(!is.na(proposed)) %>%
    # a row is omitted only when the header is already literally the codebook
    # name, whatever the mapper recorded as its confidence
    { if (include_exact) . else filter(., header != proposed) }
  if (!nrow(m)) return("rename = list()")

  needs_backtick <- !grepl("^[A-Za-z.][A-Za-z0-9._]*$", m$header)
  lhs <- ifelse(needs_backtick, sprintf("`%s`", m$header), m$header)
  lines <- sprintf('    %s = "%s"%s%s', lhs, m$proposed,
                   ifelse(seq_len(nrow(m)) < nrow(m), ",", ""),
                   ifelse(m$confidence %in% "ambiguous", "  # AMBIGUOUS - confirm", ""))
  paste(c("  rename = list(", lines, "  ),"), collapse = "\n")
}

#' Print the proposal, loudest about what a human still has to decide.
print_mapping <- function(mapping, show_r = TRUE) {

  tally <- table(mapping$confidence)
  message("      ", nrow(mapping), " columns read")
  for (lv in names(tally)) {
    if (tally[[lv]] == 0) next
    label <- switch(lv,
      exact = "already use codebook names",
      alias = "matched a known alias, or differ only in case or punctuation",
      stem  = "matched an instrument block by name and shape",
      shape = "matched a scale by shape alone",
      ambiguous = "AMBIGUOUS - decide these yourself",
      none  = "unmatched")
    message(sprintf("        %4d  %s", tally[[lv]], label))
  }

  flagged <- mapping %>% filter(!is.na(note))
  if (nrow(flagged)) {
    message("\n      Check these before you trust the mapping:")
    for (n in unique(flagged$note)) {
      cols <- flagged$header[flagged$note == n]
      message("        ", paste(utils::head(cols, 6), collapse = ", "),
              if (length(cols) > 6) sprintf(" ... (%d columns)", length(cols)) else "")
      message("            ", n)
    }
  }

  unmatched <- mapping %>% filter(is.na(proposed))
  if (nrow(unmatched)) {
    message("\n      Not matched to anything in the codebook (ignored unless you map them):")
    message("        ", paste(unmatched$header, collapse = ", "))
  }

  if (show_r) {
    message("\n      Paste this into section 1 of RUN_ME.R, replacing `rename`:\n")
    cat(mapping_as_r(mapping), "\n\n", sep = "")
  }
  invisible(mapping)
}
