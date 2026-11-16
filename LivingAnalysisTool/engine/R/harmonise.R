# R/harmonise.R --------------------------------------------------------
# Harmonisation of a contributed site dataset.
#
# A site describes its export declaratively in the SITE list at the top of
# RUN_ME.R: which columns to rename, and a short list of numeric fixes. Every
# transformation the published cleaning script performs by hand has an
# equivalent operation here, so nothing needs to be written in code per site.

suppressMessages({
  library(dplyr)
  library(tibble)
  library(purrr)
})

# Item selectors --------------------------------------------------------------
# Accepts: "ref3", "ref1-8" (range within a family), "brs" (whole family),
# or a vector mixing all three.

expand_items <- function(x) {
  fams <- icpr_families()
  out <- unlist(lapply(x, function(tok) {
    tok <- trimws(as.character(tok))

    # whole family, e.g. "brs"
    if (tok %in% fams$family) {
      return(fams$items[[match(tok, fams$family)]])
    }

    # range, e.g. "ref1-8" or "per2-10"
    m <- regmatches(tok, regexec("^([A-Za-z_]+)([0-9]+)-([0-9]+)$", tok))[[1]]
    if (length(m) == 4L) {
      stem <- m[2]; from <- as.integer(m[3]); to <- as.integer(m[4])
      if (to < from) stop("Bad item range '", tok, "': end is before start.", call. = FALSE)
      return(paste0(stem, seq(from, to)))
    }

    tok
  }), use.names = FALSE)

  unique(out)
}

# Reading the spec ------------------------------------------------------------

#' Validate a site specification supplied as an R list.
#'
#' This is what the SITE list at the top of RUN_ME.R builds, so a contributor
#' describes their data in the script itself rather than in a separate file.
as_site_spec <- function(spec, source = "<inline>") {

  if (!is.list(spec)) stop("A site specification must be a list.", call. = FALSE)

  required <- c("site_id", "file", "meta")
  missing  <- setdiff(required, names(spec))
  if (length(missing)) {
    stop("The site specification (", source, ") is missing required key(s): ",
         paste(missing, collapse = ", "),
         call. = FALSE)
  }

  meta_required <- c("site", "country", "data_pop")
  meta_missing  <- setdiff(meta_required, names(spec$meta))
  if (length(meta_missing)) {
    stop("The site specification (", source, ") has a `meta` missing required key(s): ",
         paste(meta_missing, collapse = ", "), call. = FALSE)
  }

  if (!grepl("^[A-Z]{3}$", spec$meta$country)) {
    stop("meta.country must be an ISO-A3 code in capitals (e.g. 'GBR'), got: ",
         spec$meta$country, call. = FALSE)
  }

  spec
}

# Transformation ops ----------------------------------------------------------

.item_bounds <- function(item) {
  tbl <- icpr_item_table()
  i <- match(item, tbl$name)
  if (is.na(i)) return(NULL)
  list(lo = tbl$lo[i], hi = tbl$hi[i])
}

#' A column as numeric, recording every value that does not survive.
#'
#' Free-text numeric fields (ICPR_TEXT_NUMERIC) are parsed, so "15,5" and
#' "37 years" are kept; everything else is coerced. Any non-blank value that
#' becomes NA is logged, and validate_site() reports it as an error rather than
#' letting it pass into imputation as an ordinary missing value.
.as_number <- function(v, col, log) {
  if (is.numeric(v)) return(v)
  out <- if (col %in% ICPR_TEXT_NUMERIC) parse_text_number(v, col)
         else suppressWarnings(as.numeric(as.character(v)))
  txt  <- trimws(as.character(v))
  lost <- !is.na(v) & nzchar(txt) & is.na(out)
  if (any(lost)) log$lose(col, sum(lost), unique(txt[lost]))
  out
}

.apply_op <- function(df, step, log) {
  op    <- step$op
  items <- expand_items(step$items)
  present <- intersect(items, names(df))
  absent  <- setdiff(items, names(df))

  if (length(absent)) {
    log$warn(sprintf("op '%s': column(s) not in data, skipped: %s",
                     op, paste(absent, collapse = ", ")))
  }
  if (!length(present)) return(list(df = df, log = log))

  # recode matches the values as written, so text labels can be mapped to
  # codebook numbers before anything is coerced
  if (op != "recode") {
    df[present] <- lapply(present, function(cl) .as_number(df[[cl]], cl, log))
  }

  if (op == "offset") {
    by <- step$by
    if (is.null(by)) stop("op 'offset' needs a `by:` value.", call. = FALSE)
    df[present] <- lapply(df[present], function(v) v + by)
    log$note(sprintf("offset %+g applied to %s", by, paste(present, collapse = ", ")))

  } else if (op == "reverse") {
    # Reverse within the canonical bounds for that item unless told otherwise.
    for (it in present) {
      b <- if (!is.null(step$lo) && !is.null(step$hi)) {
        list(lo = step$lo, hi = step$hi)
      } else {
        .item_bounds(it)
      }
      if (is.null(b)) {
        stop("op 'reverse' on non-codebook column '", it,
             "' needs explicit `lo:` and `hi:`.", call. = FALSE)
      }
      df[[it]] <- (b$lo + b$hi) - df[[it]]
      log$note(sprintf("reversed %s within [%g, %g]", it, b$lo, b$hi))
    }

  } else if (op == "recode") {
    map <- step$map
    if (is.null(map)) stop("op 'recode' needs a `map:`.", call. = FALSE)
    to <- suppressWarnings(as.numeric(unlist(map, use.names = FALSE)))
    df[present] <- lapply(present, function(cl) {
      v   <- df[[cl]]
      key <- trimws(as.character(v))
      # numeric keys match numerically, so `1` also matches a value of 1.0
      idx <- match(key, trimws(names(map)))
      num <- suppressWarnings(as.numeric(key))
      need <- is.na(idx) & !is.na(num)
      idx[need] <- match(num[need], suppressWarnings(as.numeric(names(map))))
      .as_number(ifelse(is.na(idx), key, as.character(to[idx])), cl, log)
    })
    log$note(sprintf("recoded %s via {%s}", paste(present, collapse = ", "),
                     paste(names(map), unlist(map), sep = "->", collapse = ", ")))

  } else if (op == "rescale") {
    # Linear rescale from the site's declared response range onto the
    # canonical range. The source range must be stated: inferring it from the
    # observed values would map each item differently whenever a participant
    # sample did not use an item's extreme options.
    to   <- step$to
    from <- step$from
    if (length(from) != 2L) {
      stop("op 'rescale' needs `from = c(lo, hi)`: the lowest and highest response ",
           "options your site's scale offered (e.g. from = c(1, 11)).", call. = FALSE)
    }
    for (it in present) {
      b <- if (!is.null(to)) list(lo = to[[1]], hi = to[[2]]) else .item_bounds(it)
      if (is.null(b)) stop("op 'rescale' on '", it, "' needs a `to: [lo, hi]`.", call. = FALSE)
      f_lo <- from[[1]]; f_hi <- from[[2]]
      if (isTRUE(all.equal(f_lo, f_hi))) {
        log$warn(sprintf("rescale %s: source range is degenerate, skipped", it))
        next
      }
      df[[it]] <- (df[[it]] - f_lo) / (f_hi - f_lo) * (b$hi - b$lo) + b$lo
      log$note(sprintf("rescaled %s from [%g, %g] to [%g, %g]", it, f_lo, f_hi, b$lo, b$hi))
    }

  } else if (op == "na_if") {
    vals <- suppressWarnings(as.numeric(step$values))
    df[present] <- lapply(df[present], function(v) ifelse(v %in% vals, NA_real_, v))
    log$note(sprintf("set %s to NA in %s", paste(step$values, collapse = "/"),
                     paste(present, collapse = ", ")))

  } else {
    stop("Unknown op '", op, "'. Supported: offset, reverse, recode, rescale, na_if.",
         call. = FALSE)
  }

  list(df = df, log = log)
}

# A tiny collector so the site report can show exactly what was done.
harmonisation_log <- function() {
  notes <- character(); warns <- character()
  lost  <- tibble(column = character(), n = integer(), examples = character())
  list(
    note = function(x) { notes <<- c(notes, x); invisible(NULL) },
    warn = function(x) { warns <<- c(warns, x); invisible(NULL) },
    # values that could not be read as numbers
    lose = function(col, n, values) {
      lost <<- bind_rows(lost, tibble(
        column = col, n = as.integer(n),
        examples = paste0("'", utils::head(values, 3), "'", collapse = ", ")))
      invisible(NULL)
    },
    notes = function() notes,
    warns = function() warns,
    losses = function() lost
  )
}


#' Read a site's raw export, honouring the `read` options in its specification.
#'
#' Shared by harmonise_site() and by the mapping assistant, so the mapper always
#' sees exactly the columns the harmoniser will.
read_site_file <- function(spec, site_dir = dirname(spec$file)) {
  rd <- spec$read %||% list()

  # `file` may be a name inside the site folder, or a path to anywhere on disk.
  path <- if (file.exists(spec$file)) spec$file else file.path(site_dir, spec$file)
  if (!file.exists(path)) {
    stop("Data file not found. Looked for '", spec$file, "' and '",
         file.path(site_dir, spec$file), "'.", call. = FALSE)
  }

  raw <- utils::read.csv(
    path,
    sep              = rd$sep %||% ",",
    fileEncoding     = rd$encoding %||% "",
    na.strings       = as.character(rd$na_strings %||% c("", "NA", "-99", "NaN")),
    skip             = rd$skip_rows %||% 0,
    check.names      = FALSE,
    stringsAsFactors = FALSE
  )

  # Some exports (Qualtrics) carry description rows beneath the header.
  if (!is.null(rd$drop_rows)) {
    raw <- raw[-as.integer(rd$drop_rows), , drop = FALSE]
  }
  raw
}

# Main entry point ------------------------------------------------------------

harmonise_site <- function(spec, site_dir = dirname(spec$file)) {

  log <- harmonisation_log()

  # --- read -----------------------------------------------------------------
  raw <- read_site_file(spec, site_dir)
  log$note(sprintf("read %d rows x %d columns from %s", nrow(raw), ncol(raw),
                   basename(spec$file)))
  if (!is.null((spec$read %||% list())$drop_rows)) {
    log$note(sprintf("dropped header row(s) %s",
                     paste(spec$read$drop_rows, collapse = ", ")))
  }

  # --- rename ---------------------------------------------------------------
  if (!is.null(spec$rename)) {
    lookup <- unlist(spec$rename)                 # old -> new
    hit    <- intersect(names(lookup), names(raw))
    if (length(hit)) {
      names(raw)[match(hit, names(raw))] <- lookup[hit]
      log$note(sprintf("renamed %d column(s)", length(hit)))
    }
    miss <- setdiff(names(lookup), hit)
    if (length(miss)) {
      log$warn(sprintf("rename: source column(s) not found: %s",
                       paste(miss, collapse = ", ")))
    }
  }

  # --- combine (e.g. par_assoc spread across several columns) ---------------
  if (!is.null(spec$combine)) {
    for (target in names(spec$combine)) {
      cols <- intersect(expand_items(spec$combine[[target]]), names(raw))
      if (length(cols)) {
        raw[[target]] <- apply(raw[cols], 1, function(r) {
          r <- r[!is.na(r) & nzchar(trimws(as.character(r)))]
          if (!length(r)) NA_character_ else paste(r, collapse = ", ")
        })
        log$note(sprintf("combined %s into '%s'", paste(cols, collapse = "+"), target))
      }
    }
  }

  # --- exclude --------------------------------------------------------------
  if (!is.null(spec$exclude_ids) && "participant_id" %in% names(raw)) {
    n0  <- nrow(raw)
    raw <- raw[!as.character(raw$participant_id) %in% as.character(spec$exclude_ids), ,
                drop = FALSE]
    log$note(sprintf("excluded %d participant(s) listed in exclude_ids", n0 - nrow(raw)))
  }

  # --- transform ------------------------------------------------------------
  for (step in (spec$transform %||% list())) {
    res <- .apply_op(raw, step, log)
    raw <- res$df; log <- res$log
  }

  # --- constants from meta --------------------------------------------------
  meta <- spec$meta
  for (k in names(meta)) raw[[k]] <- meta[[k]]
  if (is.null(meta$state))      raw$state      <- meta$country
  if (is.null(meta$RGPTS_only)) raw$RGPTS_only <- 0L

  # participant_id must be unique within site and prefixed so it cannot collide
  # with ids from any other site once pooled.
  if (!"participant_id" %in% names(raw)) {
    raw$participant_id <- seq_len(nrow(raw))
    log$warn("no participant_id column found; assigned sequential ids")
  }
  raw$participant_id <- paste0(spec$site_id, "_", raw$participant_id)

  # --- project onto the canonical schema ------------------------------------
  target  <- c(icpr_variables()$name, icpr_items())
  present <- intersect(target, names(raw))
  absent  <- setdiff(target, names(raw))

  out <- raw[, present, drop = FALSE]
  for (a in absent) out[[a]] <- NA
  out <- out[, target, drop = FALSE]

  if (length(absent)) {
    log$note(sprintf("%d canonical column(s) not supplied, filled with NA: %s",
                     length(absent), paste(absent, collapse = ", ")))
  }

  # numeric coercion for everything the codebook says is numeric
  num_cols <- c(icpr_items(),
                icpr_variables()$name[icpr_variables()$kind %in% c("numeric", "categorical")])
  num_cols <- intersect(num_cols, names(out))
  out[num_cols] <- lapply(num_cols, function(cl) .as_number(out[[cl]], cl, log))

  attr(out, "site_id")       <- spec$site_id
  attr(out, "log")           <- log$notes()
  attr(out, "warnings")      <- log$warns()
  attr(out, "coercion_loss") <- log$losses()
  out
}
