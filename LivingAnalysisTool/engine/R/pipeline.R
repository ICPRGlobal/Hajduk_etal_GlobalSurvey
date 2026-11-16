# R/pipeline.R ---------------------------------------------------------
# Loading, pooling and orchestration.
#
# Sourcing this file attaches no packages, so RUN_ME.R and setup.R can source
# it to read ICPR_PACKAGES before anything is installed. icpr_source() attaches
# what the pipeline needs.

# Every package the pipeline, its reports and make_lockfile.R use: the single
# list RUN_ME.R checks, setup.R installs and make_lockfile.R pins.
ICPR_PACKAGES <- c(
  # data handling and reporting
  "dplyr", "tidyr", "tibble", "purrr", "stringr", "forcats",
  "knitr", "rmarkdown", "jsonlite",
  # figures
  "ggplot2", "ggridges", "patchwork",
  # models
  "psych", "lme4", "lmerTest", "performance", "broom", "mice",
  # networks
  "bootnet", "qgraph", "NetworkComparisonTest"
)

icpr_missing_packages <- function(pkgs = ICPR_PACKAGES) {
  pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# Everything except RUN_ME.R, README.md and REPORTS/ lives in this subfolder.
ICPR_ENGINE <- "engine"

#' This folder's root, found by looking for the engine rather than by name, so
#' that renaming the folder cannot break it.
#'
#' Searched in order of certainty: upwards from the running script's own folder
#' (when known), upwards from `start`, then one level down from `start`. The
#' downward search refuses to guess between several copies.
#'
#' RUN_ME.R, setup.R, make_lockfile.R and tests.R need this before they can
#' source this file, so each carries a copy named `.find_root`; tests.R checks
#' that every copy is identical to this one.
icpr_root <- function(start = getwd(), script_dir = NULL) {
  marker <- file.path("engine", "R", "pipeline.R")
  up <- function(d) {
    d <- normalizePath(d, mustWork = FALSE)
    for (i in 1:8) {
      if (file.exists(file.path(d, marker))) return(d)
      if (identical(dirname(d), d)) break
      d <- dirname(d)
    }
    NULL
  }
  for (d in c(script_dir, start)) {
    r <- up(d)
    if (!is.null(r)) return(r)
  }
  subs <- list.dirs(normalizePath(start, mustWork = FALSE), recursive = FALSE)
  hit  <- subs[file.exists(file.path(subs, marker))]
  if (length(hit) > 1L) {
    stop("More than one copy of this folder under ", start, ": ",
         paste(basename(hit), collapse = ", "),
         ".\nRun the script by its full path, or from inside the copy you mean.",
         call. = FALSE)
  }
  if (length(hit)) return(hit)
  stop("Could not find engine/R/pipeline.R starting from ", start,
       ".\nRun the script from inside this folder, or from the folder containing it.",
       call. = FALSE)
}

#' A path inside the engine folder, where everything except RUN_ME.R lives.
engine_path <- function(..., root = icpr_root()) file.path(root, ICPR_ENGINE, ...)

icpr_source <- function(root = icpr_root()) {
  suppressMessages({
    library(dplyr)
    library(tibble)
    library(purrr)
  })
  for (f in c("codebook", "variables", "mapping", "harmonise", "validate",
              "derive", "plots", "analysis", "network", "compare")) {
    source(file.path(root, ICPR_ENGINE, "R", paste0(f, ".R")))
  }
  invisible(TRUE)
}

# Baseline --------------------------------------------------------------------

load_baseline <- function(root = icpr_root()) {
  csv <- file.path(root, ICPR_ENGINE, "data", "pooled_baseline.csv")
  rds <- file.path(root, ICPR_ENGINE, "data", "baseline_reference.rds")
  if (!file.exists(csv)) {
    stop("The baseline files in engine/data/ are missing. Restore them from an original copy of this folder.",
         call. = FALSE)
  }
  list(
    data      = utils::read.csv(csv, stringsAsFactors = FALSE),
    reference = if (file.exists(rds)) readRDS(rds) else NULL
  )
}

# Schema alignment ------------------------------------------------------------
# Baseline and freshly harmonised sites can disagree on a column's storage type:
# `edu` and `sleephrs` are free text in several published exports but come back
# numeric from a clean site, and binding those directly fails. Reconcile by
# promoting to whichever type loses nothing - character if any frame stores the
# column as text, numeric otherwise.

align_schema <- function(dfs) {
  common <- Reduce(intersect, lapply(dfs, names))
  dfs <- lapply(dfs, function(d) d[common])

  for (cl in common) {
    types <- vapply(dfs, function(d) class(d[[cl]])[1], character(1))
    if (length(unique(types)) == 1L) next
    if (any(types %in% c("character", "factor"))) {
      dfs <- lapply(dfs, function(d) { d[[cl]] <- as.character(d[[cl]]); d })
    } else {
      dfs <- lapply(dfs, function(d) { d[[cl]] <- suppressWarnings(as.numeric(d[[cl]])); d })
    }
  }
  dfs
}

#' Stack any number of data frames onto one schema.
bind_aligned <- function(...) {
  dfs <- list(...)
  if (length(dfs) == 1L && is.list(dfs[[1]]) && !is.data.frame(dfs[[1]])) dfs <- dfs[[1]]
  dplyr::bind_rows(align_schema(dfs))
}

# Pooling ---------------------------------------------------------------------

#' Stack the baseline and any contributed sites, with every standardised
#' variable on the frozen baseline metric.
#'
#' Z-scores are computed against the stored baseline reference (the means and
#' SDs of the published pooled sample), not re-standardised across the pool.
#' Baseline rows therefore keep their published values, a contributed site's
#' rows keep the values process_site() derived for them, and adding a site
#' moves nobody else's scores. Only if no stored reference exists is one built,
#' from the baseline rows alone.
pool_sites <- function(baseline, sites) {

  new <- map(sites, function(s) s$data %>% mutate(source = s$site_id))
  pooled <- if (!length(new)) baseline$data else bind_aligned(c(list(baseline$data), new))

  add_totals <- function(d) d %>% mutate(par_total    = refSum + perSum,
                                         r_ship_total = friendSum + familySum)
  pooled <- add_totals(pooled)

  reference <- baseline$reference$z_reference %||% build_z_reference(add_totals(baseline$data))

  z_targets <- icpr_z_targets()
  for (zname in names(z_targets)) {
    src <- z_targets[[zname]]
    if (src %in% names(pooled)) pooled[[zname]] <- .z(pooled[[src]], src, reference)
  }

  attr(pooled, "z_reference") <- reference
  attr(pooled, "new_sites")   <- names(sites)
  attr(pooled, "new_countries") <- unique(unlist(map(sites, ~ unique(.x$data$country))))
  pooled
}

# Report rendering ------------------------------------------------------------

find_quarto <- function() {
  q <- Sys.which("quarto")
  if (nzchar(q)) return(unname(q))
  candidates <- c(
    "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/quarto",
    "/usr/local/bin/quarto", "/opt/homebrew/bin/quarto",
    path.expand("~/.local/bin/quarto")
  )
  hit <- candidates[file.exists(candidates)]
  if (length(hit)) return(hit[1])
  stop("Quarto CLI not found. Install it from https://quarto.org/docs/get-started/ ",
       "or render the .qmd from RStudio, which bundles its own copy.", call. = FALSE)
}

render_report <- function(qmd, output, params = list(), root = icpr_root()) {
  quarto <- find_quarto()
  qmd    <- normalizePath(qmd)

  # Render to Quarto's own default filename and move the result afterwards.
  # Passing --output alongside embed-resources makes Quarto look for a supporting
  # files directory named after the *output*, which it never created.
  # Paths can contain spaces, and system2() does not quote its arguments, so
  # quote them explicitly.
  args <- c("render", shQuote(qmd), "--to", "html")
  for (nm in names(params)) {
    args <- c(args, "-P", shQuote(paste0(nm, ":", params[[nm]])))
  }

  message("Rendering ", basename(qmd), " ...")
  # Quarto starts R in whatever locale it inherits. In a C locale, cat() writes
  # non-ASCII characters as "<U+00B1>" escapes into the markdown it generates,
  # so force UTF-8 for the render.
  status <- system2(quarto, args, stdout = "", stderr = "",
                    env = c(paste0("LANG=", Sys.getenv("LANG", "en_US.UTF-8")),
                            "LC_ALL=en_US.UTF-8"))
  if (status != 0) stop("Quarto render failed (exit ", status, ").", call. = FALSE)

  produced <- file.path(dirname(qmd), sub("\\.qmd$", ".html", basename(qmd)))
  if (!file.exists(produced)) {
    stop("Quarto reported success but produced no HTML at ", produced, call. = FALSE)
  }
  dir.create(dirname(output), showWarnings = FALSE, recursive = TRUE)
  if (!file.copy(produced, output, overwrite = TRUE)) {
    stop("Could not move the rendered report to ", output, call. = FALSE)
  }
  unlink(produced)
  # embed-resources leaves no supporting directory, but clean up if one appears.
  unlink(file.path(dirname(qmd), sub("\\.qmd$", "_files", basename(qmd))), recursive = TRUE)
  invisible(output)
}

# Grouping for site-vs-sites comparison ---------------------------------------

#' Add the grouping column the comparison reports use.
#'
#' Existing data are grouped by country, as the published analysis is. The
#' contributed site becomes its own group, so that a second site in a country
#' already in the baseline is still compared against that country rather than
#' silently merged into it.
add_comparison_group <- function(pooled, site_id, by = "country") {
  src <- if ("source" %in% names(pooled)) pooled$source else rep(NA_character_, nrow(pooled))
  pooled$.group <- ifelse(!is.na(src) & src == site_id, site_id, pooled[[by]])
  pooled
}
