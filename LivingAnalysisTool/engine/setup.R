#!/usr/bin/env Rscript
# setup.R --------------------------------------------------------------
# Installs whatever the pipeline needs and is missing, then checks that Quarto
# can be found. Safe to run repeatedly; it only installs what is absent.
#
#     Rscript engine/setup.R
#
# For an exactly reproduced environment instead, use the lockfile:
#     install.packages("renv"); renv::restore(lockfile = "engine/renv.lock")

# Locate this folder, whatever it has been renamed to, by looking for
# engine/R/pipeline.R: upwards from this script, then upwards from the working
# directory, then one level down. Renaming the folder cannot break this.
# (A copy of icpr_root() in engine/R/pipeline.R; engine/tests.R keeps them equal.)
.find_root <- function(start = getwd(), script_dir = NULL) {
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

# The folder this script is in: from Rscript's --file= (which writes spaces in
# the path as "~+~"), or from source().
.script_dir <- function() {
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  f <- gsub("~+~", " ", f, fixed = TRUE)
  if (!length(f)) f <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  if (length(f) && nzchar(f[1])) dirname(normalizePath(f[1], mustWork = FALSE)) else NULL
}

root <- .find_root(script_dir = .script_dir())
# pipeline.R attaches no packages when sourced, so it is safe before installing.
source(file.path(root, "engine", "R", "pipeline.R"))

missing <- icpr_missing_packages()

if (length(missing)) {
  message("Installing ", length(missing), " missing package(s): ",
          paste(missing, collapse = ", "))
  utils::install.packages(missing, repos = "https://cloud.r-project.org")
  still <- icpr_missing_packages(missing)
  if (length(still)) {
    stop("Could not install: ", paste(still, collapse = ", "),
         "\nInstall these by hand before continuing.", call. = FALSE)
  }
} else {
  message("All ", length(ICPR_PACKAGES), " required packages are installed.")
}

# Quarto ----------------------------------------------------------------------
q <- try(find_quarto(), silent = TRUE)
if (inherits(q, "try-error")) {
  message("\nQuarto was not found.")
  message("  Install it from https://quarto.org/docs/get-started/,")
  message("  or open engine/reports/*.qmd in RStudio, which bundles its own copy.")
} else {
  message("\nQuarto: ", q)
}

# Baseline --------------------------------------------------------------------
if (!file.exists(file.path(root, "engine", "data", "pooled_baseline.csv"))) {
  message("\nBaseline missing: engine/data/pooled_baseline.csv is not present.")
} else {
  b <- load_baseline(root)
  message(sprintf("\nBaseline ready: %s participants, %d countries.",
                  format(nrow(b$data), big.mark = ","),
                  length(b$reference$countries)))
}

message("\nNext:  Rscript RUN_ME.R")
