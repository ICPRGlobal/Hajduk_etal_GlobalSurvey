# make_lockfile.R ------------------------------------------------------
# Writes renv.lock describing the package versions this pipeline was
# last verified against, so a contributor can reproduce the environment with:
#
#     install.packages("renv")
#     renv::restore(lockfile = "renv.lock")
#
# The lockfile is generated from the currently installed library rather than by
# renv itself, so running this does not install renv or alter your own library.
# Package hashes are therefore omitted: renv::restore() still works, it just
# cannot serve packages from its global cache and will fetch them instead.
#
#     Rscript make_lockfile.R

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
# pipeline.R attaches no packages when sourced; it holds the one package list.
source(file.path(root, "engine", "R", "pipeline.R"))
DIRECT <- ICPR_PACKAGES

installed <- rownames(utils::installed.packages())
missing   <- setdiff(DIRECT, installed)
if (length(missing)) {
  stop("Not installed, so cannot be pinned: ", paste(missing, collapse = ", "),
       "\nInstall them first:  install.packages(c(",
       paste0('"', missing, '"', collapse = ", "), "))", call. = FALSE)
}

deps <- tools::package_dependencies(DIRECT, recursive = TRUE,
                                    db = utils::installed.packages())
all_pkgs <- sort(unique(c(DIRECT, unlist(deps, use.names = FALSE))))

# Base packages ship with every R and are not recorded. Recommended packages
# (Matrix, MASS, lattice, ...) also ship with R but are versioned separately,
# so they are pinned like any other dependency.
base_pkgs <- rownames(utils::installed.packages(priority = "base"))
all_pkgs  <- setdiff(all_pkgs, base_pkgs)
all_pkgs  <- intersect(all_pkgs, installed)

records <- lapply(all_pkgs, function(p) {
  desc <- utils::packageDescription(p)
  repo <- desc$Repository
  list(
    Package    = p,
    Version    = as.character(utils::packageVersion(p)),
    Source     = if (!is.null(repo) && nzchar(repo)) "Repository" else "unknown",
    Repository = if (!is.null(repo) && nzchar(repo)) repo else NULL
  )
})
names(records) <- all_pkgs
records <- lapply(records, function(r) r[!vapply(r, is.null, logical(1))])

lock <- list(
  R = list(
    Version    = paste(R.version$major, R.version$minor, sep = "."),
    Repositories = list(list(Name = "CRAN", URL = "https://cloud.r-project.org"))
  ),
  Packages = records
)

out <- file.path(root, "engine", "renv.lock")

if (!requireNamespace("jsonlite", quietly = TRUE)) {
  stop("Package 'jsonlite' is required to write the lockfile.", call. = FALSE)
}
jsonlite::write_json(lock, out, auto_unbox = TRUE, pretty = TRUE)

message(sprintf("Wrote %s: %d package(s), R %s.%s",
                out, length(records), R.version$major, R.version$minor))
message("Direct dependencies pinned: ", length(DIRECT))
