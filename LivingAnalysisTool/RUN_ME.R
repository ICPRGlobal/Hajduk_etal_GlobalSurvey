#!/usr/bin/env Rscript
# =============================================================================
#  ICPR GLOBAL SURVEY - SITE ANALYSIS
#  Add your site's data below, then run this whole script.
#
#    In R or RStudio:  source("RUN_ME.R")
#    In a terminal:    Rscript RUN_ME.R
#
#  Run it from inside this folder, or from the folder that contains it. Either
#  works, and the folder can be renamed to anything.
#
#  First time? This script tells you if anything needs installing.
# =============================================================================

# =============================================================================
#  1. YOUR DATA
# -----------------------------------------------------------------------------
#  One row per participant, one column per variable, using the column names in
#  the REDCap codebook (engine/docs/REDCap_codebook.pdf, included here).
#
#  It does not need to be perfect. Running the script checks your data against
#  the codebook and tells you exactly what to change, in the syntax to paste
#  back into this section.
# =============================================================================

SITE <- list(

  site_id = "EXAMPLE_SITE",                     # PI_UNIVERSITY_SITE_COUNTRY
  file    = "engine/examples/EXAMPLE_SITE/data.csv",   # path to your CSV

  # Constants that apply to every row --------------------------------------
  meta = list(
    site            = "Examplecity",          # town or city          [required]
    country         = "NZL",                  # ISO-A3, capitals      [required]
    data_pop        = "General Population",   # General Population /
                                              # Undergraduate Students /
                                              # Patients              [required]
    university      = "Example University",
    state           = "NZL",                  # sub-national unit, or the country
    data_source     = "Prolific",             # Prolific / SONA / opportunity ...
    data_collection = 0,                      # 0 = online, 1 = in person
    start_date      = "01_02_2026",           # DD_MM_YYYY
    end_date        = "28_02_2026",
    RGPTS_only      = 0                       # 1 if only the R-GPTS was given
  ),

  # Only needed if your file is not plain comma-separated UTF-8 -------------
  read = list(
    sep = ","
    # encoding   = "UTF-8-BOM"     # BOM-prefixed export
    # skip_rows  = 0               # rows before the header
    # drop_rows  = c(1, 2)         # Qualtrics writes two description rows
    # na_strings = c("", "NA", "-99")
  ),

  # Your column name  ->  codebook column name -----------------------------
  #
  # You do not have to write this by hand. Leave it as `rename = list()` and the
  # script reads your file, works out which columns are which from the
  # questionnaire blocks it recognises, prints the mapping for you to paste back
  # here, and stops. It never analyses data using a mapping you have not seen.
  rename = list(
    RespondentID = "participant_id",
    RGPTS_1 = "ref1", RGPTS_2 = "ref2", RGPTS_3 = "ref3", RGPTS_4  = "ref4",
    RGPTS_5 = "ref5", RGPTS_6 = "ref6", RGPTS_7 = "ref7", RGPTS_8  = "ref8",
    RGPTS_9 = "per1", RGPTS_10 = "per2", RGPTS_11 = "per3", RGPTS_12 = "per4",
    RGPTS_13 = "per5", RGPTS_14 = "per6", RGPTS_15 = "per7", RGPTS_16 = "per8",
    RGPTS_17 = "per9", RGPTS_18 = "per10",
    Trust_1 = "trust1", Trust_2 = "trust2", Trust_3 = "trust3", Trust_4 = "trust4",
    Trust_5 = "trust5", Trust_6 = "trust6", Trust_7 = "trust7"
  ),

  # Numeric fixes, applied in order ----------------------------------------
  #
  #   Selectors: one item (per3), a range (ref1-8), or a whole scale (brs).
  #   Scales: trust ref per frlsns flsns brs bfne lon phq btq who sfq
  #
  #   op = "offset"   by = -1                shift a scale onto the codebook range
  #   op = "reverse"                         flip within the codebook range
  #   op = "recode"   map = list(`2` = 0)    replace specific values
  #   op = "rescale"  from = c(1, 11)        linearly map onto the codebook range
  #   op = "na_if"    values = c(-99)        set sentinel values to missing
  #
  # Leave this empty for your own data. The checks print exactly what belongs
  # here, in this syntax, ready to paste.
  #
  # The entries below are what the checks asked for on the bundled example data,
  # so that running this script unedited shows what a clean result looks like.
  # Delete them when you point `file` at your own export.
  transform = list(
    # "28 value(s) outside [0, 4]" - the platform exported the 0-4 scale on 1-5
    list(items = c("ref1-8", "per1-10"), op = "offset", by = -1),
    # "brs2 item-rest r = -0.49 ... should already have been flipped"
    list(items = c("brs2", "brs4", "brs6"), op = "reverse"),
    # "409 value(s) outside [0, 1]" - BTQ exported as 1 = Yes / 2 = No
    list(items = "btq1-10", op = "recode", map = list(`1` = 1, `2` = 0)),
    # "WHO-5 vs PHQ-4 r = +0.57, but this association is negative everywhere"
    list(items = "who1-5", op = "reverse"),
    # out-of-range values from a -99 missing code
    list(items = c("ladder", "sleephrs"), op = "na_if", values = -99)
  ),

  # Participants to drop, as they appear in YOUR id column ------------------
  # exclude_ids = c(17, 53, 210),

  notes = "Anything a reader should know: translation, recruitment, deviations."
)


# =============================================================================
#  2. WHICH VARIABLES TO ANALYSE
# -----------------------------------------------------------------------------
#  "all"          every variable the published analysis modelled. This is the
#                 default and reproduces the paper's specification.
#  c("PAR", ...)  a specific subset, by code.
#
#  The list is closed: it holds exactly the variables the paper modelled, and a
#  selection can narrow it but cannot extend it. The survey collects more than
#  this (generalised trust, the PHQ-4, hours of sleep); those are still
#  harmonised and checked, but they are not analysed, because adding a node
#  changes every other node's centrality and the results would no longer be
#  comparable with the published figures.
#
#  Codes:
#    PAR  R-GPTS total            LAD  Subjective social status
#    REF  R-GPTS A (reference)    SLP  Sleep quality
#    PER  R-GPTS B (persecutory)  RSP  Social network size
#    FNE  Fear of negative eval.  PYH  Physical health
#    TRM  Trauma exposure         MNH  Mental health
#    SFQ  Social dysfunction      SUB  Substance use
#    LON  Loneliness              MIN  Minority status
#    WHO  Wellbeing               AGE  Age      EDU  Education
#    RES  Resilience              SEX  Sex      URB  Urbanicity
#                                 POP  Sample type
#
#  PAR, REF, PER and the network covariates AGE, EDU, SEX and POP are always
#  kept: every analysis here is defined in terms of them.
# =============================================================================

VARIABLES <- "all"

# =============================================================================
#  3. WHAT TO PRODUCE
# =============================================================================

CHECK_ONLY       <- FALSE   # TRUE = print the data checks and stop
REPORT_SCORES    <- TRUE    # distributions and demographic regressions
REPORT_NETWORK   <- TRUE    # network centrality and subscale associations

NETWORK_METHOD   <- "ggmModSelect"  # as in the paper. "EBICglasso" is faster
                                    # and more stable in small samples.

# Network Comparison Test: does this site's network differ from the others?
NETWORK_COMPARISON  <- TRUE     # adds about half a minute to the network report
NCT_ITERATIONS      <- 1000     # permutations; fewer gives a coarser p-value
NCT_MATCH_ESTIMATOR <- FALSE    # TRUE re-estimates each permutation with
                                # ggmModSelect, matching the plotted networks.
                                # Far more exact, and roughly forty times
                                # slower (about twenty minutes).
IMPUTE           <- TRUE    # impute missing values, as the published sites were
OUTPUT_DIR       <- "REPORTS"     # relative to this folder, or a full path

# =============================================================================
#  Nothing below here needs editing.
# =============================================================================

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

.root <- .find_root(script_dir = .script_dir())

# pipeline.R attaches nothing when sourced, so the packages can be checked
# before anything needs them: a first run on a fresh machine gets one clear
# instruction instead of a library() error.
source(file.path(.root, "engine", "R", "pipeline.R"))
.absent <- icpr_missing_packages()
if (length(.absent)) {
  message("\nThis script needs ", length(.absent), " package(s) that are not installed:")
  message("  ", paste(.absent, collapse = ", "))
  message("\nRun this once, then try again:")
  message("  Rscript ", shQuote(file.path(.root, "engine", "setup.R")), "\n")
  quit(save = "no", status = 1)
}
icpr_source(.root)

suppressMessages({ library(dplyr); library(purrr) })

message("\n", strrep("=", 72))
message("ICPR living analysis: ", SITE$site_id)
message(strrep("=", 72))

# Paths in SITE and OUTPUT_DIR may be relative to this folder or absolute, so
# that the script behaves the same wherever it is run from.
.resolve <- function(p) {
  p <- path.expand(p)
  absolute <- grepl("^(/|[A-Za-z]:[/\\\\]|\\\\\\\\)", p)
  if (file.exists(p) || absolute) p else file.path(.root, p)
}
SITE$file  <- .resolve(SITE$file)
OUTPUT_DIR <- .resolve(OUTPUT_DIR)

spec <- as_site_spec(SITE, source = "RUN_ME.R")

# --- Propose a column mapping, if none was given -----------------------------
if (!length(spec$rename)) {
  message("\n[1/2] No `rename` given, so reading your file and proposing one")
  raw <- read_site_file(spec)
  message("      ", nrow(raw), " rows x ", ncol(raw), " columns from ",
          basename(spec$file), "\n")
  print_mapping(suggest_mapping(raw))
  message("[2/2] Stopping here, because a mapping nobody has checked is worse")
  message("      than no mapping. Paste the block above into `rename` in")
  message("      section 1, resolve anything flagged, then run this again.")
  message(strrep("=", 72), "\n")
  quit(save = "no", status = 0)
}

# --- Step 1: harmonise -------------------------------------------------------
message("\n[1/4] Reading and harmonising your data")
harmonised <- harmonise_site(spec)
for (l in attr(harmonised, "log"))      message("      ", l)
for (w in attr(harmonised, "warnings")) message("      WARNING: ", w)

# --- Step 2: check -----------------------------------------------------------
message("\n[2/4] Checking the data")
baseline <- load_baseline(.root)
issues <- bind_rows(validate_site(harmonised),
                    diagnose_site(harmonised, baseline = baseline$reference))
print_issues(issues)

.fix_block <- fixes_as_r_block(issues)
if (length(.fix_block)) {
  message("\n      Paste these into section 1, replacing `transform`:")
  for (l in .fix_block) message("        ", l)
}

if (isTRUE(CHECK_ONLY)) {
  message("\nCHECK_ONLY is TRUE; stopping here.")
  if (any(issues$severity == "error")) quit(save = "no", status = 1)
  quit(save = "no", status = 0)
}

if (any(issues$severity == "error")) {
  message("\n", strrep("-", 72))
  message("There are errors above. The reports will still be produced, but the")
  message("results cannot be trusted until they are resolved. Copy the suggested")
  message("fixes into the `transform` list in section 1 and run this again.")
  message(strrep("-", 72))
}

# --- Step 3: derive and pool -------------------------------------------------
message("\n[3/4] Deriving analysis variables and pooling with the baseline")
site     <- process_site(spec, harmonised = harmonised,
                         reference = baseline$reference$z_reference,
                         impute = IMPUTE, verbose = TRUE)
sites    <- setNames(list(site), spec$site_id)
pooled   <- pool_sites(baseline, sites)

selection <- select_variables(VARIABLES, pooled)
message("      variables in play (", nrow(selection), "): ",
        paste(selection$code, collapse = " "))

focal_country <- unique(stats::na.omit(site$data$country))[1]
if (focal_country %in% baseline$reference$countries) {
  message("      note: ", focal_country, " is already in the baseline. The reports ",
          "still treat your site\n            as its own group, so it is compared ",
          "with the existing ", focal_country, " data, not merged into it.")
}

# --- Step 4: reports ---------------------------------------------------------
message("\n[4/4] Rendering reports")
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)
out_dir <- normalizePath(OUTPUT_DIR)

# The reports read this rather than repeating the work above, so both see
# exactly the same harmonised data, the same pooling and the same selection.
# It holds participant-level data, so it lives in a temporary file that is
# deleted after rendering, never inside this folder, which is meant to be
# copied and passed on.
tables_dir   <- file.path(out_dir, "tables")
dir.create(tables_dir, showWarnings = FALSE, recursive = TRUE)
session_path <- tempfile(paste0("icpr_session_", spec$site_id, "_"), fileext = ".rds")
saveRDS(list(
  spec           = spec,
  site           = site,
  baseline       = baseline,
  pooled         = pooled,
  selection      = selection,
  issues         = issues,
  focal_country  = focal_country,
  network_method = NETWORK_METHOD,
  tables_dir     = tables_dir,
  run_nct        = NETWORK_COMPARISON,
  nct_iterations = NCT_ITERATIONS,
  nct_match_estimator = NCT_MATCH_ESTIMATOR,
  # collapsed to a single string: VARIABLES may be a vector, and the reports
  # print it as one value
  variables_arg  = paste(VARIABLES, collapse = ", "),
  built_at       = Sys.time()
), session_path)

common <- list(session = session_path)

tryCatch({
  if (isTRUE(REPORT_SCORES)) {
    render_report(engine_path("reports", "report_scores.qmd", root = .root),
                  file.path(out_dir, paste0("report_scores_", spec$site_id, ".html")),
                  params = common)
  }
  if (isTRUE(REPORT_NETWORK)) {
    render_report(engine_path("reports", "report_network.qmd", root = .root),
                  file.path(out_dir, paste0("report_network_", spec$site_id, ".html")),
                  params = common)
  }
}, finally = unlink(session_path))

message("\nDone. Reports are in ", out_dir)
message(strrep("=", 72), "\n")
