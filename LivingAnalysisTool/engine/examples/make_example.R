# Generates a deliberately messy example export so contributors (and the test
# suite) have something realistic to run the pipeline against.
#
# The participants are SIMULATED, not resampled. An earlier version drew 420
# rows from the pooled baseline, which put the same people in both "this site"
# and "all other sites" and so compared the example largely with itself. Here
# every variable is drawn from a Gaussian copula fitted to the baseline's
# full-battery participants: the rank correlations between variables are the
# baseline's, and each variable's marginal distribution is the baseline's
# empirical distribution restricted to its codebook range. The result looks like
# survey data (integer item responses, realistic demographics, the usual
# correlations between scales) but no row is a real participant.
suppressMessages({library(dplyr)})
set.seed(42)
.script_dir <- function() {
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  f <- gsub("~+~", " ", f, fixed = TRUE)
  if (!length(f)) f <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  if (length(f) && nzchar(f[1])) dirname(normalizePath(f[1], mustWork = FALSE)) else NULL
}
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
ROOT <- .find_root(script_dir = .script_dir())
source(file.path(ROOT, "engine", "R", "pipeline.R"))
icpr_source(ROOT)

N <- 420
b <- read.csv(file.path(ROOT, "engine", "data", "pooled_baseline.csv"), stringsAsFactors = FALSE)
src <- b %>% filter(RGPTS_only == 0)

# --- variables to simulate, with the range each must stay inside ------------
# Items are on the baseline's own coding (BRS 0-4, trust/LSNS under their
# bind-step names); the export quirks below are applied afterwards.
fams  <- icpr_item_table()
ren   <- setNames(names(icpr_bind_renames), unname(icpr_bind_renames))  # codebook -> baseline
fams$col <- ifelse(fams$name %in% names(ren), ren[fams$name], fams$name)
fams$lo[fams$family == "brs"] <- 0; fams$hi[fams$family == "brs"] <- 4

demo <- tibble::tribble(
  ~out,             ~col,             ~lo, ~hi,
  "age",            "age_num",         18,  90,
  "sex",            "sex",              1,   2,
  "gender",         "gender",           1,   3,
  "minority",       "minority",         0,   1,
  "urban",          "urban",            1,   5,
  "relig",          "relig",            1,   4,
  "edu",            "edu_num",          0,  30,
  "ladder",         "ladder",           0,  10,
  "parstat",        "parstat",          1,   5,
  "household",      "household",        1,   6,
  "physhealth",     "physhealth",       1,   5,
  "menthealth",     "menthealth",       1,   5,
  "mhproblems",     "mhproblems",       0,   1,
  "substuse_alc",   "substuse_alc",     0, 200,
  "substuse_drugs", "substuse_drugs",   1,   6,
  "sleepqual",      "sleepqual",        1,   5,
  "sleephrs",       "sleephrs_num",     0,  20
)

spec <- bind_rows(
  tibble(out = fams$name, col = fams$col, lo = fams$lo, hi = fams$hi),
  demo
)
spec <- spec %>% filter(col %in% names(src))

X <- as.data.frame(lapply(spec$col, function(cl) suppressWarnings(as.numeric(src[[cl]]))))
names(X) <- spec$out
for (j in seq_len(ncol(X))) {
  x <- X[[j]]; x[!is.na(x) & (x < spec$lo[j] | x > spec$hi[j])] <- NA; X[[j]] <- x
}

# --- Gaussian copula --------------------------------------------------------
# Latent correlations: polychoric/tetrachoric for the ordinal and binary
# variables (a plain correlation of coarse items understates the latent one,
# and simulating from it would give, say, a BTQ with alpha well below the
# baseline's), Pearson for the near-continuous ones. Estimated on a subsample
# for speed, then moved to the nearest positive-definite matrix.
lv   <- vapply(X, function(x) dplyr::n_distinct(stats::na.omit(x)), integer(1))
sub  <- X[sample(nrow(X), min(nrow(X), 4000)), ]
ord  <- names(X)[lv <= 8 & lv > 2]
bin  <- names(X)[lv == 2]
cont <- names(X)[lv > 8]
R <- suppressWarnings(suppressMessages(psych::mixedCor(
  sub, c = cont, p = ord, d = bin, global = FALSE, correct = 0)))$rho
R <- R[names(X), names(X)]
R[is.na(R)] <- 0; diag(R) <- 1
R  <- as.matrix(Matrix::nearPD(R, corr = TRUE)$mat)
U  <- stats::pnorm(MASS::mvrnorm(N, mu = rep(0, ncol(R)), Sigma = R))

d <- as.data.frame(lapply(seq_len(ncol(X)), function(j) {
  obs <- X[[j]][!is.na(X[[j]])]
  stats::quantile(obs, U[, j], type = 1, names = FALSE)
}))
names(d) <- spec$out

# rename baseline-named trust / LSNS back to codebook names, as a site exports
d <- d[, c(setdiff(names(d), fams$name[fams$family %in% c("trust", "frlsns", "flsns")]),
           fams$name[fams$family %in% c("trust", "frlsns", "flsns")])]
# BRS on the codebook's 1-5
d[paste0("brs", 1:6)] <- d[paste0("brs", 1:6)] + 1

# --- now introduce the export quirks this pipeline is built to catch ---------
# 1. survey platform exported the R-GPTS on 1-5 rather than 0-4
d[c(paste0("ref",1:8), paste0("per",1:10))] <-
  d[c(paste0("ref",1:8), paste0("per",1:10))] + 1
# 2. reverse-worded BRS items left un-flipped
d[c("brs2","brs4","brs6")] <- 6 - d[c("brs2","brs4","brs6")]
# 3. BTQ exported as 1 = Yes / 2 = No
d[paste0("btq",1:10)] <- ifelse(d[paste0("btq",1:10)] == 1, 1, 2)
# 4. WHO-5 recorded distress-up instead of wellbeing-up
d[paste0("who",1:5)] <- 5 - d[paste0("who",1:5)]
# 5. platform column names
names(d)[match(paste0("ref",1:8),  names(d))] <- paste0("RGPTS_", 1:8)
names(d)[match(paste0("per",1:10), names(d))] <- paste0("RGPTS_", 9:18)
names(d)[match(paste0("trust",1:7),names(d))] <- paste0("Trust_", 1:7)
d$RespondentID <- sprintf("R_%05d", seq_len(nrow(d)))
# 6. sentinel missing codes
for (cl in c("ladder","sleephrs")) d[[cl]][sample(nrow(d), 12)] <- -99

d <- d[, c("RespondentID", setdiff(names(d), "RespondentID"))]
write.csv(d, file.path(ROOT, "engine", "examples", "EXAMPLE_SITE", "data.csv"), row.names = FALSE)
cat("wrote", nrow(d), "rows x", ncol(d), "cols\n")
