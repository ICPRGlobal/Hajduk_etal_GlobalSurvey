#!/usr/bin/env Rscript
# tests.R --------------------------------------------------------------
# Regression tests for this pipeline. No test framework needed:
#
#     Rscript tests.R
#
# Exits non-zero if anything fails.

suppressMessages({ library(dplyr); library(purrr); library(tibble) })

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
source(file.path(root, "engine", "R", "pipeline.R"))
icpr_source(root)

# Optional tools: checks that need them are skipped, not failed, without them.
HAVE_NCT    <- requireNamespace("NetworkComparisonTest", quietly = TRUE)
HAVE_ALL    <- !length(icpr_missing_packages())
skip <- function(label, why) cat(sprintf("  skip %s (%s)\n", label, why))

# A data file for a test, written to a temporary folder.
write_tmp_csv <- function(d) {
  f <- tempfile(fileext = ".csv"); utils::write.csv(d, f, row.names = FALSE); f
}

# The hand-written mapping the worked example ships with, for comparison.
base_spec_for_mapping <- function(ex) as_site_spec(list(
  site_id = "ROUNDTRIP", file = file.path(ex, "data.csv"),
  meta = list(site = "Examplecity", country = "NZL",
              data_pop = "General Population"),
  rename = c(list(RespondentID = "participant_id"),
             setNames(as.list(c(paste0("ref", 1:8), paste0("per", 1:10))),
                      paste0("RGPTS_", 1:18)),
             setNames(as.list(paste0("trust", 1:7)), paste0("Trust_", 1:7))),
  transform = list(
    list(items = c("ref1-8", "per1-10"), op = "offset", by = -1),
    list(items = c("brs2", "brs4", "brs6"), op = "reverse"),
    list(items = "btq1-10", op = "recode", map = list(`1` = 1, `2` = 0)),
    list(items = "who1-5", op = "reverse"),
    list(items = c("ladder", "sleephrs"), op = "na_if", values = -99))
))

PASS <- 0L; FAIL <- 0L
ok <- function(label, condition, detail = "") {
  if (isTRUE(condition)) {
    PASS <<- PASS + 1L; cat(sprintf("  ok   %s\n", label))
  } else {
    FAIL <<- FAIL + 1L
    cat(sprintf("  FAIL %s%s\n", label, if (nzchar(detail)) paste0("  -- ", detail) else ""))
  }
}
section <- function(x) cat(sprintf("\n%s\n", x))

# -- codebook -----------------------------------------------------------------
section("codebook")
ok("every family's items are unique",
   !anyDuplicated(icpr_items()))
ok("item table covers every family",
   nrow(icpr_item_table()) == length(icpr_items()))
ok("reverse-keyed items belong to their family",
   all(unlist(imap(icpr_reverse_keyed, function(items, fam) {
     items %in% icpr_families()$items[[match(fam, icpr_families()$family)]]
   }))))
ok("required columns are all known variables or items",
   all(icpr_required_columns() %in% c(icpr_variables()$name, icpr_items())))

# -- item selectors -----------------------------------------------------------
section("expand_items")
ok("range expands", identical(expand_items("ref1-8"), paste0("ref", 1:8)))
ok("family expands", identical(expand_items("brs"), paste0("brs", 1:6)))
ok("bare name passes through", identical(expand_items("per3"), "per3"))
ok("mixed selectors combine",
   identical(expand_items(c("lon", "ref1-2")), c(paste0("lon", 1:3), "ref1", "ref2")))
ok("reversed range is rejected",
   inherits(try(expand_items("ref8-1"), silent = TRUE), "try-error"))

# -- transformation ops -------------------------------------------------------
section("harmonisation ops")
demo <- data.frame(ref1 = c(1, 3, 5), brs2 = c(1, 3, 5), btq1 = c(1, 2, 1),
                   ladder = c(5, -99, 8))
lg <- harmonisation_log()
ok("offset shifts",
   identical(.apply_op(demo, list(op = "offset", items = "ref1", by = -1), lg)$df$ref1,
             c(0, 2, 4)))
ok("reverse uses codebook bounds",
   identical(.apply_op(demo, list(op = "reverse", items = "brs2"), lg)$df$brs2,
             c(5, 3, 1)))
ok("recode maps values",
   identical(.apply_op(demo, list(op = "recode", items = "btq1",
                                  map = list(`2` = 0)), lg)$df$btq1, c(1, 0, 1)))
ok("na_if blanks sentinels",
   identical(.apply_op(demo, list(op = "na_if", items = "ladder",
                                  values = -99), lg)$df$ladder, c(5, NA, 8)))
ok("unknown op errors",
   inherits(try(.apply_op(demo, list(op = "nope", items = "ref1"), lg), silent = TRUE),
            "try-error"))
ok("reverse on a non-codebook column without bounds errors",
   inherits(try(.apply_op(data.frame(zzz = 1:3), list(op = "reverse", items = "zzz"), lg),
                silent = TRUE), "try-error"))
ok("rescale without `from` is refused rather than guessed from the data",
   { r <- try(.apply_op(data.frame(who1 = c(1, 5, 9, 11)),
                        list(op = "rescale", items = "who1"), lg), silent = TRUE)
     inherits(r, "try-error") && grepl("from", r) })
ok("rescale maps every item through the same declared range",
   { r <- .apply_op(data.frame(who1 = c(1, 11), who2 = c(3, 9)),
                    list(op = "rescale", items = "who1-2", from = c(1, 11)), lg)$df
     isTRUE(all.equal(r$who1, c(0, 5))) && isTRUE(all.equal(r$who2, c(1, 4))) })
ok("recode maps text labels before anything is coerced",
   { r <- .apply_op(data.frame(minority = c("Yes", "No", "Yes", NA)),
                    list(op = "recode", items = "minority",
                         map = list(Yes = 1, No = 0)), harmonisation_log())$df
     identical(r$minority, c(1, 0, 1, NA)) })
ok("values that cannot be read as numbers are recorded, not silently dropped",
   { lg2 <- harmonisation_log()
     .apply_op(data.frame(ladder = c("5", "seven", "8")),
               list(op = "na_if", items = "ladder", values = -99), lg2)
     identical(lg2$losses()$column, "ladder") && lg2$losses()$n == 1L })
ok("free-text numbers are parsed, not coerced",
   identical(parse_text_number(c("37 years", "7,5", "-99", "n/a"), "age"),
             c(37, 7.5, -99, NA)) &&
   identical(parse_text_number(c("16,5", "12 + 3"), "edu"), c(16.5, 15)))

# -- validation ---------------------------------------------------------------
section("validation")
set.seed(1)
good <- as.data.frame(setNames(
  lapply(icpr_item_table()$name, function(i) {
    b <- icpr_item_table()[icpr_item_table()$name == i, ]
    sample(b$lo:b$hi, 200, replace = TRUE)
  }), icpr_item_table()$name))

shifted <- good; shifted[paste0("ref", 1:8)] <- shifted[paste0("ref", 1:8)] + 1
v <- validate_site(shifted)
ok("out-of-range scale is caught", any(v$check == "out of range"))
ok("...and reported once for the family, not eight times",
   sum(v$check == "out of range" & grepl("^ref", v$variable)) == 1,
   sprintf("got %d rows", sum(v$check == "out of range" & grepl("^ref", v$variable))))
ok("...with an offset fix",
   any(grepl("op: offset", v$fix[v$check == "out of range"], fixed = TRUE)))

# The realistic case: Part B exported 1-5 but rarely endorsed, so only one of
# its items ever reaches the out-of-range top option.
partial <- good
partial[paste0("ref", 1:8)]  <- sample(1:5, 200 * 8, replace = TRUE)
partial[paste0("per", 1:10)] <- sample(1:4, 200 * 10, replace = TRUE)
partial$per1[1:5] <- 5
vp <- validate_site(partial)
per_fix <- vp$fix[vp$check == "out of range" & grepl("^per", vp$variable)]
ok("a shifted scale is fixed as a whole, even where few items reach the top",
   length(per_fix) == 1 && grepl("op: offset", per_fix) &&
   all(vapply(paste0("per", 1:10), function(i) grepl(paste0("\\b", i, "\\b"), per_fix), logical(1))),
   paste(per_fix, collapse = " | "))

# ...and when no Part B item reaches the top at all, the shift found in Part A
# carries over, because no participant used Part B's lowest option either.
partial2 <- partial; partial2$per1 <- pmin(partial2$per1, 4)
vp2 <- validate_site(partial2)
per_fix2 <- vp2$fix[vp2$check == "out of range" & grepl("^per", vp2$variable)]
ok("...and a Part B with nothing out of range still follows Part A's shift",
   length(per_fix2) == 1 && grepl("by: -1", per_fix2, fixed = TRUE))
ok("...but a correctly coded Part B is left alone",
   { ok_b <- partial; ok_b[paste0("per", 1:10)] <- good[paste0("per", 1:10)]
     !any(grepl("^per", validate_site(ok_b)$variable)) })

binary <- good; binary[paste0("btq", 1:10)] <- binary[paste0("btq", 1:10)] + 1
vb <- validate_site(binary)
ok("a shifted binary item gets a recode, never an offset",
   any(grepl("op: recode", vb$fix, fixed = TRUE)) &&
   !any(grepl("op: offset", vb$fix[grepl("btq", vb$variable)], fixed = TRUE)))
ok("a binary item on three codes gets no recode, since none would be safe",
   { b3 <- good; b3$btq1 <- rep(0:2, length.out = 200)
     v <- validate_site(b3); f <- v$fix[grepl("btq", v$variable)]
     length(f) == 1 && !grepl("map:", f, fixed = TRUE) && is.na(fix_as_r(f)) })

flat <- good; flat$ref1 <- 2
ok("a constant item is caught", any(validate_site(flat)$check == "no variance" &
                                    validate_site(flat)$severity == "error"))
ok("...but an item everyone answered at the floor is only a warning",
   { fl <- good; fl$per7 <- 0; v <- validate_site(fl)
     any(v$check == "no variance" & v$variable == "per7" & v$severity == "warning") &&
     !any(v$check == "no variance" & v$severity == "error") })

ok("an R-GPTS-only site is not asked for the rest of the battery",
   { ro <- good[c(paste0("ref", 1:8), paste0("per", 1:10))]
     ro$participant_id <- seq_len(nrow(ro)); ro$age <- 30; ro$sex <- 1
     ro$site <- "S"; ro$country <- "GBR"; ro$data_pop <- "General Population"
     ro$RGPTS_only <- 1
     !any(validate_site(ro)$check == "required column") })

ok("an off-codebook code in an analysed variable is an error",
   { mn <- good; mn$minority <- rep(1:2, 100); v <- validate_site(mn)
     any(v$variable == "minority" & v$severity == "error") })
ok("...and every suggested fix pasted into RUN_ME.R parses as R",
   { mn <- binary; mn$minority <- rep(1:2, 100); mn$age <- c(rep(30, 199), -5)
     blk <- fixes_as_r_block(validate_site(mn))
     length(blk) > 0 && any(grepl("<", blk)) &&
       !inherits(try(parse(text = blk), silent = TRUE), "try-error") })
ok("values lost when read as numbers are an error, with a count",
   { h <- good; attr(h, "coercion_loss") <-
       tibble(column = "edu", n = 3L, examples = "'16,5 years'")
     v <- validate_site(h)
     any(v$check == "not a number" & v$severity == "error" & grepl("^3 value", v$detail)) })

dupes <- good; dupes$participant_id <- rep(1:100, 2)
ok("duplicate ids are caught", any(validate_site(dupes)$check == "duplicate ids"))

ok("character columns are coerced before range checks",
   { ch <- good; ch$edu <- as.character(c(rep("8", 199), "12"))
     nrow(validate_site(ch)[validate_site(ch)$variable == "edu", ]) == 0 })

# -- diagnosis on real data ---------------------------------------------------
section("diagnosis")
base <- load_baseline(root)
b <- base$data
# put the baseline back into site-level coding so the checks apply
ren <- setNames(unname(icpr_bind_renames), names(icpr_bind_renames))
for (new in names(ren)) if (new %in% names(b)) names(b)[names(b) == new] <- ren[[new]]
b[paste0("brs", 1:6)] <- b[paste0("brs", 1:6)] + 1

d <- diagnose_site(b)
ok("the published baseline has no polarity errors",
   !any(d$check == "polarity"), paste(d$variable[d$check == "polarity"], collapse = ", "))
ok("the published baseline passes every anchor correlation",
   !any(d$check == "anchor correlation"),
   paste(d$variable[d$check == "anchor correlation"], collapse = ", "))

flipped <- b; flipped[c("brs2", "brs4", "brs6")] <- 6 - flipped[c("brs2", "brs4", "brs6")]
df <- diagnose_site(flipped)
pol <- df[df$check == "polarity", ]
ok("un-flipping the reverse-worded BRS items is detected", nrow(pol) > 0)
ok("...and names those items, not the correctly-keyed ones",
   grepl("brs2", pol$variable[1]) && grepl("brs4", pol$variable[1]) &&
   grepl("brs6", pol$variable[1]) && !grepl("brs1", pol$variable[1]),
   pol$variable[1])

who_flip <- b; who_flip[paste0("who", 1:5)] <- 5 - who_flip[paste0("who", 1:5)]
ok("a backwards WHO-5 trips the PHQ anchor",
   any(grepl("WHO-5", diagnose_site(who_flip)$variable)))

ok("reliability is judged against the baseline's own alpha when given",
   { noisy <- b[1:300, ]; set.seed(2)
     noisy[paste0("lon", 1:3)] <- sample(1:3, 900, replace = TRUE)
     d0 <- diagnose_site(noisy, baseline = base$reference)
     any(d0$check == "low reliability" & d0$variable == "lon" &
         grepl("pooled baseline", d0$detail)) })

# -- derived variables --------------------------------------------------------
section("derived variables")
ok("baseline scale totals are raw, not standardised",
   stats::sd(b$refSum, na.rm = TRUE) > 2 && mean(b$refSum, na.rm = TRUE) > 1)
ok("baseline z-scores are standardised",
   abs(mean(base$data$refz, na.rm = TRUE)) < 1e-8 &&
   abs(stats::sd(base$data$refz, na.rm = TRUE) - 1) < 1e-8)
ok("the z reference reads raw totals, not z columns",
   all(c("refSum", "perSum") %in% base$reference$z_reference$variable) &&
   !any(c("refz", "perz") %in% base$reference$z_reference$variable))
ok("straight-line flagging is stable",
   sum(straight_line_flag(b), na.rm = TRUE) == 0)
ok("clean_edu_years parses free text",
   identical(clean_edu_years(c("12", "15,5", "12 + 3", "2005-2019 16")),
             c(12, 15.5, 15, 16)))
ok("scale totals are built from the codebook's items, bind renames applied",
   identical(.scale_families$trust$items,
             c("T_FAM","T_NEI","T_PER","T_FST","T_REL","T_NAT","T_GOV")) &&
   identical(.scale_families$friend$items, c("FRI_SEEorHEAR","FRI_ATEASE","FRI_FEELCLOSE")) &&
   identical(.scale_families$family$items, c("FAM_SEEorHEAR","FAM_ATEASE","FAM_FEELCLOSE")) &&
   identical(.scale_families$ref$items, paste0("ref", 1:8)) &&
   identical(names(.scale_families),
             c("ref","per","bfne","trust","friend","family","btq","sfq","lon","who","brs","phq")))
ok("the z reference covers every z target",
   setequal(base$reference$z_reference$variable, unname(icpr_z_targets())))
ok("a scale total needs 80% of its items answered",
   { d <- data.frame(lon1 = c(1, 1, NA), lon2 = c(2, NA, NA), lon3 = c(3, 3, 3))
     identical(.rowsum_complete(d, paste0("lon", 1:3)), c(6, NA, NA)) })

# A site that did not collect several optional instruments must keep its rows.
mini <- as.data.frame(lapply(setNames(nm = c(paste0("ref", 1:8), paste0("per", 1:10),
                                            "age", "sex", "edu")),
                             function(v) sample(0:4, 100, replace = TRUE)))
mini$age <- sample(18:80, 100, replace = TRUE); mini$sex <- sample(1:2, 100, replace = TRUE)
mini$edu <- sample(8:20, 100, replace = TRUE); mini$ref1[1:5] <- NA
for (v in setdiff(.impute_targets(), names(mini))) mini[[v]] <- NA_real_
hm <- handle_missing(mini, verbose = FALSE)
ok("columns a site never collected do not count as missing answers",
   nrow(hm) == 100 && !anyNA(hm$ref1))
ok("a site with no usable rows stops with a reason, not a crash",
   { e <- try(handle_missing(mini[0, ], verbose = FALSE), silent = TRUE)
     inherits(e, "try-error") && grepl("nothing to analyse", e) })
ok("ages outside the codebook range are excluded with a warning",
   { dd <- suppressWarnings(derive_variables(hm %>% mutate(age = c(17, 119, 121, age[-(1:3)]))))
     w <- tryCatch(derive_variables(hm %>% mutate(age = c(17, age[-1]))),
                   warning = function(w) conditionMessage(w))
     nrow(dd) == 98 && 119 %in% dd$age_num && is.character(w) && grepl("codebook", w) })

# -- end to end on the example ------------------------------------------------
section("example site, end to end")
ex <- file.path(root, "engine", "examples", "EXAMPLE_SITE")
if (dir.exists(ex)) {

  base_spec <- function(transform = list()) as_site_spec(list(
    site_id = "EXAMPLE_SITE",
    file    = file.path(ex, "data.csv"),
    meta    = list(site = "Examplecity", country = "NZL",
                   data_pop = "General Population"),
    rename  = c(list(RespondentID = "participant_id"),
                setNames(as.list(c(paste0("ref", 1:8), paste0("per", 1:10))),
                         paste0("RGPTS_", 1:18)),
                setNames(as.list(paste0("trust", 1:7)), paste0("Trust_", 1:7))),
    transform = transform
  ))

  # As a contributor first writes it: columns mapped, numeric quirks untouched.
  raw  <- base_spec()
  h    <- harmonise_site(raw, ex)
  iss  <- bind_rows(validate_site(h), diagnose_site(h))
  ok("the untouched example reports errors", sum(iss$severity == "error") > 0)
  ok("ids are prefixed with the site", all(grepl("^EXAMPLE_SITE_", h$participant_id)))

  # ...and after applying every fix the checks asked for.
  fixed <- base_spec(list(
    list(items = c("ref1-8", "per1-10"), op = "offset", by = -1),
    list(items = c("brs2", "brs4", "brs6"), op = "reverse"),
    list(items = "btq1-10", op = "recode", map = list(`1` = 1, `2` = 0)),
    list(items = "who1-5", op = "reverse"),
    list(items = c("ladder", "sleephrs"), op = "na_if", values = -99)
  ))
  h2   <- harmonise_site(fixed, ex)
  iss2 <- bind_rows(validate_site(h2), diagnose_site(h2))
  ok("the corrected example reports no errors",
     sum(iss2$severity == "error") == 0,
     paste(iss2$variable[iss2$severity == "error"], collapse = ", "))

  S <- process_site(fixed, ex, reference = base$reference$z_reference, verbose = FALSE)
  ok("the site derives analysis variables",
     all(c("parz", "refz", "perz", "agez") %in% names(S$data)))
  ok("process_site reuses an already-harmonised table",
     { S2 <- process_site(fixed, ex, reference = base$reference$z_reference,
                          verbose = FALSE, harmonised = h2)
       isTRUE(all.equal(S2$data, S$data)) })

  pooled <- pool_sites(base, list(EXAMPLE_SITE = S))
  ok("pooling adds the site's rows", nrow(pooled) == nrow(base$data) + nrow(S$data))
  ok("pooling adds the site's country", "NZL" %in% pooled$country)
  is_site <- pooled$source %in% "EXAMPLE_SITE"
  ok("pooling keeps the baseline rows on their published metric",
     max(abs(pooled$refz[!is_site] - base$data$refz), na.rm = TRUE) < 1e-8 &&
     max(abs(pooled$parz[!is_site] - base$data$parz), na.rm = TRUE) < 1e-8)
  ok("...and the site's rows on the metric they were derived on",
     max(abs(pooled$refz[is_site] - S$data$refz), na.rm = TRUE) < 1e-8 &&
     max(abs(pooled$agez[is_site] - S$data$agez), na.rm = TRUE) < 1e-8)
  ok("pooled raw totals stay raw, and stay close to the baseline",
     { pm <- mean(pooled$refSum, na.rm = TRUE); bm <- mean(base$data$refSum, na.rm = TRUE)
       stats::sd(pooled$refSum, na.rm = TRUE) > 2 && abs(pm - bm) < 1 },
     sprintf("pooled %.2f vs baseline %.2f",
             mean(pooled$refSum, na.rm = TRUE), mean(base$data$refSum, na.rm = TRUE)))

  m <- prereg_models(pooled)
  ok("the pre-registered models fit on pooled data: Eq. 1 and four random slopes",
     setequal(names(m), c("fixed", "age", "edu", "sub", "min")),
     paste(names(m), collapse = ", "))
  ok("model comparison ranks them", nrow(model_comparison(m)) == length(m))
  ok("the pooled model uses the Eq. 1 predictors and every country",
     !"urbanz" %in% names(lme4::fixef(m$fixed)) && "AUS" %in% levels(m$fixed@frame$.re))

  # Free text in numeric fields survives harmonisation instead of becoming NA.
  rawex <- utils::read.csv(file.path(ex, "data.csv"), check.names = FALSE,
                           stringsAsFactors = FALSE)
  txt <- rawex
  txt$edu <- ifelse(is.na(rawex$edu), NA, paste0(floor(rawex$edu), ",5"))
  txt$age <- ifelse(is.na(rawex$age), NA, paste(rawex$age, "years"))
  sp_txt <- fixed; sp_txt$file <- write_tmp_csv(txt)
  ht <- harmonise_site(sp_txt)
  ok("'16,5' and '37 years' are read as 16.5 and 37",
     isTRUE(all.equal(ht$edu, floor(rawex$edu) + 0.5)) && nrow(attr(ht, "coercion_loss")) == 0 && isTRUE(all.equal(ht$age, as.numeric(rawex$age))))
  bad <- rawex; bad$sex[1:4] <- "Female"
  sp_bad <- fixed; sp_bad$file <- write_tmp_csv(bad)
  vb2 <- validate_site(harmonise_site(sp_bad))
  ok("text that is not a number is an error naming the column and the count",
     any(vb2$check == "not a number" & vb2$variable == "sex" & vb2$severity == "error" &
         grepl("^4 value", vb2$detail)))

  # A site that skipped several optional instruments still keeps its rows.
  few <- rawex[, !grepl("^(Trust_|frlsns|flsns|btq|phq|relig|parstat)", names(rawex))]
  sp_few <- fixed; sp_few$file <- write_tmp_csv(few)
  ok("a site without the optional instruments keeps every participant",
     { Sf <- suppressWarnings(process_site(sp_few, reference = base$reference$z_reference,
                                           verbose = FALSE))
       nrow(Sf$data) == nrow(S$data) && all(is.na(Sf$data$btqSum)) })

  # IMPUTE <- FALSE: a participant who answered 2 of 18 R-GPTS items has no total.
  part <- rawex; part[1:10, paste0("RGPTS_", c(2:8, 10:18))] <- NA
  sp_part <- fixed; sp_part$file <- write_tmp_csv(part)
  ok("without imputation, a mostly unanswered scale has no total",
     { Sp <- process_site(sp_part, reference = base$reference$z_reference,
                          impute = FALSE, verbose = FALSE)
       gone <- Sp$data$participant_id %in% paste0(fixed$site_id, "_", part$RespondentID[1:10])
       sum(gone) == 10 && all(is.na(Sp$data$par_total[gone])) &&
         mean(!is.na(Sp$data$par_total[!gone])) > 0.9 })
} else {
  cat("  skip examples/ not present\n")
}

# -- mapping assistant --------------------------------------------------------
section("mapping assistant")
ex <- file.path(root, "engine", "examples", "EXAMPLE_SITE")
if (dir.exists(ex)) {
  rawmap <- utils::read.csv(file.path(ex, "data.csv"), check.names = FALSE,
                            stringsAsFactors = FALSE)

  # Ground truth for the columns this export actually renamed.
  truth <- c(setNames(c(paste0("ref", 1:8), paste0("per", 1:10)),
                      paste0("RGPTS_", 1:18)),
             setNames(paste0("trust", 1:7), paste0("Trust_", 1:7)),
             c(RespondentID = "participant_id"))

  got <- function(m, headers) setNames(m$proposed, m$header)[headers]
  conf <- function(m, headers) as.character(setNames(as.character(m$confidence),
                                                     m$header)[headers])
  # The property that matters: a proposal offered as certain is never wrong.
  no_confident_errors <- function(m, tr) {
    g <- got(m, names(tr)); cf <- conf(m, names(tr))
    bad <- (is.na(g) | g != unname(tr)) & cf %in% c("exact", "alias", "stem")
    !any(bad)
  }

  m0 <- suggest_mapping(rawmap)
  ok("every renamed column is proposed correctly",
     all(got(m0, names(truth)) == unname(truth), na.rm = TRUE) &&
     !any(is.na(got(m0, names(truth)))))
  ok("...and none of them is confidently wrong", no_confident_errors(m0, truth))
  ok("the R-GPTS splits 8 then 10",
     identical(unname(got(m0, paste0("RGPTS_", 1:18))),
               c(paste0("ref", 1:8), paste0("per", 1:10))))
  ok("a known alias is recognised",
     identical(unname(got(m0, "RespondentID")), "participant_id") &&
     conf(m0, "RespondentID") == "alias")
  ok("codebook names are marked exact, not re-proposed",
     all(conf(m0, paste0("brs", 1:6)) == "exact"))
  ok("the pasteable block omits columns that need no rename",
     !grepl("brs1", mapping_as_r(m0), fixed = TRUE) &&
     grepl("RGPTS_1", mapping_as_r(m0), fixed = TRUE))
  ok("the pasteable block parses as R",
     !inherits(try(parse(text = sub(",\\s*$", "", mapping_as_r(m0))), silent = TRUE), "try-error"))

  # Opaque names: the stem carries no information, so only shape can work.
  d <- rawmap
  names(d)[match(paste0("RGPTS_", 1:18), names(d))] <- paste0("V", 1:18)
  m1 <- suggest_mapping(d)
  tr1 <- setNames(c(paste0("ref", 1:8), paste0("per", 1:10)), paste0("V", 1:18))
  ok("an unnamed block is matched on shape",
     all(got(m1, names(tr1)) == unname(tr1), na.rm = TRUE))
  ok("...and says so rather than claiming certainty",
     all(conf(m1, names(tr1)) == "shape") &&
     all(!is.na(m1$note[m1$header %in% names(tr1)])))

  # Scale exported one point high: the block must still be found, because that
  # is precisely the export this pipeline exists to correct.
  d2 <- rawmap
  d2[paste0("RGPTS_", 1:18)] <- d2[paste0("RGPTS_", 1:18)] + 3
  names(d2)[match(paste0("RGPTS_", 1:18), names(d2))] <- paste0("V", 1:18)
  ok("a mis-ranged block is still matched",
     all(got(suggest_mapping(d2), names(tr1)) == unname(tr1), na.rm = TRUE))

  # Physically reversed R-GPTS: Part B first.
  d3 <- rawmap
  pos <- match(paste0("RGPTS_", 1:18), names(d3))
  blk <- d3[, pos][, c(9:18, 1:8)]
  names(blk) <- paste0("Q", 1:18)
  d3 <- cbind(d3[, 1, drop = FALSE], blk, d3[, -c(1, pos), drop = FALSE])
  tr3 <- setNames(c(paste0("per", 1:10), paste0("ref", 1:8)), paste0("Q", 1:18))
  ok("a reversed R-GPTS block is oriented correctly",
     all(got(suggest_mapping(d3), names(tr3)) == unname(tr3), na.rm = TRUE))

  # Friendship and family LSNS are the same size and range, with no signal to
  # separate them. The mapper must say so rather than pick one silently.
  d4 <- rawmap
  names(d4)[match(paste0("frlsns", 1:3), names(d4))] <- paste0("X", 1:3)
  names(d4)[match(paste0("flsns", 1:3), names(d4))]  <- paste0("X", 4:6)
  m4 <- suggest_mapping(d4)
  ok("the LSNS blocks are proposed in file order",
     identical(unname(got(m4, paste0("X", 1:6))),
               c(paste0("frlsns", 1:3), paste0("flsns", 1:3))))
  ok("...and flagged as ambiguous, not asserted",
     any(conf(m4, paste0("X", 1:6)) == "ambiguous"))
  ok("...including in the block to paste, which still parses",
     { blk <- mapping_as_r(m4)
       grepl('X1 = "frlsns1",  # AMBIGUOUS - confirm', blk, fixed = TRUE) &&
         !inherits(try(parse(text = sub(",\\s*$", "", blk)), silent = TRUE), "try-error") })

  # An instrument with the wrong number of columns must not be mapped at all.
  d5 <- rawmap[, setdiff(names(rawmap), "RGPTS_18")]
  m5 <- suggest_mapping(d5)
  rg <- m5[grepl("^RGPTS_", m5$header), ]
  ok("a short instrument block is refused",
     all(is.na(rg$proposed)) && all(rg$confidence == "ambiguous"))
  ok("...with a note saying why", all(!is.na(rg$note)))

  # Round trip: the proposal, applied, must actually harmonise.
  prop <- m0 %>% filter(!is.na(proposed), confidence != "exact")
  spec_rt <- as_site_spec(list(
    site_id = "ROUNDTRIP", file = file.path(ex, "data.csv"),
    meta = list(site = "Examplecity", country = "NZL",
                data_pop = "General Population"),
    rename = setNames(as.list(prop$proposed), prop$header),
    transform = list(
      list(items = c("ref1-8", "per1-10"), op = "offset", by = -1),
      list(items = c("brs2", "brs4", "brs6"), op = "reverse"),
      list(items = "btq1-10", op = "recode", map = list(`1` = 1, `2` = 0)),
      list(items = "who1-5", op = "reverse"),
      list(items = c("ladder", "sleephrs"), op = "na_if", values = -99))
  ))
  h_rt <- harmonise_site(spec_rt, ex)
  i_rt <- bind_rows(validate_site(h_rt), diagnose_site(h_rt))
  ok("the proposed mapping harmonises without errors",
     sum(i_rt$severity == "error") == 0,
     paste(i_rt$variable[i_rt$severity == "error"], collapse = ", "))
  ok("...to the same result as the hand-written mapping",
     { hand <- harmonise_site(base_spec_for_mapping(ex), ex)
       identical(dim(hand), dim(h_rt)) &&
       isTRUE(all.equal(hand[icpr_items()], h_rt[icpr_items()])) })

  ok("the reader is shared with the harmoniser",
     identical(dim(read_site_file(spec_rt)), dim(rawmap)))
} else {
  cat("  skip examples/ not present\n")
}

# -- variable selection -------------------------------------------------------
section("variable selection")
bl <- base$data
av <- variable_availability(bl)
ok("every registered variable resolves to a column present in the data",
   all(av$present), paste(av$code[!av$present], collapse = ", "))
ok("every registered variable is usable", all(av$available),
   paste(av$code[!av$available], collapse = ", "))

sel_all <- select_variables("all", bl, quiet = TRUE)
ok("'all' selects the whole registry", setequal(sel_all$code, av$code))
ok("the registry holds only published variables",
   setequal(av$code,
            c("PAR","REF","PER","FNE","TRM","SFQ","LON","WHO","RES","LAD","SLP",
              "RSP","PYH","MNH","SUB","MIN","AGE","EDU","SEX","URB","POP")))
ok("variables the paper did not model are absent",
   !any(c("TRU", "PHQ", "SLH") %in% av$code))

sel_sub <- select_variables(c("LON", "WHO"), bl, quiet = TRUE)
ok("a subset keeps what was asked for", all(c("LON", "WHO") %in% sel_sub$code))
ok("...and drops what was not", !any(c("FNE", "TRM", "SFQ") %in% sel_sub$code))
ok("...but always keeps the outcomes and network covariates",
   all(c("PAR", "REF", "PER", "AGE", "EDU", "SEX", "POP") %in% sel_sub$code))
ok("an unknown code is rejected",
   inherits(try(select_variables("NOPE", bl, quiet = TRUE), silent = TRUE), "try-error"))
ok("the registry cannot be extended with an unpublished variable",
   inherits(try(select_variables("TRU", bl, quiet = TRUE), silent = TRUE), "try-error"))
ok("'all_available' is not a valid selection",
   inherits(try(select_variables("all_available", bl, quiet = TRUE), silent = TRUE),
            "try-error"))
ok("lower case codes are accepted",
   identical(sort(select_variables(c("lon", "who"), bl, quiet = TRUE)$code),
             sort(sel_sub$code)))

# list_variables() is what RUN_ME.R and the README tell contributors to call.
lv <- list_variables(bl)
ok("list_variables covers the whole registry", nrow(lv) == nrow(av))
ok("...and names every role", all(nzchar(lv$Roles)))
ok("list_variables works without data",
   { lv0 <- list_variables(); nrow(lv0) == nrow(av) && all(is.na(lv0$Available)) })

ok("the combined node set leads with PAR",
   node_set_par(sel_all)$code[1] == "PAR")
ok("the split node set leads with PER then REF",
   identical(node_set_split(sel_all)$code[1:2], c("PER", "REF")))
ok("the published node set matches the paper",
   setequal(node_set_par(sel_all)$code,
            c("PAR","FNE","TRM","SFQ","LON","WHO","RES","LAD","SLP","RSP",
              "PYH","MNH","SUB","MIN")))

# -- network ------------------------------------------------------------------
section("network")
net_data <- bl %>% filter(country == "GBR")
n1 <- estimate_icpr_network(net_data, node_set_par(sel_all))
ok("a country network estimates", !is.null(n1))
ok("...with the expected nodes",
   setequal(colnames(n1$graph), node_set_par(sel_all)$code))
ok("...and a symmetric weight matrix", isSymmetric(unname(n1$graph)))

cn <- network_centrality(n1, "GBR")
ok("centrality returns one row per node", nrow(cn) == ncol(n1$graph))
ok("standardised EI sums to one in absolute value",
   abs(sum(abs(cn$EI_std)) - 1) < 1e-8)

n2 <- estimate_icpr_network(net_data, node_set_split(sel_all))
e_ref <- network_edges_from(n2, "REF", "GBR")
e_per <- network_edges_from(n2, "PER", "GBR")
ok("subscale edges exclude the node itself",
   !"REF" %in% e_ref$code && !"PER" %in% e_per$code)
ok("subscale edges cover every other node",
   nrow(e_ref) == ncol(n2$graph) - 1)
ok("edge weights match the adjacency matrix",
   isTRUE(all.equal(e_ref$weight[e_ref$code == "PER"],
                    unname(n2$graph["REF", "PER"]))))

ok("a sample below min_n is refused",
   is.null(estimate_icpr_network(net_data[1:20, ], node_set_par(sel_all))))

ok("residualising drops covariates with no variance",
   { one_pop <- net_data %>% mutate(data_pop = "General Population")
     r <- residualise_nodes(one_pop, node_set_par(sel_all)$column,
                            node_set_par(sel_all)$code)
     !is.null(r) && ncol(r) == nrow(node_set_par(sel_all)) })
ok("a node with no variance stays in the graph as an isolated node",
   { n0 <- estimate_icpr_network(net_data %>% mutate(minority = 0), node_set_par(sel_all))
     identical(colnames(n0$graph), node_set_par(sel_all)$code) &&
       all(n0$graph["MIN", ] == 0) && identical(attr(n0, "dropped_nodes"), "MIN") })

# -- site comparison ----------------------------------------------------------
section("site comparison")
cd <- compare_distributions(bl, "GBR")
ok("distribution comparison covers both subscales",
   dplyr::n_distinct(cd$scale) == 2)
ok("...every other country plus the pooled norm",
   sum(cd$kind == "site") == 2 * (length(base$reference$countries) - 1) &&
   sum(cd$kind == "norm") == 2)
ok("effect size sign follows the means",
   all(sign(cd$d) == sign(cd$mean_focal - cd$mean_other), na.rm = TRUE))
ok("confidence intervals bracket the estimate",
   all(cd$d_lo <= cd$d & cd$d <= cd$d_hi, na.rm = TRUE))

sl <- within_site_models(bl)
ok("within-site slopes use only the Eq. 1 predictors",
   all(sl$term %in% c("agez","eduz","substusez","sex","minority") | grepl("^data_pop", sl$term)))
ok("a within-site model is fitted for every country",
   dplyr::n_distinct(sl$group) == length(base$reference$countries))
ok("...with positive standard errors", all(sl$se > 0, na.rm = TRUE))

vs <- compare_slopes(sl, "GBR")
ok("slope comparison returns one row per predictor", nrow(vs) > 5)
ok("...with the pooled estimate inside the others' range",
   all(vs$others_est >= vs$others_min - 1e-8 &
       vs$others_est <= vs$others_max + 1e-8, na.rm = TRUE))
ok("...and I-squared between 0 and 100",
   all(vs$I2 >= 0 & vs$I2 <= 100, na.rm = TRUE))
ok("the predictive SE includes the site SE and between-site variance",
   all(vs$pred_se >= sqrt(vs$site_se^2 + vs$tau2) - 1e-12, na.rm = TRUE) && all(vs$tau2 >= 0))
# Random-effects pooling: each site enters with variance se^2 + tau^2, and the
# pooled SE is at most that of the most precise site it pools.
ok("random-effects pooling is tighter than any single site it pools",
   { min_v <- sl %>% filter(group != "GBR", !is.na(se), se > 0) %>% group_by(term) %>%
       summarise(min_v = min(se^2), .groups = "drop")
     chk <- inner_join(vs, min_v, by = "term")
     nrow(chk) > 0 && all(chk$others_se <= sqrt(chk$min_v + chk$tau2) + 1e-12) })

pw <- compare_slopes_pairwise(sl, "GBR")
ok("pairwise comparison excludes the focal site", !"GBR" %in% pw$comparison)
ok("...and its differences match the estimates",
   isTRUE(all.equal(pw$diff, pw$site_est - pw$other_est)))

# -- comparison grouping ------------------------------------------------------
section("comparison grouping")
if (dir.exists(ex)) {
  pg <- add_comparison_group(pooled, "EXAMPLE_SITE")
  ok("the contributed site becomes its own group",
     "EXAMPLE_SITE" %in% pg$.group)
  ok("...and baseline rows keep their country",
     all(pg$.group[pg$source == "baseline"] == pg$country[pg$source == "baseline"]))
  ok("...so nothing is lost", sum(is.na(pg$.group)) == sum(is.na(pg$country) & pg$source == "baseline"))
}

# -- fix translation ----------------------------------------------------------
section("fix translation")
ok("an offset fix becomes R syntax",
   identical(fix_as_r("transform:\n  - items: [ref1, ref2]\n    op: offset\n    by: -1"),
             'list(items = c("ref1", "ref2"), op = "offset", by = -1)'))
ok("a reverse fix becomes R syntax",
   identical(fix_as_r("transform:\n  - items: [brs2]\n    op: reverse"),
             'list(items = "brs2", op = "reverse")'))
ok("a recode fix becomes R syntax",
   identical(fix_as_r("transform:\n  - items: [btq1]\n    op: recode\n    map: {1: 1, 2: 0}"),
             'list(items = "btq1", op = "recode", map = list(`1` = 1, `2` = 0))'))
ok("free-text advice is not mistaken for a transform",
   is.na(fix_as_r("Re-check the response options for both scales.")))

# -- inline specification -----------------------------------------------------
section("inline specification")
ok("a list specification validates",
   { sp <- as_site_spec(list(site_id = "X", file = "f.csv",
                             meta = list(site = "S", country = "GBR",
                                         data_pop = "General Population")))
     identical(sp$site_id, "X") })
ok("a missing required key is rejected",
   inherits(try(as_site_spec(list(site_id = "X")), silent = TRUE), "try-error"))
ok("a non-ISO country code is rejected",
   inherits(try(as_site_spec(list(site_id = "X", file = "f.csv",
                                  meta = list(site = "S", country = "UK",
                                              data_pop = "GP"))), silent = TRUE),
            "try-error"))

# -- self-containment ---------------------------------------------------------
section("self-containment")

code_files <- c(list.files(engine_path("R", root = root), pattern = "[.]R$", full.names = TRUE),
                list.files(engine_path("reports", root = root), pattern = "[.]qmd$", full.names = TRUE),
                file.path(root, "RUN_ME.R"),
                engine_path(c("setup.R", "make_lockfile.R", "examples/make_example.R"),
                            root = root))
code_files <- code_files[file.exists(code_files)]
code_text  <- setNames(lapply(code_files, function(f) paste(readLines(f, warn = FALSE),
                                                            collapse = "\n")),
                       basename(code_files))

# Nothing in this folder may reach outside it.
offenders <- function(pattern) {
  names(Filter(function(txt) grepl(pattern, txt, perl = TRUE), code_text))
}
ok("no absolute paths",
   length(offenders('"/Users|"/home|"C:')) == 0,
   paste(offenders('"/Users|"/home|"C:'), collapse = ", "))
ok("no parent-directory paths",
   length(offenders('"\\.\\./')) == 0,
   paste(offenders('"\\.\\./'), collapse = ", "))
ok("no references to sibling project folders",
   length(offenders('"(Data|RAnalysis|Docs|Paper|Figures|DataDownload)/')) == 0,
   paste(offenders('"(Data|RAnalysis|Docs|Paper|Figures|DataDownload)/'), collapse = ", "))
ok("no paths into a parent folder",
   length(offenders('"\\.\\.(/|")|file[.]path\\([^)]*"\\.\\."')) == 0,
   paste(offenders('"\\.\\.(/|")|file[.]path\\([^)]*"\\.\\."'), collapse = ", "))
ok("no setwd()", length(offenders("setwd\\(")) == 0,
   paste(offenders("setwd\\("), collapse = ", "))
ok("no paths into a folder called Living/",
   length(offenders("\\bLiving/")) == 0,
   paste(offenders("\\bLiving/"), collapse = ", "))

# Everything the default configuration needs must be present.
needed <- c("RUN_ME.R", "README.md",
            "engine/R/pipeline.R", "engine/R/mapping.R",
            "engine/reports/report_scores.qmd", "engine/reports/report_network.qmd",
            "engine/data/pooled_baseline.csv", "engine/data/baseline_reference.rds",
            "engine/examples/EXAMPLE_SITE/data.csv",
            "engine/renv.lock", "engine/setup.R",
            "engine/docs/REDCap_codebook.pdf")
missing <- needed[!file.exists(file.path(root, needed))]
ok("every file the default run needs is present", length(missing) == 0,
   paste(missing, collapse = ", "))

ok("every script's copy of the root finder is identical to icpr_root()",
   { body_of <- function(f) {
       e <- new.env(); src <- readLines(f, warn = FALSE)
       s <- grep("^\\.find_root <- function", src); e2 <- grep("^}", src); e2 <- e2[e2 > s][1]
       eval(parse(text = src[s:e2]), e)
       paste(deparse(get(".find_root", e)), collapse = "\n")
     }
     ref <- paste(deparse(icpr_root), collapse = "\n")
     copies <- c(file.path(root, "RUN_ME.R"),
                 engine_path(c("setup.R", "make_lockfile.R", "tests.R",
                             "examples/make_example.R", "reports/report_scores.qmd",
                             "reports/report_network.qmd"), root = root))
     all(vapply(copies, function(f) identical(body_of(f), ref), logical(1))) })
ok("the root is found by marker, not by folder name",
   identical(normalizePath(icpr_root(root)), normalizePath(root)))
ok("the running script's own folder wins over the working directory",
   { other <- tempfile(); dir.create(file.path(other, "engine", "R"), recursive = TRUE)
     file.create(file.path(other, "engine", "R", "pipeline.R"))
     r <- icpr_root(start = other, script_dir = root)
     unlink(other, recursive = TRUE)
     identical(normalizePath(r), normalizePath(root)) })
ok("two copies side by side are refused, not picked alphabetically",
   { par <- tempfile(); for (cp in c("A_old", "B_new")) {
       dir.create(file.path(par, cp, "engine", "R"), recursive = TRUE)
       file.create(file.path(par, cp, "engine", "R", "pipeline.R")) }
     r <- try(icpr_root(start = par), silent = TRUE)
     unlink(par, recursive = TRUE)
     inherits(r, "try-error") && grepl("More than one copy", r) })
ok("...and from a subdirectory",
   identical(normalizePath(icpr_root(file.path(root, "reports"))),
             normalizePath(root)))
ok("...and from the parent folder, when it holds one copy",
   { par <- tempfile(); dir.create(file.path(par, "renamed", "engine", "R"), recursive = TRUE)
     file.create(file.path(par, "renamed", "engine", "R", "pipeline.R"))
     r <- icpr_root(start = par); unlink(par, recursive = TRUE)
     identical(basename(r), "renamed") })

# Unit tests source R/ directly and so never exercise the entry script's own
# bootstrap. Run it for real, in check-only mode, in a separate process.
if (HAVE_ALL) {
  rm_src <- readLines(file.path(root, "RUN_ME.R"), warn = FALSE)
  rm_src <- sub("^CHECK_ONLY\\s*<-.*$", "CHECK_ONLY <- TRUE", rm_src)
  tmp_rm <- file.path(root, ".tests_run_me.R")
  writeLines(rm_src, tmp_rm)
  on.exit(unlink(tmp_rm), add = TRUE)
  rc <- suppressWarnings(system2("Rscript", shQuote(tmp_rm),
                                 stdout = FALSE, stderr = FALSE))
  unlink(tmp_rm)
  ok("RUN_ME.R runs end to end in check-only mode", rc == 0,
     sprintf("Rscript exited %d", rc))
} else {
  skip("RUN_ME.R end to end", paste("not installed:", paste(icpr_missing_packages(), collapse = ", ")))
}
ok("RUN_ME.R keeps the session file out of this folder and deletes it",
   { src <- paste(readLines(file.path(root, "RUN_ME.R"), warn = FALSE), collapse = "\n")
     grepl("session_path <- tempfile(", src, fixed = TRUE) &&
       grepl("finally = unlink(session_path)", src, fixed = TRUE) &&
       !grepl('engine_path(paste0(".session', src, fixed = TRUE) })
ok("RUN_ME.R prints the harmonisation warnings",
   grepl('attr(harmonised, "warnings")',
         paste(readLines(file.path(root, "RUN_ME.R"), warn = FALSE), collapse = "\n"), fixed = TRUE))
ok("one package list: setup.R and make_lockfile.R read ICPR_PACKAGES",
   all(vapply(engine_path(c("setup.R", "make_lockfile.R"), root = root), function(f)
     grepl("ICPR_PACKAGES|icpr_missing_packages", paste(readLines(f, warn = FALSE), collapse = "\n")),
     logical(1))) && "jsonlite" %in% ICPR_PACKAGES)

ok("the baseline ships with the folder",
   all(file.exists(engine_path(c("data/pooled_baseline.csv", "data/baseline_reference.rds"),
                               root = root))))

# -- network comparison test --------------------------------------------------
section("network comparison test")
bl2 <- base$data
bl2$.group <- bl2$country

if (!HAVE_NCT) {
  skip("network comparison test", "NetworkComparisonTest not installed")
} else {
# Few permutations: this checks the plumbing, not the p-values.
cmp <- compare_networks(bl2, "GBR", sel_all, by = ".group", it = 30)
ok("the comparison test runs", isTRUE(cmp$ok), cmp$why %||% "")
if (isTRUE(cmp$ok)) {
  # Each group can only have come from its own side of the split: the site's
  # rows from GBR, the comparison group's from everywhere else.
  pool <- analysis_sample(bl2, full_battery = TRUE)
  ok("the two groups are disjoint",
     cmp$n_site > 0 && cmp$n_other > 0 &&
     cmp$n_site  <= sum(pool$.group %in% "GBR") &&
     cmp$n_other <= sum(!pool$.group %in% "GBR" & !is.na(pool$.group)))

  sm <- nct_summary(cmp)
  ok("the summary reports both invariance tests", nrow(sm) == 2)
  ok("...with p-values in range", all(sm$p >= 0 & sm$p <= 1))
  ok("...and a global strength for each group",
     !is.na(sm$`This site`[2]) && !is.na(sm$`Other sites`[2]))

  ed <- nct_edges(cmp)
  n_nodes <- length(cmp$nodes)
  ok("every edge is tested", nrow(ed) == n_nodes * (n_nodes - 1) / 2,
     sprintf("%d rows for %d nodes", nrow(ed), n_nodes))
  # Absolute, not relative: many edge weights are exactly zero, and all.equal's
  # mean relative difference is meaningless there.
  ok("edge weights are read from the right cells",
     max(abs(ed$abs_difference - abs(ed$w_site - ed$w_other))) < 1e-6,
     sprintf("largest gap %.2g", max(abs(ed$abs_difference - abs(ed$w_site - ed$w_other)))))
  ok("...and the signed difference is this site minus the others",
     isTRUE(all.equal(ed$difference, ed$w_site - ed$w_other)))
  ok("no edge weight is missing", !any(is.na(ed$w_site) | is.na(ed$w_other)))

  cn <- nct_centrality(cmp)
  ok("centrality is tested for every node", nrow(cn) == n_nodes)
  ok("...on both strength and expected influence",
     all(c("strength_diff", "strength_p", "EI_diff", "EI_p") %in% names(cn)))

  ok("the default estimator is the one the method was validated with",
     identical(cmp$estimator, "EBICglasso"))
}

ok("a site with too few participants is refused, not guessed",
   { tiny <- bl2; tiny$.group[tiny$country == "GBR"][-(1:10)] <- "OTHER"
     r <- compare_networks(tiny, "GBR", sel_all, by = ".group", it = 5)
     !isTRUE(r$ok) && grepl("Too few", r$why) })

ok("the test is skipped cleanly when a group is absent",
   { r <- compare_networks(bl2, "NOWHERE", sel_all, by = ".group", it = 5)
     !isTRUE(r$ok) && nzchar(r$why) })
}

# -- folder layout ------------------------------------------------------------
section("folder layout")
top <- setdiff(list.files(root, all.files = FALSE), c("REPORTS", "engine"))
ok("only RUN_ME.R and README.md sit at the top level",
   setequal(top, c("RUN_ME.R", "README.md")), paste(top, collapse = ", "))
ok("everything else is inside engine/",
   all(file.exists(engine_path(c("R", "reports", "data", "docs", "examples",
                                 "setup.R", "tests.R", "renv.lock"), root = root))))
ok("REPORTS holds only reports and their tables",
   { got <- list.files(file.path(root, "REPORTS"))
     length(got) == 0 ||
       all(grepl("[.]html$", got) | got == "tables") },
   paste(list.files(file.path(root, "REPORTS")), collapse = ", "))
ok("no session file (participant-level data) is left in REPORTS or engine/",
   !any(grepl("^[.]session", c(list.files(file.path(root, "REPORTS"), all.files = TRUE),
                               list.files(engine_path(root = root), all.files = TRUE)))))
ok("engine_path resolves against the folder root",
   identical(normalizePath(engine_path("R", root = root)),
             normalizePath(file.path(root, "engine", "R"))))

# -- summary ------------------------------------------------------------------
cat(sprintf("\n%d passed, %d failed\n", PASS, FAIL))
quit(save = "no", status = if (FAIL > 0) 1 else 0)
