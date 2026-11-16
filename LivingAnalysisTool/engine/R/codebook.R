# R/codebook.R ---------------------------------------------------------
# Canonical variable specification for the ICPR Global Survey.
#
# This is the single source of truth about what a harmonised site dataset must
# look like. Everything else (validation, harmonisation, derivation, reports)
# reads from here rather than hard-coding item names or ranges.
#
# Coding follows the REDCap codebook, a copy of which is in docs/. Site-level
# data carry the raw codebook coding, with reverse-worded items already flipped
# into the codebook's direction. Later transformations (e.g. BRS 1-5 -> 0-4)
# happen in derive.R.

# Item families ---------------------------------------------------------------
# lo/hi are inclusive bounds on the harmonised site data.
# `direction` documents what a HIGH score means, so a contributor can check the
# polarity of their own translation against the intended construct.

icpr_families <- function() {
  tibble::tribble(
    ~family,   ~items,                       ~lo, ~hi, ~direction,
    "trust",   paste0("trust", 1:7),           1L,  4L, "more trust",
    "ref",     paste0("ref",   1:8),           0L,  4L, "more ideas of reference",
    "per",     paste0("per",   1:10),          0L,  4L, "more persecutory ideation",
    "frlsns",  paste0("frlsns",1:3),           0L,  5L, "larger friendship network",
    "flsns",   paste0("flsns", 1:3),           0L,  5L, "larger family network",
    "brs",     paste0("brs",   1:6),           1L,  5L, "more resilience",
    "bfne",    paste0("bfne",  1:8),           1L,  5L, "more fear of negative evaluation",
    "lon",     paste0("lon",   1:3),           1L,  3L, "more loneliness",
    "phq",     paste0("phq",   1:4),           0L,  3L, "more anxiety/depression",
    "btq",     paste0("btq",   1:10),          0L,  1L, "trauma event endorsed",
    "who",     paste0("who",   1:5),           0L,  5L, "better wellbeing",
    "sfq",     paste0("sfq",   1:8),           0L,  3L, "worse social functioning"
  )
}

# Items that are reverse-worded relative to the rest of their family, i.e. the
# ones that must be flipped before they read in the family's stated direction.
# They are listed here so that diagnose_site() can tell you which flips are
# expected, and distinguish those from a genuine coding error.
icpr_reverse_keyed <- list(
  brs  = c("brs2", "brs4", "brs6"),
  sfq  = c("sfq2", "sfq4", "sfq5", "sfq7")
)

# Non-item variables ----------------------------------------------------------
# `kind`: numeric (continuous), categorical (fixed code set), text, date, meta.

icpr_variables <- function() {
  tibble::tribble(
    ~name,             ~kind,         ~lo,   ~hi,  ~codes,                ~required, ~label,
    "participant_id",  "id",          NA,    NA,   NA,                    TRUE,  "Within-site unique participant identifier",
    "age",             "numeric",     18,    120,  NA,                    TRUE,  "Age in years",
    "sex",             "categorical", NA,    NA,   "1,2,3,4",             TRUE,  "Sex at birth: 1=Male 2=Female 3=Prefer not to say 4=Other",
    "gender",          "categorical", NA,    NA,   "1,2,3",               FALSE, "Gender same as sex at birth: 1=Yes 2=No 3=Prefer not to say",
    "minority",        "categorical", NA,    NA,   "0,1",                 FALSE, "Minority population: 1=Yes 0=No",
    "urban",           "categorical", NA,    NA,   "1,2,3,4,5",           FALSE, "1=Large city 2=Suburb 3=Small city 4=Town/village 5=Rural",
    "relig",           "categorical", NA,    NA,   "1,2,3,4",             FALSE, "Religiosity: 1=Not at all ... 4=Extremely",
    "edu",             "numeric",     0,     40,   NA,                    FALSE, "Years of formal education since primary school",
    "ladder",          "numeric",     0,     10,   NA,                    FALSE, "MacArthur subjective social status ladder",
    "parstat",         "categorical", NA,    NA,   "1,2,3,4,5",           FALSE, "1=Single 2=Married 3=Separated 4=Divorced 5=Widowed",
    "household",       "categorical", NA,    NA,   "1,2,3,4,5,6",         FALSE, "1=Alone 2=Partner 3=Parents 4=Own family 5=Roommates 6=Other",
    "physhealth",      "categorical", NA,    NA,   "1,2,3,4,5",           FALSE, "Physical health: 1=Excellent ... 5=Poor",
    "menthealth",      "categorical", NA,    NA,   "1,2,3,4,5",           FALSE, "Mental health: 1=Excellent ... 5=Poor",
    "mhproblems",      "categorical", NA,    NA,   "0,1",                 FALSE, "Ever diagnosed with mental health problems: 1=Yes 0=No",
    "substuse_alc",    "numeric",     0,     200,  NA,                    FALSE, "Alcoholic drinks in past two weeks",
    "substuse_drugs",  "categorical", NA,    NA,   "1,2,3,4,5,6",         FALSE, "Non-prescribed drug use: 1=None ... 5=Nearly every day",
    "sleepqual",       "categorical", NA,    NA,   "1,2,3,4,5",           FALSE, "Sleep quality: 1=Excellent ... 5=Poor",
    "sleephrs",        "numeric",     0,     20,   NA,                    FALSE, "Usual hours of sleep per night",
    "par_assoc",       "text",        NA,    NA,   NA,                    FALSE, "Free-text word associations with paranoia",
    "par_exp",         "text",        NA,    NA,   NA,                    FALSE, "Free-text description of paranoia experience",
    "site",            "meta",        NA,    NA,   NA,                    TRUE,  "Town or city of data collection",
    "university",      "meta",        NA,    NA,   NA,                    FALSE, "Affiliated university",
    "country",         "meta",        NA,    NA,   NA,                    TRUE,  "ISO-A3 country code of data collection",
    "state",           "meta",        NA,    NA,   NA,                    FALSE, "Sub-national unit (ISO-3166-2) or repeat of country",
    "data_source",     "meta",        NA,    NA,   NA,                    FALSE, "e.g. Prolific, SONA, opportunity sample",
    "data_pop",        "meta",        NA,    NA,   NA,                    TRUE,  "e.g. General Population, Undergraduate Students, Patients",
    "data_collection", "meta",        NA,    NA,   "0,1",                 FALSE, "0=Online 1=In person",
    "start_date",      "date",        NA,    NA,   NA,                    FALSE, "DD_MM_YYYY",
    "end_date",        "date",        NA,    NA,   NA,                    FALSE, "DD_MM_YYYY",
    "RGPTS_only",      "meta",        NA,    NA,   "0,1",                 FALSE, "1 = R-GPTS administered without the rest of the battery"
  )
}

# Convenience accessors -------------------------------------------------------

icpr_items <- function() unlist(icpr_families()$items, use.names = FALSE)

icpr_item_table <- function() {
  fams <- icpr_families()
  purrr::pmap_dfr(fams, function(family, items, lo, hi, direction) {
    tibble::tibble(name = items, family = family, lo = lo, hi = hi,
                   direction = direction)
  })
}

# The R-GPTS item names in canonical order (used throughout the analyses).
rgpts_nodes  <- c(paste0("ref", 1:8), paste0("per", 1:10))
rgpts_labels <- c(paste0("R", 1:8),   paste0("P", 1:10))

# Columns a harmonised site file must contain before it can enter the pipeline.
# A site that administered only the R-GPTS (RGPTS_only = 1) needs only its items.
icpr_required_columns <- function(rgpts_only = FALSE) {
  vars <- icpr_variables()
  c(vars$name[vars$required], if (rgpts_only) rgpts_nodes else icpr_items())
}

# Composite instruments: one exported block that splits into several item
# families, in this order. Every platform exports the R-GPTS as one 18-item
# block, which is why the mapper and the range check treat its parts together.
ICPR_COMPOSITES <- list(rgpts = c("ref", "per"))

# Names the bind step applies to the trust and LSNS items.
icpr_bind_renames <- c(
  T_FAM = "trust1", T_NEI = "trust2", T_PER = "trust3", T_FST = "trust4",
  T_REL = "trust5", T_NAT = "trust6", T_GOV = "trust7",
  FRI_SEEorHEAR = "frlsns1", FRI_ATEASE = "frlsns2", FRI_FEELCLOSE = "frlsns3",
  FAM_SEEorHEAR = "flsns1",  FAM_ATEASE = "flsns2",  FAM_FEELCLOSE = "flsns3"
)
