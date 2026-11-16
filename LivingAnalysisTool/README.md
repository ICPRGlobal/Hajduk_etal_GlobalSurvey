# ICPR Global Survey — interactive live scripting

Add a site's data, run one script, get two reports: how that site's paranoia
scores and their correlates compare with every other site, and where that site
sits in the network analysis.

The published twelve-country analysis is the fixed baseline, and ships with this
folder as a de-identified pooled file. Nothing here edits it.

**This folder is self-contained.** Everything needed is inside it, including the
baseline data and the REDCap codebook. Copy it anywhere, rename it to anything,
and run it from inside the folder or from the folder that contains it — the
scripts find themselves by looking for `engine/R/pipeline.R`, first from the
script's own location and then from the working folder, not by name. If the
folder you run from holds two copies, the script stops rather than guess. The
only thing you need that is not in here is R itself, its packages (`RUN_ME.R`
tells you if any are missing) and Quarto.

---

## Quick start

```bash
Rscript RUN_ME.R
```

That is the only script you run. If any packages are missing it says so and
gives you the one command that fixes it. Everything else lives in `engine/`,
which you never need to open.

It runs a synthetic example end to end and puts both reports in `REPORTS/`.
Open them, then edit the top of [`RUN_ME.R`](RUN_ME.R) to point at your own data.

With your own file the first run is a mapping pass: point `file` at your CSV,
leave `rename = list()`, and the script tells you what your columns are and
stops. Paste its proposal back in and run again.

---

## The script

Everything a contributing site changes is in the first three sections of
`RUN_ME.R`. Nothing below them needs editing.

### 1. Your data

```r
SITE <- list(
  site_id = "AB_UNIV_CITY_XXX",       # PI_UNIVERSITY_SITE_COUNTRY
  file    = "path/to/your/data.csv",  # one row per participant

  meta = list(
    site     = "Cityname",            # required
    country  = "XXX",                 # required, ISO-A3
    data_pop = "General Population",  # required
    university = "...", data_source = "...", start_date = "01_02_2026", ...
  ),

  rename = list(),                    # leave empty on the first run --
                                      # the script proposes it for you

  transform = list(                   # numeric fixes; the checks tell you these
    list(items = c("ref1-8", "per1-10"), op = "offset", by = -1),
    list(items = c("brs2", "brs4", "brs6"), op = "reverse")
  )
)
```

Columns should use the names in the REDCap codebook
(`engine/docs/REDCap_codebook.pdf`, included). They do not have to be right
first time — that is what the checks are for. And you do not have to write the
`rename` map by hand: leave it as `rename = list()` and the script works it out
(see [the mapping assistant](#the-mapping-assistant) below).

Transform operations:

| op | argument | what it does |
|---|---|---|
| `offset` | `by = -1` | shift a scale onto the codebook range |
| `reverse` | | flip within the codebook range for those items |
| `recode` | ``map = list(`2` = 0)`` | replace specific values |
| `rescale` | `from = c(1, 11)` (required) | linearly map the stated source range onto the codebook range |
| `na_if` | `values = c(-99)` | set sentinel values to missing |

Item selectors accept one item (`"per3"`), a range (`"ref1-8"`), or a whole
scale (`"brs"`). The scales are `trust ref per frlsns flsns brs bfne lon phq
btq who sfq`.

### 2. Which variables to analyse

```r
VARIABLES <- "all"                      # or c("PAR", "LON", "WHO", ...)
```

**The list is closed.** It holds exactly the variables the paper modelled, and a
selection can narrow it but cannot extend it:

| | | | |
|---|---|---|---|
| `PAR` R-GPTS total | `FNE` Fear of negative evaluation | `LAD` Subjective social status | `AGE` Age |
| `REF` R-GPTS A (reference) | `TRM` Trauma exposure | `SLP` Sleep quality | `EDU` Education |
| `PER` R-GPTS B (persecutory) | `SFQ` Social dysfunction | `RSP` Social network size | `SEX` Sex at birth |
| | `LON` Loneliness | `PYH` Physical health | `URB` Urbanicity |
| | `WHO` Wellbeing | `MNH` Mental health | `POP` Sample type |
| | `RES` Resilience | `SUB` Substance use · `MIN` Minority status | |

`PAR`, `REF`, `PER` and the network covariates `AGE`, `EDU`, `SEX`, `POP` are
always kept — every analysis here is defined in terms of them. Passing a code
outside this list is an error.

The survey collects more than this: generalised trust, the PHQ-4 and hours of
sleep are harmonised, validated and carried in the pooled data, but they are not
analysed. Adding a node changes every other node's centrality, so a network
containing them would not be comparable with the published figures.

Selecting fewer variables changes the regressions and the network together, so
the two reports always describe the same specification.

To see the codes and what is present in your data:

```r
source("engine/R/pipeline.R"); icpr_source()
list_variables(load_baseline()$data)
```

### 3. What to produce

```r
CHECK_ONLY          <- FALSE   # TRUE: print the checks and stop
REPORT_SCORES       <- TRUE    # distributions and demographic regressions
REPORT_NETWORK      <- TRUE    # network centrality and subscale associations
NETWORK_METHOD      <- "ggmModSelect"
NETWORK_COMPARISON  <- TRUE    # Network Comparison Test; adds about 30 seconds
NCT_ITERATIONS      <- 1000    # permutations
NCT_MATCH_ESTIMATOR <- FALSE   # TRUE is exact but ~40x slower
IMPUTE              <- TRUE
OUTPUT_DIR          <- "REPORTS"
```

---

## The mapping assistant

Writing the `rename` map by hand is the largest single source of error in
onboarding a site: thirty-odd lines, each of which silently corrupts the
analysis if it is wrong. Leave `rename = list()` and the first run reads your
file, proposes the mapping, prints it, and **stops** — it never applies a
mapping nobody has checked.

```
      93 columns read
          67  already use codebook names
           8  matched a known alias, or differ only in case or punctuation
          18  matched an instrument block by name and shape

      Paste this into section 1 of RUN_ME.R, replacing `rename`:

  rename = list(
    RespondentID = "participant_id",
    RGPTS_1 = "ref1",
    ...
```

It deliberately does **not** match on name similarity. Fuzzy-matching the
worked example's headers against the codebook gets 7 of 26 renamed columns
right and maps all eighteen R-GPTS items to `RGPTS_only` with every appearance
of confidence. Confidently wrong is the worst outcome here: it produces a
plausible dataset that is nonsense. So the strategies run in order of certainty
and stop at the first that is sure:

| Confidence | Basis |
|---|---|
| `exact` | the column already carries its codebook name |
| `alias` | a rename seen in a real export, or a name differing only in case or punctuation |
| `stem` | a numbered block whose stem names an instrument (`RGPTS_1..18`, `UCLA_1..3`, `Resilienz.RES1..6`), confirmed by item count and observed range |
| `shape` | an unnamed contiguous block whose count, range span and internal coherence fit exactly one scale |
| `ambiguous` | it fits, but more than one scale fits equally well — you decide |
| `none` | no proposal |

Anything below `stem` prints a note telling you what to confirm. Three cases
worth knowing about:

- **A scale exported on the wrong range still gets mapped.** Blocks are matched
  on the *span* of the range, not its absolute position, so an R-GPTS recorded
  as 1–5 instead of 0–4 is still recognised — and the data checks then catch the
  offset. Refusing to map it would be unhelpful precisely where help is needed.
- **A reversed R-GPTS block is detected.** Part A is endorsed more than Part B
  (item means 0.89 against 0.58 in the pooled data), and fear of negative
  evaluation correlates more with A (.50) than B (.35). Both signals are used;
  if they disagree the block is flagged rather than guessed.
- **Friendship and family LSNS cannot be told apart** and are never guessed at
  silently. Same item count, same range, item means 2.36 against 2.09, and
  near-identical correlations with loneliness. The mapper proposes them in file
  order and marks them `ambiguous`, because there is genuinely no signal to
  choose between them. Ambiguous lines in the pasted `rename` block carry
  `# AMBIGUOUS - confirm`.

An instrument block with the wrong number of columns is refused outright rather
than mapped partially.

You can also call it directly:

```r
source("engine/R/pipeline.R"); icpr_source()
spec <- as_site_spec(list(site_id = "X", file = "mydata.csv",
                          meta = list(site = "S", country = "GBR",
                                      data_pop = "General Population")))
print_mapping(suggest_mapping(read_site_file(spec)))
```

---

## The checks

Running the script prints every problem it can find, each with the R you need to
paste into `transform`. Fix, re-run, repeat until clean. Three kinds:

**Structure.** Required columns present, no duplicate IDs, ISO-A3 country code,
items that are constant across participants (a constant item at the lowest option,
such as a rare R-GPTS Part B item nobody endorsed, is only a warning). Values that
cannot be read as numbers (e.g. text labels) are an error, with a count; free-text
numbers such as `15,5` or `37 years` are read correctly. A site that gave only the
R-GPTS (`RGPTS_only = 1`) is not asked for the rest of the battery.

**Ranges.** Every item inside its codebook bounds. A scale exported on 1–5 when
the codebook says 0–4 is reported once for the whole scale, with the `offset`
that corrects it. A binary item on the wrong codes gets a `recode`, never an
`offset`, because an offset would preserve the range while inverting which
answer counts as endorsement; a recode is only suggested when exactly two codes
are observed. R-GPTS Part A and Part B are checked together: if one needs an
offset and no participant used the other's lowest option, both get it. An
off-codebook code in an analysed variable (minority, sex, urbanicity, substance
use, health ratings, sleep quality) is an error. Fixes that need a value only you
know are printed as comments below the paste block.

**Behaviour.** The part a range check cannot do. Items correlating *negatively*
with the rest of their own scale are named as probable reverse-keying errors —
anchored on each scale's positively-worded items, so that a half-reversed scale
indicts the right half. Whole scales coded backwards are caught by six anchor
correlations that hold in every site collected so far: if your WHO-5 correlates
*positively* with the PHQ-4, something is inverted.

Every suggested fix is a suggestion. Read it before applying it: the checks tell
you reliably that something is wrong, less reliably why.

Participants aged outside the codebook range (18–120) are excluded with a
warning. With `IMPUTE <- FALSE`, a scale total is missing when fewer than 80% of
its items were answered. Reliability (alpha) is compared with the pooled
baseline's.

---

## Report 1 — scores and correlates

`REPORTS/report_scores_<SITE_ID>.html`

1. **Data checks**, with the fixes.
2. **Who took part** — demographics for your site beside every other site.
3. **R-GPTS Part A and Part B.** Distributions across all sites with yours
   picked out and the Freeman et al. (2021) reference band shaded. Then your
   site against *each* other site: Hedges' *g* with a confidence interval, a
   Welch test and a Kolmogorov–Smirnov test of distributional shape,
   FDR-corrected within each subscale. Then your site against **all other sites
   pooled** — the norm — as a single pre-specified contrast with an uncorrected
   *p*. That test treats every other participant as independent and so ignores
   clustering by country; read it as descriptive. Finally the Part A minus
   Part B gap, by site.
4. **What predicts paranoia here, against everywhere else.** The published model
   (Methods Eq. 1) is

   > `parz ~ agez + eduz + substusez + sex + minority + data_pop + (1 | country)`

   Sample type enters only where the data vary.

   Two views of it. First the same fixed-effect structure (the Eq. 1 predictors
   only, whatever `VARIABLES` selects) fitted *separately within each group*, so
   every site has its own slope and standard error. Your site is then tested
   against a random-effects pooling of all the others, on a predictive standard
   error that includes the between-site variance τ², and against each site
   individually, FDR-corrected within predictor. *I²* is reported alongside.
   Second, the multilevel model itself refitted with your data included, your
   site as its own group: Eq. 1 (`fixed`) and the four published random-slope
   models (`age`, `edu`, `sub`, `min`: `(1 + X | group)`, without sample type,
   as the published Table 1 was produced), with a table of how far each Eq. 1
   coefficient moved from the baseline-only fit, in baseline standard errors.

---

## Report 2 — network position

`REPORTS/report_network_<SITE_ID>.html`

Uses the same method as the published network analysis: nodes residualised
on age, sex, education and sample type (plus country for the pooled network); a
Gaussian graphical model via `bootnet` with `ggmModSelect` and `cor_auto`;
centralities standardised within network.

1. **The networks** — yours beside the pooled network on a shared layout, then
   every other site, with density and sample size.
2. **Expected influence** — your site, each other site and all sites pooled on
   one figure, with a table giving your value, the pooled value, the spread
   across the others, how many SDs from their mean you sit, and your rank.
3. **Strength**, the same way.
4. **What the subscales connect to** — edge weights from Part A and from Part B
   to every other node, for your site against the others and against the pooled
   network, plus where the two subscales diverge at your site.
5. **R-GPTS total** — edge weights from the combined node.

Every network carries the same nodes. A node with no variance in one group is
kept there as an isolated node, so standardised centralities are always taken
over the same set and the shared layout always fits.

Small-worldness is not reported. In the paper it is a property of the R-GPTS
*item* network, not of this variable network, and on these sparse variable
networks isolated nodes make the path length infinite, so the index is
undefined for many sites.

Section 2 is the Network Comparison Test (van Borkulo et al., 2022). It permutes
participants between the two groups and asks whether the differences observed
are larger than that reshuffling produces by chance, reporting whether the
network *structure* differs (M, the largest single edge difference), whether
*overall connectivity* differs (S, global strength), and which individual edges
and node centralities differ, FDR-corrected. The edge test statistic is the
absolute difference (`abs_difference` in the CSV); the report plots the signed
difference, this site minus the others. Centrality differences from the test
are unstandardised, so they also carry each network's overall density.

Two things about it are worth knowing. Your site is compared against **every
other site**, not against the pooled data, because permuting group labels
requires the two samples to be separate — a site tested against a pool it
belongs to is being compared partly with itself, which biases the result towards
finding nothing. And the test re-estimates both networks with EBICglasso, the
estimator the method was developed and validated with, while the networks
plotted elsewhere use ggmModSelect; the two agree closely but are not identical.
Setting `NCT_MATCH_ESTIMATOR <- TRUE` makes the permutations use ggmModSelect
instead, which is exact but roughly forty times slower.

The groups are usually very unequal in size, so power is set by the smaller one:
a null result means your site is not detectably different, not that it is the
same.

Unlike the regressions, network centralities and edge weights have no standard
error without bootstrapping each network, which a per-site run does not do.
Everything in this report is descriptive: your value, the spread of the others,
your rank. The report states this at the top.

---

## Outputs

Both reports land in `REPORTS/`, with every table beside them as CSV in
`REPORTS/tables/`, so a manuscript number can be read from a file rather than
transcribed from a figure:

```
REPORTS/
├── report_scores_<SITE>.html
├── report_network_<SITE>.html
└── tables/
    ├── scores_distribution_comparison_<SITE>.csv
    ├── scores_within_site_slopes_<SITE>.csv
    ├── scores_site_vs_others_<SITE>.csv
    ├── scores_site_vs_each_site_<SITE>.csv
    ├── scores_pooled_model_<SITE>.csv
    ├── scores_data_checks_<SITE>.csv
    ├── network_centrality_<SITE>.csv
    ├── network_subscale_associations_<SITE>.csv
    ├── network_total_associations_<SITE>.csv
    ├── network_site_vs_others_EI_<SITE>.csv
    ├── network_comparison_test_<SITE>.csv
    ├── network_comparison_edges_<SITE>.csv
    ├── network_comparison_centrality_<SITE>.csv
    └── network_adjacency_<SITE>.csv
```

---

## The baseline

`engine/data/pooled_baseline.csv` (de-identified, item-level, 12 countries) and
`engine/data/baseline_reference.rds` (z-score reference, per-scale α,
per-country summaries, published norms, and the baseline's own data checks) are
the fixed baseline every site is compared against. Both ship with this folder.

### Data protection

De-identification applied to the pooled baseline file:

- `participant_id` replaced with `<COUNTRY>_<SITE>_<n>`. The source IDs include
  Prolific and SONA identifiers, and are not unique across sites.
- `start_date` / `end_date` coarsened to `MM_YYYY`.
- `par_assoc` and `par_exp` — the free-text responses — **dropped**. They are
  participant-authored prose and can carry incidental identifying detail.
- Gender identity, religiosity, parental status, household and mental-health
  diagnosis history — **dropped**. These are sensitive personal characteristics
  with small cells in some countries, and none is used in the analyses.

Check this against the consent for each site before circulating the pooled file.

### Known issues in the published baseline

The same checks a contributed site gets are run over the baseline at build time
and stored in `baseline_reference$issues`. At the time of writing:

- **`mhproblems` is coded inconsistently across sites.** The codebook says
  1 = Yes / 0 = No, but AUS, KOR and POL contain only 1s and 2s (1 = Yes /
  2 = No), and GBR contains all three values across its two sites. Roughly 2,000
  participants. `mhproblems` is not in any published model, so published results
  are unaffected, but any descriptive breakdown of diagnostic history will be
  wrong, and this needs resolving before the pooled file is shared. Left
  uncorrected deliberately: the fix is a judgement about each site's original
  instrument, not something this pipeline should guess.
- **`substuse_drugs` has 186 zeros** where the codebook range is 1–6. This
  variable *is* used, as `substusez`.
- Two `edu` values above 40 years and one `sleephrs` of 88; both handled by
  the free-text parsers (`parse_text_number()`, `clean_edu_years()`), which
  contributed sites now also pass through at harmonisation.

### Reproducibility

```r
install.packages("renv")
renv::restore(lockfile = "engine/renv.lock")
```

```bash
Rscript engine/tests.R          # regression checks
Rscript engine/make_lockfile.R  # refresh renv.lock
```

`engine/tests.R` runs from inside this folder or from the folder containing it.

---

## What is not here

The differential item functioning (D-IRT) stage, the 500-iteration downsampling
bootstrap, and the word cloud and word network analyses are not part of this
pipeline. The word analyses need the free-text responses, which the pooled file
does not carry.

---

## Layout

```
LivingAnalysisTool/              <- rename this folder to anything you like
├── RUN_ME.R                     <- the only script you edit and run
├── README.md                    <- this file
├── REPORTS/                     <- your two reports appear here
│   ├── report_scores_<SITE>.html
│   ├── report_network_<SITE>.html
│   └── tables/                  <- every table, as CSV
└── engine/                      <- everything else; you never need to open it
    ├── R/                       the pipeline
    ├── reports/                 the report templates
    ├── data/                    the de-identified pooled baseline
    ├── docs/                    REDCap codebook and formatting guide
    ├── examples/                the worked example
    ├── setup.R                  installs packages
    ├── tests.R                  regression checks
    ├── make_lockfile.R
    └── renv.lock
```

The example's 420 participants are simulated (`engine/examples/make_example.R`:
a Gaussian copula with the baseline's correlations and each variable's baseline
distribution), not drawn from the baseline, so none of them also appears among
"all other sites". The example contains an R-GPTS on the wrong range, un-flipped reverse-worded BRS
items, a BTQ exported as 1/2, a WHO-5 coded backwards, and `-99` missing codes.
All five are caught, each with the correct fix. `RUN_ME.R` ships with those
fixes applied, so an unedited run shows what a clean result looks like; delete
them from `transform` and re-run to see the checks fire.

---

## Relationship to the original scripts

Each part of the pipeline corresponds to a step in the published analysis:

| Original | Here |
|---|---|
| Per-site hand-written cleaning blocks | `engine/R/harmonise.R`, driven by the `SITE` list |
| `handle_missing()`, `clean_edu_years()` | ported into `engine/R/derive.R` |
| The bind step's derived variables | `derive_variables()` |
| Straight-line responder flag | `straight_line_flag()`, ported verbatim |
| `my_nodes` / `my_nodes_spl`, `var_names` | `engine/R/variables.R`, selectable |
| Residualise → `estimateNetwork` → `centrality` | `engine/R/network.R` |
| Hard-coded 14-colour country palette | `icpr_palette()`, stretches to any number |

The baseline's z-score columns are computed on the analysis sample, so the
baseline and new sites share one metric. They correlate r = 1.000 with the
published z-scores, so every standardised inference is the same.
