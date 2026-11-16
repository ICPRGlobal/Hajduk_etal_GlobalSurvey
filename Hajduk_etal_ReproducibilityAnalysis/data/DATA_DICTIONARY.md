# Data dictionary — `data/ICPRData_Clean.csv`

Analysis dataset for *"Mapping paranoia across societies: a harmonized multinational
study of paranoid thoughts and their psychosocial correlates"*.

This document describes the columns **as the analysis code consumes them**.

| | |
|---|---|
| Rows | 15,372 (one per participant) |
| Columns | 113 — an unnamed `write.csv` row-index plus 112 named |
| Countries | 12 (AUS, CAN, CHE, CHN, DEU, GBR, HRV, JPN, KOR, POL, SVK, USA) |
| Consumed by | `analysis/ICPR_global_analysis.r` (which sources `R/utils.r`) |
| Loaded as | `read.csv('data/ICPRData_Clean.csv') %>% dplyr::select(-1)` — the `-1` drops the unnamed index |

**Already applied upstream (site-level cleaning, not included in this repository):**
rows with >30% item missingness dropped; remaining gaps imputed per site with `mice`
(5 imputations, `pmm`); near-straight-line R-GPTS responders removed
removed; `age_num < 100`.

**De-identification for public release:** `participant_id` has been replaced by an
arbitrary code (`ICPR_00001`, …). The recoding is one-to-one on the original IDs, so
IDs that were duplicated in the source remain duplicated, and every result —
including the `n_distinct(participant_id)` denominator in §5.2 — is unchanged.
Survey `start_date` / `end_date` were removed. All other values are identical to the
analysis file used for the manuscript.

---

## How to read the "Used in" column

Section numbers refer to the headers in `analysis/ICPR_global_analysis.r`:

| § | Section |
|---|---|
| 1 | Figure 1A. Participating sites |
| 2.1 / 2.2 / 2.3 | Reliability / Factor structure / Item network (Figure 2C, 2B, 2E) |
| 3.1 / 3.2 / 3.3 / 3.4 | Distributions / REF~PER / Endorsement bias / Demographics (Figure 2A, 2D) |
| 4.1 / 4.2 / 4.3 / 4.4 | Whole-sample network / Bootstrap / REF-PER split / Country networks (Figure 3) |
| 5.1 / 5.2 | Word frequency / Word co-occurrence networks |
| 6 | Supplementary demographic splines (Figures S1–S3) |

48 of the 112 columns are read by the analysis. The other 64 are the raw items,
sum scores and raw demographics those 48 are derived from. They are kept so the
scored variables can be checked, and are listed below. Every other column of the
harmonised file was removed (see [Columns not released](#columns-not-released)).

---

## Identifiers and grouping

| Column | Type | Values | Used in | Notes |
|---|---|---|---|---|
| `participant_id` | chr | 11,853 distinct over 15,372 rows | 5.2 | Anonymised code. **Not unique.** IDs repeat across and within sites (inherited from the source data) — see [Gotchas](#gotchas). |
| `country` | chr | 12 ISO-A3 codes | 1, 2.1–2.3, 3.1–3.4, 4.1–4.4, 5.1, 5.2, 6 | The grouping variable for every random effect, every per-country network, and every down-sampling stratum. |
| `state` | chr | 17 values (US states plus `CHN-HKG`, `CHN-MAC`) | 1 | Sub-national site label. Feeds `included_states` for the US map; §2.3 defensively de-selects it. |
| `data_pop` | chr | `General Population` (13,162), `Undergraduate Students` (1,708), `School Staff` (502) | 2.3, 3.4, 4.1, 4.4 | Nuisance covariate (`DATAP`); residualised out before every network estimation. |
| `RGPTS_only` | int | 0 (11,593), 1 (3,779) | 3.4, 4.1, 4.2, 4.4, 6 | `1` = site administered the R-GPTS only. **`filter(RGPTS_only == 0)` defines the n = 11,593 psychosocial sub-sample** reported in Results §4. |

## R-GPTS items

Revised Green et al. Paranoid Thought Scales. All 18 items are integer 0–4
(`0` = Not at all … `4` = Totally), complete (0 missing).

| Columns | Subscale | Code label | Used in |
|---|---|---|---|
| `ref1`–`ref8` | Ideas of Reference | `R1`–`R8` | 2.1, 2.2, 2.3 |
| `per1`–`per10` | Persecutory Ideation | `P1`–`P10` | 2.1, 2.2, 2.3 |

The code addresses these three ways: by range (`dplyr::select(ref1:ref8)` in §2.1),
by explicit name in the `lavaan` syntax (§2.2), and through the
`rgpts_nodes` / `item_names` vectors defined near the top of the script (§2.3).

## Scored paranoia variables

| Column | Type | Range | Missing | Derivation | Used in |
|---|---|---|---|---|---|
| `refSum` | int | 0–32 | 0 | `rowSums(ref1:ref8)` | 3.1, 3.3 |
| `perSum` | int | 0–40 | 0 | `rowSums(per1:per10)` | 3.1, 3.3 |
| `refz` | num | −1.01–3.42 | 0 | `scale(refSum)`, whole-sample | 3.2, 3.3, 4.1 |
| `perz` | num | −0.71–3.99 | 0 | `scale(perSum)`, whole-sample | 3.2, 3.3, 4.1 |
| `parz` | num | −0.90–3.95 | 0 | `scale(perSum + refSum)` | 3.4, 4.1, 6 |

`parz` is the outcome in every demographic model and the `PAR` node in the main
network; `refz`/`perz` become the `REF`/`PER` nodes in the split network (§4.3).
Scaling is over the **pooled** sample, not within country.

## Psychosocial network nodes

Each is a whole-sample z-score of a scale total. These are the `my_nodes` /
`my_nodes_spl` vectors; `var_names` supplies the three-letter node labels used in
Figure 3 and throughout the Results text.

| Column | Node | Instrument | Range | Missing | Used in |
|---|---|---|---|---|---|
| `parz` | `PAR` | R-GPTS total | −0.90–3.95 | 0 | 4.1, 4.2, 4.4 |
| `refz` / `perz` | `REF` / `PER` | R-GPTS subscales | see above | 0 | 4.3 |
| `bfnez` | `FNE` | Brief Fear of Negative Evaluation (8 items, 1–5) | −1.52–2.20 | 2,987 | 4.1, 4.2, 4.4 |
| `btqz` | `TRM` | Brief Trauma Questionnaire (10 items, yes/no) | −0.81–4.82 | 2,988 | 4.1, 4.2, 4.4 |
| `sfqz` | `SFQ` | Social Functioning Questionnaire (8 items, 0–3) | −1.85–3.81 | 2,987 | 4.1, 4.2, 4.4 |
| `lonz` | `LON` | UCLA 3-item Loneliness (1–3) | −1.16–2.09 | 2,987 | 4.1, 4.2, 4.4 |
| `whoz` | `WHO` | WHO-5 Well-Being Index (5 items, 0–5) | −2.40–2.06 | 2,987 | 4.1, 4.2, 4.4 |
| `brsz` | `RES` | Brief Resilience Scale (6 items, recoded 0–4) | −2.55–2.28 | 2,987 | 4.1, 4.2, 4.4 |
| `ladderz` | `LAD` | MacArthur subjective social ladder (0–10) | −3.04–2.28 | 3,779 | 4.1, 4.2, 4.4 |
| `sleepqualz` | `SLP` | Sleep quality, **reversed** so high = better | −1.84–2.10 | 3,779 | 4.1, 4.2, 4.4 |
| `r_shipz` | `RSP` | `scale(friendSum + familySum)` — quality of close relationships | −2.19–2.76 | 2,987 | 4.1, 4.2, 4.4 |
| `physhealthz` | `PYH` | Physical health, **reversed** so high = better | −2.32–1.84 | 3,779 | 4.1, 4.2, 4.4 |
| `menthealthz` | `MNH` | Mental health, **reversed** so high = better | −2.02–1.79 | 3,779 | 4.1, 4.2, 4.4 |
| `substusez` | `SUB` | Non-prescribed substance use, past 2 weeks (1–5) | −1.73–5.55 | 3,779 | 3.4, 4.1, 4.2, 4.4, 6 |
| `minority` | `MIN` | Minority status, `0` = No / `1` = Yes | 0–1 | 3,792 | 3.4, 4.1, 4.2, 4.4 |

`MIN` enters the network **unscaled**, as a raw 0/1 indicator — the only node that does.

> **Direction warning.** `SFQ` is scored so **higher = worse** social function
> (the Figure 3A caption says so), while `PYH`, `MNH`, `SLP` and `WHO` were reversed
> during cleaning so **higher = better**. Signs of edges touching `SFQ` therefore read
> opposite to the rest of the health cluster. The `*_rev` columns hold the pre-z
> reversed scores: `phys_rev`, `ment_rev`, `sleepqual_rev`, each `(5 + 1) - x - 1`.

## Demographic covariates

Residualised out of every node before network estimation, and entered as fixed
effects in the §3.4 models.

| Column | Type | Range | Missing | Derivation | Used in |
|---|---|---|---|---|---|
| `age_num` | int | 18–90 | 0 | digits parsed out of free-text `age` | 2.3, 4.1, 4.4 |
| `agez` | num | −1.35–2.96 | 0 | `scale(age_num)` | 3.4, 6 |
| `edu_num` | num | 0–34 | 3,805 | years of formal education | 4.1, 4.4 |
| `eduz` | num | −4.31–5.76 | 3,805 | `scale(edu_num)` | 3.4, 6 |
| `sex` | int | 1, 2 | 113 | sex at birth; codebook `3` (prefer not to say) and `4` (other) set to `NA` | 2.3, 3.4, 4.1, 4.3, 4.4 |
| `urbanz` | num | −0.98–2.52 | 4,240 | `scale(urban)`; `urban` = 1 large city … 5 rural. Not collected in Australia | Table 2 (`urban`) only |

`sex` is used as a **numeric** covariate, not a factor. Urbanicity is reported descriptively
in Table 2 only. Gender identity (`gender`) is reported in Table 2 of
the manuscript but is not included in this public dataset because some country-level cells are
very small; the script leaves those Table 2 columns empty.

## Free-text

| Column | Type | Missing | Used in | Notes |
|---|---|---|---|---|
| `par_assoc` | chr | 8,390 | 5.1, 5.2 | Five words each participant freely associated with "paranoia", undefined. Mixed-language; translated via `translate_word()` in `utils.r` with a `google_translate()` fallback (only reached for words absent from the built-in dictionary; none are, for this dataset). Non-empty for 10 countries only — HRV and JPN have none. |

---

## Source columns retained but not read by the analysis

The analysis never reads these directly, but every one feeds a column it does use.

**Questionnaire items → sum score → z-score (network node)**

| Items | Sum | z-score |
|---|---|---|
| `bfne1`–`bfne8` | `bfneSum` | `bfnez` |
| `btq1`–`btq10` | `btqSum` | `btqz` |
| `sfq1`–`sfq8` | `sfqSum` | `sfqz` |
| `lon1`–`lon3` | `lonSum` | `lonz` |
| `who1`–`who5` | `whoSum` | `whoz` |
| `brs1`–`brs6` | `brsSum` | `brsz` |
| `FRI_SEEorHEAR`, `FRI_ATEASE`, `FRI_FEELCLOSE` | `friendSum` | `r_shipz` (with `familySum`) |
| `FAM_SEEorHEAR`, `FAM_ATEASE`, `FAM_FEELCLOSE` | `familySum` | `r_shipz` (with `friendSum`) |

**Raw demographics → (reversed) score → z-score**

| Raw | Intermediate | z-score |
|---|---|---|
| `age` (free text) | `age_num` | `agez` |
| `edu` (free text) | `edu_num` | `eduz` |
| `urban` | | `urbanz` |
| `ladder` | | `ladderz` |
| `physhealth` | `phys_rev` | `physhealthz` |
| `menthealth` | `ment_rev` | `menthealthz` |
| | `sleepqual_rev` | `sleepqualz` (raw `sleepqual` not released) |
| `substuse_drugs` | | `substusez` |

> All z-scores were computed on the pooled sample *before* the final exclusions
> (straight-line responders, `age_num >= 100`). Re-scaling a source column in this file
> therefore gives values that differ slightly (≈0.1–3%) from the stored z-score. The
> analysis uses the stored z-scores.

**Quality control and provenance:** `ref_top_count`, `ref_top_value`, `per_top_count`,
  `per_top_value`, `straight_line_flag`, `missing`, `site`, `university`,
  `data_source`, `data_collection`, `start_date`, `end_date`.

