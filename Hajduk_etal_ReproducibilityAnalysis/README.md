# Mapping paranoia across societies — analysis code and data

Code and data to reproduce the analyses in:

> Hajdúk, M., Park, S., … Pinkham, A. E.\*, & Barnby, J. M.\* (2026). *Mapping paranoia
> across societies: a harmonized multinational study of paranoid thoughts and their
> psychosocial correlates.* International Consortium on Paranoia Research (ICPR).
> \*Co-senior authors.

The data are the harmonised R-GPTS and psychosocial survey responses from 12 countries
(15,372 participants; 11,593 with the full psychosocial battery). Site-level
cleaning and harmonisation are not part of this repository. The analysis starts from
the cleaned, imputed, de-identified dataset in `data/`.

## Repository layout

```
.
├── analysis/
│   └── ICPR_global_analysis.r    # single script reproducing every reported result
├── R/
│   └── utils.r                   # helper functions + translation dictionary for free-text words
├── data/
│   ├── ICPRData_Clean.csv        # analysis dataset (one row per participant)
│   └── DATA_DICTIONARY.md        # column definitions, derivations and caveats
├── outputs/
│   ├── downsample_results.rds    # cached 500-iteration down-sampled network bootstrap
│   ├── Table2_country_demographics.csv       # written by the script (Table 2)
│   └── TableS3_ref_vs_per_by_country.csv     # written by the script (Table S3)
├── install_packages.R            # installs required R packages
└── ICPR_Paranoia_Reproducibility.Rproj
```

## Running the analysis

Requirements: R ≥ 4.3 (the manuscript used R 4.3.3 on macOS).

```bash
Rscript install_packages.R
```

```bash
Rscript analysis/ICPR_global_analysis.r
```

All paths are relative to this folder (`Hajduk_etal_ReproducibilityAnalysis/`), so run from here (or open the
`.Rproj` in RStudio and step through the script section by section, which is the
easier way to look at the figures).

**Down-sampled bootstrap (Section 4.2).** The 500-iteration bootstrap takes several
hours, so its results are cached in `outputs/downsample_results.rds` and loaded
automatically. To re-run it from scratch (seed 4233, parallelised with `future`),
delete that file. The script will regenerate and re-cache it.

**Free-association translation (Section 5).** Non-English words are translated with a
fixed dictionary in `R/utils.r`, so no internet connection is needed. An online
fallback (`polyglotr::google_translate`) is only called for words missing from the
dictionary.

## Manuscript → code map

Section numbers refer to the headers in `analysis/ICPR_global_analysis.r`.

| Manuscript | Section |
|---|---|
| Table 2 — participant counts and demographics by country | Sample description |
| Figure 1A — participating sites map | 1 |
| Reliability (alpha, omega); Figure 2C; Table S2 | 2.1 |
| One- vs two-factor CFA; Figure 2B | 2.2 |
| R-GPTS item network, expected influence, small-world index; Figure 2E; Figures S5, S6 | 2.3 |
| Raw REF/PER distributions; Figure 2A; Table S1 | 3.1 |
| REF ~ PER random-slope association | 3.2 |
| Relative endorsement of REF vs PER; Table S3 | 3.3 |
| Demographic mixed models (Methods Eqs. 1–2); Table 1; Figure 2D; Figure S10 | 3.4 |
| Psychosocial network, whole sample | 4.1 |
| Down-sampled bootstrap network; Figures 3A, 3B; Figure S7 | 4.2 |
| REF/PER split network; Figure 3C; Figures S4, S8 | 4.3 |
| Country-wise networks (Figure 3B nested panels) | 4.4 |
| Word frequency of free associations with "paranoia" | 5.1 |
| Word co-occurrence networks; Figure S9 | 5.2 |
| Country-level demographic splines; Figures S1–S3 | 6 |

Figures are produced as ggplot2 / qgraph objects and were annotated in Adobe Illustrator
for publication, so the raw output differs cosmetically from the published figures.

## Data

`data/ICPRData_Clean.csv` is the harmonised, cleaned and imputed dataset:

- Participants with ≥30% missing data were removed.
- Remaining missing values were imputed per site with `mice` (5 imputations, predictive mean matching).
- Straight-line R-GPTS responders were removed.

Rows with `RGPTS_only == 1` (n = 3,779) come from samples that completed the
R-GPTS only. They are used only in the R-GPTS analyses (Sections 2–3.3):

| Source | Countries | n |
|---|---|---|
| Prior R-GPTS data (Schlier et al., 2024) | GBR 509, USA 528, AUS 497, DEU 512, CHN (Hong Kong) 439 | 2,485 |
| Hamburg site (R-GPTS only) | DEU | 792 |
| Prior GPTS data from Swiss school staff (Bianchi & Verkuilen, 2021), scored as the R-GPTS (`data_pop == "School Staff"`) | CHE | 502 |

For public release, participant identifiers were replaced with arbitrary codes and
survey timestamps were removed. Results are unaffected. See
[`data/DATA_DICTIONARY.md`](data/DATA_DICTIONARY.md) for every column, how it was
derived, and known caveats.

## Notes on reproducibility

- The script runs end-to-end with `Rscript` (about 10 minutes using the cached bootstrap).
  It needs a UTF-8 locale for the free-text dictionary to match non-English words.
  It switches to `en_US.UTF-8` itself if needed, and stops with a message if it can't.
- Section 2.3 uses surrogate residuals (`sure::resids`) and `qgraph::smallworldness`,
  which are stochastic. With `set.seed(100)` the output is deterministic, but the
  item-network edge weights and EI can differ from the manuscript in the second
  decimal place (e.g. P1–R7 = 0.14 vs 0.15 reported).
- Expected warnings include Heywood cases in `psych::omega` and a non-positive-definite
  vcov for the one-factor CFA in HRV. Neither affects the reported values.

## Citation

Please cite the paper above if you use this code or data.

## Contact

Joseph M. Barnby — joseph.barnby@kcl.ac.uk
