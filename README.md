# Mapping paranoia across societies — code, data and living analysis tool

Materials for:

> Hajdúk, M., Park, S., … Pinkham, A. E.\*, & Barnby, J. M.\* (2026). *Mapping paranoia
> across societies: a harmonized multinational study of paranoid thoughts and their
> psychosocial correlates.* International Consortium on Paranoia Research (ICPR).
> \*Co-senior authors.

This repository has two self-contained parts. Each has its own README.

| Folder | What it is |
|---|---|
| [`Hajduk_etal_ReproducibilityAnalysis/`](Hajduk_etal_ReproducibilityAnalysis/) | The analysis code and de-identified data that reproduce every result in the paper. Run `analysis/ICPR_global_analysis.r` from inside that folder. |
| [`LivingAnalysisTool/`](LivingAnalysisTool/) | A tool for adding a new site's data: it checks and harmonises the data, then compares the site with the twelve published countries in two reports. Run `RUN_ME.R` from inside that folder. |

Both need R (≥ 4.3); the Living Analysis Tool also needs Quarto.

## Contact

Joseph M. Barnby — joseph.barnby@kcl.ac.uk
