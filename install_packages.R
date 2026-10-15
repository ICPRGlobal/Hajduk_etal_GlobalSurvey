# Installs the R packages used by analysis/ICPR_global_analysis.r.
# Versions in comments are those used to produce the manuscript (R 4.3.3).

cran <- c(
  'MASS',            # 7.3-60.0.1
  'tidyverse',       # 2.0.0 (ggplot2 4.0.0, dplyr, purrr 1.0.4, ...)
  'ggridges',        # 0.5.6
  'psych',           # 2.5.6
  'broom',           # 1.0.8
  'patchwork',       # 1.3.1
  'lavaan',          # 0.6-19
  'bootnet',         # 1.6
  'qgraph',          # 1.9.8
  'networktools',    # 1.6.0
  'EGAnet',          # 2.3.0
  'sure',            # 0.2.0
  'rnaturalearth',   # 1.0.1
  'rnaturalearthdata', # 1.0.0
  'sf',              # 1.0-21
  'see',             # 0.11.0
  'future',          # 1.40.0
  'future.apply',    # 1.11.3
  'effectsize',      # 1.0.1
  'performance',     # 0.15.0
  'lme4',            # 1.1-37
  'lmerTest',        # 3.1-3
  'ggcorrplot',      # 0.1.4.1
  'reshape2',        # 1.4.4
  'tidytext',        # 0.4.2
  'ggwordcloud',     # 0.6.2
  'polyglotr',       # 1.6.1
  'widyr',           # 0.1.5
  'tidygraph',       # 1.3.1
  'ggraph',          # 2.2.1
  'ggeffects',       # 2.3.0
  'marginaleffects'  # 0.28.0
)

missing <- setdiff(cran, rownames(installed.packages()))
if (length(missing)) install.packages(missing)

# ne_states() in Section 1 needs the high-resolution Natural Earth data,
# which is not on CRAN.
if (!requireNamespace('rnaturalearthhires', quietly = TRUE)) {
  install.packages('rnaturalearthhires',
                   repos = 'https://ropensci.r-universe.dev', type = 'source')
}
