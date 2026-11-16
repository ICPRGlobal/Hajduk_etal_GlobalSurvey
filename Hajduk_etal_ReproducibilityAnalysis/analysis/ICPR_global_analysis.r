# CC JM Barnby 2026

# ICPR Global Paranoia Analysis --------------------------------------------
#
# Reproduces every result reported in
# "Mapping paranoia across societies: a harmonized multinational study of
#  paranoid thoughts and their psychosocial correlates".
#
# Section map (manuscript -> code):
#   0  Table 2                            Sample description / demographics
#   1  Figure 1A                          Participating sites
#   2  Structure and Characteristics of Paranoia via the RGPTS
#        2.1 Reliability                  Figure 2C
#        2.2 Factor structure             Figure 2B
#        2.3 R-GPTS item network / SWI    Figure 2E
#   3  Ideas of Reference and Persecutory Ideation vary in magnitude
#        3.1 Raw distributions            Figure 2A, Table S1
#        3.2 REF ~ PER association
#        3.3 Relative endorsement bias    Table S3
#        3.4 Demographic associations     Table 1, Figure 2D, Figure S10
#        3.5 Figure 2 assembly
#   4  Psychosocial Correlates of Paranoia
#        4.1 Whole-sample network
#        4.2 Down-sampled bootstrap       Figures 3A, 3B
#        4.3 REF / PER split network      Figure 3C
#        4.4 Country-wise networks        Figure 3B nested panels
#   5  Linguistic associations with 'paranoia'
#   6  Supplementary Figures S1-S3        Demographic splines
#
# Run from the Hajduk_etal_ReproducibilityAnalysis folder, e.g.  Rscript analysis/ICPR_global_analysis.r

# Libraries ----------------------------------------------------------------

library(MASS)
library(tidyverse)
library(ggridges)
library(psych)
library(stats)
library(broom)
library(patchwork)
library(lavaan)
library(bootnet)
library(qgraph)
library(rnaturalearth)
library(sf)
library(see)
library(purrr)
library(future.apply)
library(effectsize)
library(performance)

# The free-text translation dictionary in R/utils.r (Section 5) only matches
# non-English words under a UTF-8 locale.
if (!isTRUE(l10n_info()$`UTF-8`)) invisible(Sys.setlocale('LC_CTYPE', 'en_US.UTF-8'))
if (!isTRUE(l10n_info()$`UTF-8`)) stop('Please run this script in a UTF-8 locale.')

source('R/utils.r', encoding = 'UTF-8')

# Data ---------------------------------------------------------------------

# data/ICPRData_Clean.csv is the harmonised, site-cleaned, imputed dataset
# (straight-line responders removed), de-identified for public release.
# See data/DATA_DICTIONARY.md. Run this script from the Hajduk_etal_ReproducibilityAnalysis folder.

all_site_data <- read.csv('data/ICPRData_Clean.csv') %>% dplyr::select(-1)

# Shared constants ---------------------------------------------------------

item_names  <- c(paste0("R", 1:8), paste0("P", 1:10))
rgpts_nodes <- c(paste0("ref", 1:8), paste0("per", 1:10))

colours_site_ref = c(
  'black', '#012929', '#002529',
  '#00383D', '#005E66', '#00707A', '#00838F', '#0096A3',
  '#00A8B8', '#00CEE0', '#0AEBFF', '#5CF1FF', '#99F7FF',
  'white'
)

colours_site_per = c(
  'black', '#290410', '#290400',
  '#3D0500', '#660800', '#7A0A00', '#8F0C00', '#A30D00',
  '#B81000', '#E01200', '#FF1E0A', '#FF6A5C', '#FFA199',
  'white'
)

# Sample description -------------------------------------------------------

nrow(all_site_data)
n_distinct(all_site_data$country)
all_site_data %>% count(country)

## Table 2. Participant counts and demographics by country ----------------
# N_RGPTS : Sections 2-3 (reliability, CFA, REF/PER models); includes the
#           prior R-GPTS-only samples (RGPTS_only == 1).
# N_psych : participants with the full psychosocial battery (RGPTS_only == 0);
#           Sections 3.4 and 4.
# Demographics use all available data in each country's full sample.
# Education, gender identity and urbanicity were not collected in the
# R-GPTS-only samples; urbanicity was not collected in Australia.
# Gender identity is not included in the public dataset (small cells), so
# those two columns are NA here; the published values come from the full data.
# sex:    1 = male, 2 = female.
# gender: 1 = gender same as sex at birth, 2 = different, 3 = prefer not to say.
# urban:  1 = large city, 2 = suburb, 3 = small city, 4 = town/village, 5 = rural.

country_labels <- c(AUS = 'Australia', CAN = 'Canada', CHE = 'Switzerland',
                    CHN = 'China', DEU = 'Germany', GBR = 'UK', HRV = 'Croatia',
                    JPN = 'Japan', KOR = 'South Korea', POL = 'Poland',
                    SVK = 'Slovakia', USA = 'USA')

m_sd <- function(x) sprintf('%.2f (%.2f)', mean(x, na.rm = TRUE), sd(x, na.rm = TRUE))
n_pct <- function(x, val) {
  ok <- !is.na(x)
  if (!any(ok)) return('-')
  sprintf('%d (%.1f%%)', sum(x[ok] == val), 100 * mean(x[ok] == val))
}

table2_summ <- function(dat) {
  if (!'gender' %in% names(dat)) dat$gender <- NA_real_
  dat %>%
    summarise(
      N_RGPTS     = n(),
      N_psych     = sum(RGPTS_only == 0),
      Age         = m_sd(age_num),
      Education   = m_sd(edu_num),
      Female      = n_pct(sex, 2),
      Gender_diff = if (all(is.na(gender))) NA_character_ else n_pct(gender, 2),
      Gender_pnts = if (all(is.na(gender))) NA_character_ else n_pct(gender, 3),  # Table 2 footnote
      Urbanicity  = if (all(is.na(urban))) '-' else m_sd(urban)
    )
}

table2 <- bind_rows(
  all_site_data %>%
    group_by(country) %>%
    table2_summ() %>%
    mutate(country = country_labels[country]) %>%
    arrange(country),
  all_site_data %>% table2_summ() %>% mutate(country = 'Total')
)

table2
write.csv(table2, 'outputs/Table2_country_demographics.csv', row.names = FALSE)

# 1. Figure 1A. Participating sites ========================================

included_countries <- c(unique(all_site_data$country))
included_states <- c(unique(all_site_data$country))

world <- ne_countries(scale = "medium", returnclass = "sf") %>%
  mutate(is_included = ifelse(iso_a3 %in% included_countries, "Included", "Not Included")) %>%
  filter(continent != "Antarctica")

states <- ne_states(country = "united states of america", returnclass = "sf")

states <- states %>%
  mutate(is_included = ifelse(iso_3166_2 %in% included_states, "Included", "Not Included"))

ggplot() +
  geom_sf(data = world, aes(fill = is_included), color = "white", size = 0.1) +
  #geom_sf(data = states, aes(fill = is_included), color = "white", size = 0.05) +
  scale_fill_manual(values = c("Included" = "steelblue", "Not Included" = "grey90")) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    legend.position = 'none'
  ) +
  coord_sf(crs = "+proj=robin")

ggplot(data = world) +
  geom_sf(aes(fill = is_included)) +
  coord_sf(xlim = c(-25, 45), ylim = c(34, 70), expand = FALSE)+
  scale_fill_manual(values = c("Included" = "steelblue", "Not Included" = "grey90")) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_blank(),
    legend.position = 'none'
  )

ggplot(data = world) +
  geom_sf(data = world, aes(fill = is_included), color = "white", size = 0.1) +
  geom_sf(data = world, aes(fill = is_included), color = "white", size = 0.05) +
  coord_sf(xlim = c(-170, -50), ylim = c(10, 75), expand = FALSE) +
  scale_fill_manual(values = c("Included" = "steelblue", "Not Included" = "grey90")) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_blank(),
    legend.position = 'none'
  )

ggplot(data = world) +
  geom_sf(aes(fill = is_included), color = "white", size = 0.2) +
  coord_sf(xlim = c(70, 150), ylim = c(10, 60), expand = FALSE) +
  scale_fill_manual(values = c("Included" = "steelblue", "Not Included" = "grey90")) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_blank(),
    legend.position = 'none'
  )

# 2. Structure and Characteristics of Paranoia via the RGPTS ===============

## 2.1 Reliability of the R-GPTS (Figure 2C) ------------------------------
# Manuscript: REF omega 0.88-0.95, alpha 0.85-0.94;
#             PER omega 0.91-0.97, alpha 0.89-0.97.

omega_results_ref <- all_site_data %>%
  group_split(country) %>%
  set_names(unique(sort(all_site_data$country))) %>%
  map(~ .x %>%
        dplyr::select(ref1:ref8) %>%
        psych::omega(plot = FALSE))

omega_results_per <- all_site_data %>%
  group_split(country) %>%
  set_names(unique(sort(all_site_data$country))) %>%
  map(~ .x %>%
        dplyr::select(per1:per10) %>%
        psych::omega(plot = FALSE))

omega_summary_df_ref <- imap_dfr(omega_results_ref, ~ {
  .x$omega.group %>%
    slice(1) %>%
    as_tibble() %>% 
    mutate(country = .y,
           omega = as.numeric(.x$omega.tot),
           alpha = as.numeric(.x$alpha),
           type = 'REF') %>% 
    dplyr::select(country, everything())
})

omega_summary_df_per <- imap_dfr(omega_results_per, ~ {
  .x$omega.group %>%
    slice(1) %>%
    as_tibble() %>% 
    mutate(country = .y,
           omega = as.numeric(.x$omega.tot),
           alpha = as.numeric(.x$alpha),
           type = 'PER') %>% 
    dplyr::select(country, everything())
})

summary_om_par <- rbind(omega_summary_df_per, 
                        omega_summary_df_ref)

omega_p <- ggplot(summary_om_par, aes(country, omega, fill = type))+
  #geom_hline(yintercept = c(0.80, 0.90))+
  geom_col(position = 'dodge')+
  labs(y = 'Omega', x = 'Country/State')+
  scale_fill_manual(values = c('steelblue', 'firebrick'))+
  coord_cartesian(ylim = c(0.8, 1))+
  theme_bw(base_size = 15)+
  theme_sub_legend(position = 'none')+
  theme_sub_panel(grid = element_blank())+
  theme_sub_axis_bottom(text = element_text(angle = 45, hjust = 1))
alpha_p <- ggplot(summary_om_par, aes(country, alpha, fill = type))+
  #geom_hline(yintercept = c(0.80, 0.90))+
  geom_col(position = 'dodge')+
  labs(y = 'Alpha', x = 'Country/State')+
  scale_fill_manual(values = c('steelblue', 'firebrick'))+
  coord_cartesian(ylim = c(0.8, 1))+
  theme_bw(base_size = 15)+
  theme_sub_legend(position = 'none')+
  theme_sub_panel(grid = element_blank())+
  theme_sub_axis_bottom(text = element_text(angle = 45, hjust = 1))

cron_al <- omega_p+alpha_p & theme_sub_axis_bottom(title = element_blank(), 
                                                   text = element_text(size = 8))

# Supplementary Table S2
summary_om_par %>%
  dplyr::select(country, type, alpha, omega) %>%
  pivot_wider(names_from = type, values_from = c(alpha, omega)) %>%
  left_join(count(all_site_data, country), by = 'country') %>%
  mutate(across(where(is.numeric) & !n, ~ round(.x, 2)))

# Reported ranges
summary_om_par %>% group_by(type) %>%
  summarise(omega_min = min(omega), omega_max = max(omega),
            alpha_min = min(alpha), alpha_max = max(alpha))

## 2.2 Factor structure of the R-GPTS (Figure 2B) --------------------------
# Manuscript: CFI_F1=0.994, CFI_F2=0.998, t=3.94, p<0.001;
#             TLI_F1=0.993, TLI_F2=0.997, t=3.92, p<0.001;
#             RMSEA_F1=0.075, RMSEA_F2=0.041, t=-5.33, p<0.001.

country_name <- unique(sort(all_site_data$country))

m1_syn <- ' F1 =~ ref1 + ref2 + ref3 + ref4 + ref5 + ref6 + ref7 + ref8 + per1 + per2 + per3 + per4 + per5 + per6 + per7 + per8 + per9 + per10'

m2_syn <- ' F1 =~ ref1 + ref2 + ref3 + ref4 + ref5 + ref6 + ref7 + ref8
            F2 =~ per1 + per2 + per3 + per4 + per5 + per6 + per7 + per8 + per9 + per10'

library(tidyverse)
library(lavaan)

factor_comparison_results <- all_site_data %>%
  dplyr::select(country, all_of(rgpts_nodes)) %>%
  group_by(country) %>%
  nest() %>%
  mutate(

    fit1 = map(data, ~cfa(m1_syn, data = .x, ordered = TRUE)),
    fit2 = map(data, ~cfa(m2_syn, data = .x, ordered = TRUE)),

    combined_metrics = map2(fit1, fit2, function(f1, f2) {
      bind_rows(
        get_metrics(f1, "1-Factor"),
        get_metrics(f2, "2-Factor")
      )
    })
  ) %>%
  dplyr::select(country, combined_metrics) %>%
  unnest(combined_metrics) %>%
  pivot_longer(
    cols = c(CFI, TLI, RMSEA, SRMR), # Add or remove fit metrics here as needed
    names_to = "Metric",
    values_to = "Value"
  )

final_comparison_df <- bind_rows(factor_comparison_results) %>%
  pivot_wider(names_from = 'Metric', values_from = 'Value')

final_comparison_results <- final_comparison_df %>%
  ungroup() %>%
  pivot_longer(
    cols = c(CFI, TLI, RMSEA), 
    names_to = "Metric", 
    values_to = "Value"
  ) %>%
  group_nest(Metric) %>%
  mutate(
    summary_stats = map(data, ~ .x %>%
      group_by(Model) %>%
      summarise(Mean = mean(Value), SD = sd(Value), .groups = "drop") %>%
      pivot_wider(names_from = Model, values_from = c(Mean, SD))
    ),

    t_test_results = map(data, ~ broom::tidy(t.test(Value ~ Model, data = .x)))
  ) %>%
  unnest(c(summary_stats, t_test_results)) %>%
  dplyr::select(-data)

print(final_comparison_results)

cfa_fit <- ggplot(final_comparison_df, aes(x = RMSEA, y = CFI, group = country)) +
  geom_hline(yintercept = 0.90)+
  geom_vline(xintercept = 0.10)+
  geom_line(colour = 'grey')+
  geom_point(aes(color = Model, group = country), size = 4) +
  coord_cartesian(ylim = c(0.98, 1))+
  scale_color_manual(values = c("black", "seagreen")) +
  labs(
    x = "RMSEA",
    y = "Model Fit (CFI)",
    color = "Model"
  ) +
  theme_minimal(base_size = 16)+
  theme_sub_legend(position = c(0.20, 0.25),
                   text = element_text(size = 10),
                   title = element_text(size = 10), 
                   background = element_rect(colour = 'black', fill = NA),
                   margin = margin(2,2,2,2))+
  theme_sub_panel(grid = element_blank())

## 2.3 R-GPTS item network and small-world structure (Figure 2E) -----------
# Manuscript: strongest cross-subscale edge P1-R7 (z = 0.15);
#             highest EI PER1 (1.00) and REF4 (0.98); lowest EI R7 (0.73);
#             Croatia has the lowest small-world index.

set.seed(100)

whole_network_rgpts <- all_site_data %>%
  filter(!is.na(age_num), !is.na(sex)) %>% 
  mutate(across(any_of(rgpts_nodes), ~factor(.x, levels = 0:4, ordered = TRUE))) %>%
  mutate(across(any_of(rgpts_nodes), ~ {
    fit <- polr(.x ~ age_num + sex + data_pop + country, 
                data = cur_data(), 
                method = "logistic", 
                na.action = na.exclude)
    sure::resids(fit, nsim = 1)
  })) %>%
  
  dplyr::select(all_of(rgpts_nodes), -any_of("state")) %>% 
  rename_with(~ item_names, everything()) %>%
  bootnet::estimateNetwork(
    default = 'ggmModSelect',
    corMethod = "cor_auto"
)

whole_network_plot_rgpts <- plot(whole_network_rgpts, 
     layout = "spring", 
     threshold = 0.08)


net_grouped_data_rgpts <- all_site_data %>%
  group_split(country) %>% 
  set_names(unique(sort(all_site_data$country)))

graph_by_state_rgpts <- net_grouped_data_rgpts %>%
  map(~ {
    processed_data <- .x %>%
      filter(!is.na(age_num), !is.na(sex)) %>%
      mutate(across(all_of(rgpts_nodes), ~ factor(.x, levels = 0:4, ordered = TRUE)))
    
    residualized_data <- processed_data %>%
      mutate(across(all_of(rgpts_nodes), ~ {
        fit <- polr(.x ~ age_num + sex, 
                    data = cur_data(), 
                    method = "logistic", 
                    na.action = na.exclude)
        sure::resids(fit, nsim = 1)
      }))
    
    residualized_data %>%
      dplyr::select(all_of(rgpts_nodes)) %>%
      rename_with(~ item_names, everything()) %>%
      bootnet::estimateNetwork(
        default = 'ggmModSelect',
        corMethod = "cor_auto",
        missing = "pairwise"
      )
  })

do = 1
if(do==1){
  
  old_par <- par(no.readonly = TRUE)
  par(mfrow = c(4, 4)) 
  
  lapply(names(graph_by_state_rgpts), function(state_name) {
  
    net_obj_rgpts <- graph_by_state_rgpts[[state_name]]
    
    plot(graph_by_state_rgpts[[state_name]], 
        layout = whole_network_plot_rgpts$layout, 
        title = state_name,               
        labels = TRUE,
        threshold = 0.08,
        vsize = 6)                          
  })
  
  par(old_par)
}

EI_graph_by_state_rgpts       <- graph_by_state_rgpts
EI_graph_by_state_rgpts[[(length(graph_by_state_rgpts)+1)]] <- whole_network_rgpts
names(EI_graph_by_state_rgpts)[(length(graph_by_state_rgpts)+1)] <- 'ALL'

ei_dataframe <- imap_dfr(EI_graph_by_state_rgpts, function(net, state_name) {
  adj_mat <- if(inherits(net, "bootnetResult")) net$graph else net
  ei_results <- networktools::expectedInf(adj_mat, step = 1)
  enframe(ei_results$step1, name = "Var", value = "EI") %>%
    mutate(Country = state_name) # Add the ID column
})

smallworld_results <- map_df(graph_by_state_rgpts, function(net) {
  adj_mat <- if(inherits(net, "bootnetResult")) net$graph else net
  sw <- qgraph::smallworldness(net, B = 500)
  data.frame(
    SmallWorldIndex = sw[1],
    Transitivity = sw[2],
    AvgPathLength = sw[3]
  )
}, .id = "State")

rgpts_EI_sum <- ei_dataframe %>%
  filter(Country == 'ALL') %>%
  arrange(-EI)
ordered_vars_rgpts_ei     <- rgpts_EI_sum$Var
ei_dataframe_p1_EI        <- ei_dataframe %>%
  mutate(Var = factor(Var, levels = rev(ordered_vars_rgpts_ei))) %>%
  arrange(desc(Country == "ALL")) %>%
  group_by(Country) %>%
  mutate(EI = EI/sum(abs(EI)))

ggplot(ei_dataframe_p1_EI, aes(Var, EI, fill = Country))+
  geom_hline(yintercept = 0, linewidth = 0.5)+
  
  geom_line(aes(group = Country, 
                colour = Country, 
                alpha = ifelse(Country == 'ALL', 1, 0.2))) +
   
  geom_point(shape = 21, 
             aes(size = ifelse(Country == 'ALL', 2, 0.5),
                 alpha = ifelse(Country == 'ALL', 1, 0.2))) +
  
  scale_fill_manual(values = colours_site_ref)+
  scale_colour_manual(values = colours_site_ref)+
  scale_alpha_continuous(guide = F, range = c(0.2, 1))+
  scale_size_continuous(guide = F, range = c(1, 2))+
  guides(fill = guide_legend(title.position = "right"))+
  labs(y = 'Standardised EI')+
  coord_flip(ylim = c(0.02, 0.08))+
  theme_modern(base_size = 16)+
  theme_sub_legend(position = 'right', 
                   title = element_blank(), 
                   text = element_text(size = 10))+
  theme_sub_axis_left(title = element_blank())

ei_dataframe_p1_EI %>%
  mutate(Subscale = case_when(
    str_detect(Var, "^R[1-8]") ~ "R",
    str_detect(Var, "^P([1-9]|10)") ~ "P",
    TRUE ~ NA_character_
  )) %>%
  group_by(Country, Subscale) %>%
  slice_max(order_by = EI, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  arrange(EI, Country) %>%
  filter(Country != 'ALL') %>%
  ggplot(.,  aes(Country, EI, fill = Var))+
  geom_col()+
  facet_wrap(~Var, scales = 'free')+
  theme_modern(base_size = 10)+
  theme_sub_legend(position = 'none')+
  theme_sub_axis_bottom(title = element_blank(),
                        text = element_text(angle = 45, hjust = 1))
  
small_world <- ggplot(smallworld_results, aes(SmallWorldIndex, fct_reorder(State, SmallWorldIndex)))+
  geom_col(colour = 'black', fill = 'lightgrey')+
  geom_vline(xintercept = 1)+
  coord_cartesian(xlim = c(0,1.2))+
  scale_x_continuous(expand = c(0,0), n.breaks = 4)+
  labs(y = 'Country', x = 'SWI')+
  theme_bw(base_size = 15)+
  theme_sub_legend(position = 'none')+
  theme_sub_axis_left(title = element_blank())+
  theme_sub_axis_bottom()+
  theme_sub_panel(grid = element_blank())

# Supplementary Figure S6: partial correlation matrix of the item network
ggcorrplot::ggcorrplot(whole_network_rgpts$graph, lab = T, lab_size = 2)

# Reported item-network quantities
whole_network_rgpts$graph['P1', 'R7']
ei_dataframe %>% filter(Country == 'ALL') %>%
  mutate(EI_rel = EI / max(EI)) %>% arrange(-EI_rel)
smallworld_results %>% arrange(SmallWorldIndex)

# 3. Ideas of Reference and Persecutory Ideation vary across societies =====

## 3.1 Raw distributions (Figure 2A) --------------------------------------
# Grey band = mean +/- 1SD of UK general-population norms
# (Freeman et al. 2021: REF 6.77 +/- 5.54; PER 4.52 +/- 6.74).

median_site_data_ref <- all_site_data %>%
  mutate(country = fct_reorder(country, refSum, .fun = median))
  
dist_ref <- ggplot(median_site_data_ref, aes(x = refSum, y = country, fill = country)) +
  annotate("rect", 
           xmin = 6.77-5.54, xmax = 6.77+5.54, 
           ymin = -Inf, ymax = Inf,
           fill = "black", alpha = 0.1) +
    geom_density_ridges(
        jittered_points = TRUE,
        quantile_lines = TRUE, 
        quantiles = 2,           
        point_shape = '|', 
        point_size = 1, 
        point_alpha = 0.5,
        alpha = 0.7, 
        vline_color = "black",
        position = position_points_jitter(width = 0.05, height = 0)
    ) +
    labs(y = '', x = 'Reference') +
    scale_fill_manual(values = colours_site_ref) +
    scale_x_continuous(limits = c(0, max(all_site_data$refSum))) +
    theme_ridges() +
    theme(legend.position = 'none', panel.grid = element_blank())

median_site_data_per <- all_site_data %>%
  mutate(country = fct_reorder(country, perSum, .fun = median))
  
dist_per <- ggplot(median_site_data_per, aes(x = perSum, y = country, fill = country)) +
    annotate("rect", 
           xmin = 0, xmax = 4.52 + 6.74, 
           ymin = -Inf, ymax = Inf,
           fill = "black", alpha = 0.1) + # based on freeman et al., 2021 (r-gpt data)
    geom_density_ridges(
        jittered_points = TRUE,
        quantile_lines = TRUE, 
        quantiles = 2,           
        point_shape = '|', 
        point_size = 1, 
        point_alpha = 0.5,
        alpha = 0.7, 
        vline_color = "black",
        position = position_points_jitter(width = 0.05, height = 0)
    ) +
    labs(y = '', x = 'Persecutory') +
    scale_fill_manual(values = colours_site_per) +
    scale_x_continuous(limits = c(0, max(all_site_data$perSum))) +
    theme_ridges() +
    theme(legend.position = 'none', panel.grid = element_blank())

dist_ref+dist_per

# Supplementary Table S1: descriptives of the REF and PER subscales
all_site_data %>%
  group_by(country) %>%
  summarise(
    N        = n(),
    REF_M    = mean(refSum),        REF_SD   = sd(refSum),
    REF_Skew = psych::skew(refSum), REF_Kurt = psych::kurtosi(refSum),
    PER_M    = mean(perSum),        PER_SD   = sd(perSum),
    PER_Skew = psych::skew(perSum), PER_Kurt = psych::kurtosi(perSum)
  ) %>%
  mutate(across(-c(country, N), ~ round(.x, 2)))

## 3.2 Association between REF and PER -------------------------------------
# Manuscript: Coeff = 0.75, t = 24.69, p < 0.001;
#             weakest Switzerland (0.57), strongest China (0.87).

model <- lmerTest::lmer(perz ~ refz + (1 + refz | country), 
                        data = all_site_data)
summary(model)

state_slopes <- coef(model)$country
state_slopes %>% arrange(refz)

## 3.3 Relative endorsement of REF vs PER ----------------------------------
# Manuscript: Coeff = 9.16, t = 12.91, p < 0.001;
#             Japan 3.52, UK 7.35 (smallest); Korea 12.38, Poland 11.50.
#             Full country-level values in Table S3.

per_vs_ref <- all_site_data %>%
  mutate(ref_pct = (refSum / 32) * 100,
         per_pct = (perSum / 40) * 100,
         diff = ref_pct - per_pct)

per_vs_ref_model <- lmerTest::lmer(diff ~ 1 + (1 | country), data = per_vs_ref)

per_vs_ref_model %>%
  coefficients() 

# Supplementary Table S3: country-level REF vs PER endorsement.
# coeff_re            : country-specific estimate from per_vs_ref_model (fixed +
#                       random intercept); these are the values quoted in the text.
# mean_diff, t, df, p : within-country one-sample t-test of diff against 0.
# The 'ALL' row reports the model's fixed intercept (Satterthwaite df).

re_coefs <- coef(per_vs_ref_model)$country %>%
  rownames_to_column("country") %>%
  dplyr::select(country, coeff_re = `(Intercept)`)

country_results <- per_vs_ref %>%
  group_by(country) %>%
  group_modify(~ {
    tt <- t.test(.x$diff, mu = 0)
    tibble(
      n         = nrow(.x),
      ref_m     = mean(.x$refSum), ref_sd = sd(.x$refSum),
      per_m     = mean(.x$perSum), per_sd = sd(.x$perSum),
      mean_diff = unname(tt$estimate),
      t         = unname(tt$statistic),
      df        = unname(tt$parameter),
      p         = tt$p.value
    )
  }) %>%
  ungroup() %>%
  left_join(re_coefs, by = "country") %>%
  arrange(coeff_re)

country_results

overall_re <- summary(per_vs_ref_model)$coefficients
tableS3 <- bind_rows(
  country_results,
  tibble(country   = 'ALL',
         n         = nrow(per_vs_ref),
         ref_m     = mean(per_vs_ref$refSum), ref_sd = sd(per_vs_ref$refSum),
         per_m     = mean(per_vs_ref$perSum), per_sd = sd(per_vs_ref$perSum),
         mean_diff = mean(per_vs_ref$diff),
         coeff_re  = overall_re[1, 'Estimate'],
         t         = overall_re[1, 't value'],
         df        = overall_re[1, 'df'],
         p         = overall_re[1, 'Pr(>|t|)'])
)
write.csv(tableS3, 'outputs/TableS3_ref_vs_per_by_country.csv', row.names = FALSE)

cor_ref_per <- ggplot(all_site_data, aes(x = refz, y = perz)) +
  geom_point(alpha = 0.1, aes(color = country)) + # Raw data points
  geom_smooth(method = "lm", se = FALSE, alpha = 0.5, aes(colour = country), linewidth = 0.3,
              formula = y ~ x + I(x^2)) + 
  geom_smooth(method = "lm", se = FALSE, alpha = 1, colour = 'black', linewidth = 2,
              formula = y ~ x + I(x^2)) + 
  scale_colour_manual(values = colours_site_ref) +
  labs(
       x = "Reference (Z Score)",
       y = "Persecutory (Z Score)")+
  scale_y_continuous(expand = c(0.01,0))+
  scale_x_continuous(expand = c(0.01,0))+
  theme_minimal(base_size = 16) +
  theme_sub_panel(grid = element_blank())+
  theme_sub_legend(position = 'none')

## 3.4 Demographic associations (Table 1, Figure 2D, Figure S10) ----------
# Methods Eq. 1: PAR ~ AGE + EDU + SBU + MIN + SEX + DATAP + (1 | Country).
# Methods Eq. 2: the same model refitted four times with a correlated random
# slope (1 + X_k | Country), X_k in {AGE, EDU, SBU, MIN}.

### Raw Correlations (Figure S10) ----
# Pooled Pearson / point-biserial correlations, complete cases (N = 11,457);
# blank cells are p >= .05 (uncorrected).

cor_vars_demo <- c("refz", "perz", "eduz", "agez", "substusez", "sex", "minority")

cor_dat <- all_site_data %>%
  filter(RGPTS_only == 0) %>%
  dplyr::select(all_of(cor_vars_demo)) %>%
  mutate(across(c(sex, minority), ~ as.numeric(as.factor(.x)) - 1))  # -> 0/1

sapply(cor_dat[c("sex", "minority")], table, useNA = "ifany")

cor_mat <- cor(cor_dat, use = "complete.obs")

round(cor_mat, 2)

# complete cases, as cor() above (works across ggcorrplot versions)
p_mat <- ggcorrplot::cor_pmat(na.omit(cor_dat))

ggcorrplot::ggcorrplot(cor_mat,
           type     = "lower",
           lab      = TRUE,
           lab_size = 3,
           p.mat    = p_mat,
           insig    = "blank",
           colors   = c("#B2182B", "white", "#2166AC"),
           outline.color = "white")

### Fixed-effect model ----

model_expanded_b <- lmerTest::lmer(
  # Methods Eq. 1
  parz ~ agez + eduz + substusez + sex + minority + data_pop +  (1 | country),
  data = all_site_data %>% filter(RGPTS_only==0)
)
summary(model_expanded_b)
r2_nakagawa(model_expanded_b)

### Country-level random slopes ----

model_expanded_age <- lmerTest::lmer(
  parz ~ agez + eduz + substusez + sex + minority + (1 + agez | country),
  data = all_site_data %>% filter(RGPTS_only==0)
)

summary(model_expanded_age)

random_slopes_age <- coef(model_expanded_age)$country %>%
  as.data.frame() %>%
  mutate(country = rownames(.)) %>%
  dplyr::select(country, `(Intercept)`, agez)

age_par_slopes <- ggplot(random_slopes_age, aes(x = fct_reorder(country, agez), y = agez)) +
  #geom_hline(aes(yintercept = agez),
  #           linetype = "dashed", colour = "grey50") +
  geom_col(colour = "black", fill = 'grey') +
  coord_flip() +
  labs(x = "", y = expression(paste(beta, " Age"))) +
  scale_y_continuous(expand = c(0,0.001))+
  theme_minimal(base_size = 16) +
  theme(panel.grid.minor = element_blank())+
  theme_sub_panel(grid.major.x = element_blank())
age_par_slopes

model_expanded_edu <- lmerTest::lmer(
  parz ~ agez + eduz + substusez + sex + minority + (1 + eduz | country),
  data = all_site_data %>% filter(RGPTS_only==0)
)

summary(model_expanded_edu)

random_slopes_edu <- coef(model_expanded_edu)$country %>%
  as.data.frame() %>%
  mutate(country = rownames(.)) %>%
  dplyr::select(country, `(Intercept)`, eduz)

edu_par_slopes <- ggplot(random_slopes_edu, aes(x = fct_reorder(country, eduz), y = eduz)) +
  geom_col(colour = "black", fill = 'grey') +
  coord_flip() +
  labs(x = "", y = expression(paste(beta, " Edu."))) +
  scale_y_continuous(expand = c(0,0.001), n.breaks = 3)+
  theme_minimal(base_size = 16) +
  theme(panel.grid.minor = element_blank())+
  theme_sub_panel(grid.major.x = element_blank())
edu_par_slopes

model_expanded_sb <- lmerTest::lmer(
  parz ~ agez + eduz + substusez + sex + minority + (1 + substusez | country),
  data = all_site_data %>% filter(RGPTS_only==0)
)

random_slopes_sb <- coef(model_expanded_sb)$country %>%
  as.data.frame() %>%
  mutate(country = rownames(.)) %>%
  dplyr::select(country, `(Intercept)`, substusez)

sb_par_slopes <- ggplot(random_slopes_sb, aes(x = fct_reorder(country, substusez), y = substusez)) +
  geom_col(colour = "black", fill = 'grey') +
  coord_flip() +
  labs(x = "", y = expression(paste(beta, " Sub."))) +
  scale_y_continuous(expand = c(0,0.001))+
  theme_minimal(base_size = 16) +
  theme(panel.grid.minor = element_blank())+
  theme_sub_panel(grid.major.x = element_blank())
sb_par_slopes

summary(model_expanded_sb)

model_expanded_min <- lmerTest::lmer(
  parz ~ agez + eduz + substusez + sex + minority + (1 + minority | country),
  data = all_site_data %>% filter(RGPTS_only==0)
)

random_slopes_min <- coef(model_expanded_min)$country %>%
  as.data.frame() %>%
  mutate(country = rownames(.)) %>%
  dplyr::select(country, `(Intercept)`, minority)

min_par_slopes <- ggplot(random_slopes_min, aes(x = fct_reorder(country, minority), y = minority)) +
  geom_col(colour = "black", fill = 'grey') +
  coord_flip() +
  labs(x = "", y = expression(paste(beta, " Min."))) +
  scale_y_continuous(expand = c(0,0.001))+
  theme_minimal(base_size = 16) +
  theme(panel.grid.minor = element_blank())+
  theme_sub_panel(grid.major.x = element_blank())
min_par_slopes

summary(model_expanded_min)

### Country-level slope table (Table 1) ----

random_slope_table <- list(
  Age       = random_slopes_age %>% dplyr::select(country, Age       = agez),
  Education = random_slopes_edu %>% dplyr::select(country, Education = eduz),
  Substance = random_slopes_sb  %>% dplyr::select(country, Substance = substusez),
  Minority  = random_slopes_min %>% dplyr::select(country, Minority  = minority)
) %>%
  purrr::reduce(full_join, by = "country") %>%
  arrange(country) %>%
  bind_rows(tibble(
    country   = 'Fixed effect',
    Age       = lme4::fixef(model_expanded_age)[['agez']],
    Education = lme4::fixef(model_expanded_edu)[['eduz']],
    Substance = lme4::fixef(model_expanded_sb)[['substusez']],
    Minority  = lme4::fixef(model_expanded_min)[['minority']]
  )) %>%
  mutate(across(-country, ~ round(.x, 3)))

random_slope_table

## 3.5 Figure 2 assembly ---------------------------------------------------

plot(whole_network_plot_rgpts)
((dist_ref / dist_per / (age_par_slopes  + min_par_slopes)) | (cfa_fit/cron_al) /(edu_par_slopes + sb_par_slopes)) &
  theme(text = element_text(size = 15))

# 4. Psychosocial Correlates of Paranoia ===================================

## 4.1 Whole-sample association network ------------------------------------
# Manuscript: psychosocial sub-sample total n = 11593.

all_site_data %>% filter(RGPTS_only == 0) %>% nrow()

my_nodes <- c("parz", "bfnez", "btqz", 
              "sfqz", "lonz", "whoz", "brsz", 
              "ladderz", "sleepqualz", 'r_shipz',
              "physhealthz", "menthealthz", 'substusez', 'minority')

var_names <- c('PAR', 'FNE', 'TRM',
               'SFQ', 'LON', 'WHO', 'RES',
               'LAD', 'SLP', 'RSP',
               'PYH', 'MNH', 'SUB', 'MIN')

my_nodes_spl <- c('perz', 'refz', "bfnez", "btqz", 
                  "sfqz", "lonz", "whoz", "brsz", 
                  "ladderz", "sleepqualz", 'r_shipz',
                  "physhealthz", "menthealthz", 'substusez', 'minority')

var_names_spl <- c('PER', 'REF', 'FNE', 'TRM',
                   'SFQ', 'LON', 'WHO', 'RES',
                   'LAD', 'SLP', 'RSP',
                   'PYH', 'MNH', 'SUB', 'MIN')

network_data <- all_site_data %>%
  filter(RGPTS_only==0) %>%
  
  dplyr::select(all_of(my_nodes), age_num, sex, edu_num, data_pop, country) %>% 
  mutate(across(all_of(my_nodes), ~ {
    fit <- lm(.x ~ age_num + sex + edu_num + data_pop + country, na.action = na.exclude)
    residuals(fit)
  })) %>%
  dplyr::select(all_of(my_nodes)) %>%
  rename_with(~ var_names, everything())

whole_network <-  network_data %>%
  
  bootnet::estimateNetwork(
    default = 'ggmModSelect',
    corMethod = "cor_auto", 
    missing = 'pairwise'
  )

plot(whole_network)

# Define the parallel lists
node_list <- list(
  all = my_nodes,
  spl = my_nodes_spl
)

name_list <- list(
  all = var_names,
  spl = var_names_spl
)

# Iterate over both lists simultaneously
communities <- purrr::map2(node_list, name_list, function(current_nodes, current_names) {
  all_site_data %>%
    filter(RGPTS_only == 0) %>%
    dplyr::select(all_of(current_nodes), age_num, sex, edu_num, data_pop, country) %>% 
    mutate(across(all_of(current_nodes), function(col) {
      fit <- lm(col ~ age_num + sex + edu_num + data_pop + country, na.action = na.exclude)
      residuals(fit)
    })) %>%
    dplyr::select(all_of(current_nodes)) %>%
    setNames(current_names) %>%            # Straightforward rename without scoping issues
    EGAnet::EGA(corr = 'cor_auto')
})

community_data  <- as.vector(communities$all$wc)
community_ref   <- community_data 
centrality_data <- centrality(whole_network)
ei_values       <- centrality_data$OutExpectedInfluence
scaled_vsize    <- 5 + ((ei_values - min(ei_values)) / (max(ei_values) - min(ei_values)) * 10)

node_fill_community  <- c('#5C95FF', '#FF4B3E', '#FFBC42') 
node_fill_community  <- node_fill_community[community_data]
node_fill_community  <- ifelse(is.na(node_fill_community), 'white', node_fill_community)

whole_network_plot <- plot(whole_network, 
     color = node_fill_community,  
     layout = "spring", 
     repulsion = 0.2, 
     threshold = 0.1)

## 4.2 Down-sampled bootstrap (Figures 3A, 3B) -----------------------------
# 500 iterations, seed 4233, each country down-sampled to the smallest n.

min_n <- all_site_data %>%
   filter(RGPTS_only==0) %>%
   count(country) %>%
   pull(n) %>%
   min()

n_iterations <- 500

set.seed(4233)

# The bootstrap takes hours; the results used in the manuscript are cached in
# outputs/downsample_results.rds. Delete that file to re-run from scratch.
boot_cache <- 'outputs/downsample_results.rds'
if (file.exists(boot_cache)) {
  results <- readRDS(boot_cache)
} else {
  plan(multisession, workers = max(1, parallel::detectCores() - 1))
  results <- future_lapply(seq_len(n_iterations), run_downsample, future.seed = TRUE)
  saveRDS(results, boot_cache)
}

adj_matrices_list_down     <- lapply(results, `[[`, "adj")
adj_matrices_list_down_spl <- lapply(results, `[[`, "adj_spl")
centrality_list_down       <- lapply(results, `[[`, "cent")
community_list             <- lapply(results, `[[`, "comm")
community_list_spl         <- lapply(results, `[[`, "comm_spl")
community_list             <- community_list[!vapply(community_list, is.null, logical(1))]
community_list_spl         <- community_list_spl[!vapply(community_list_spl, is.null, logical(1))]

### Aggregate loop outcomes ----------------------------------------------

# Weights & community
final_adj_df <- adj_matrices_list_down %>%
  imap_dfr(function(mat, idx) {
    as.data.frame(reshape2::melt(mat)) %>%
      rename(
        Node_X = Var1, 
        Node_Y = Var2, 
        Weight = value
      ) %>%
      mutate(Iteration = idx,
             Node_Pair = paste(Node_X, Node_Y, sep = "_"),)
  })

mean_adj_matrix     <- apply(simplify2array(adj_matrices_list_down), 1:2, mean)
mean_adj_matrix_spl <- apply(simplify2array(adj_matrices_list_down_spl), 1:2, mean)

final_centrality_means_boot <- bind_rows(centrality_list_down) %>%
  group_by(Var) %>%
  summarise(
    Mean_EI = mean(EI, na.rm = TRUE),
    Mean_Strength = mean(Strength, na.rm = TRUE)
  ) %>%
  mutate(Var = factor(Var, levels = colnames(mean_adj_matrix))) %>%
  arrange(Var)

down_ei_values       <- final_centrality_means_boot$Mean_EI
down_scaled_vsize    <- 5 + ((down_ei_values - min(down_ei_values)) / 
                             (max(down_ei_values) - min(down_ei_values)) * 10)
down_node_colors     <- colorRampPalette(c("white", "darkred"))(100)
down_color_indices   <- as.numeric(cut(down_ei_values, breaks = 100))
node_fill_colors     <- down_node_colors[down_color_indices]

n_comm               <- vapply(community_list, function(w) length(unique(w)), integer(1))
mode_n               <- as.integer(names(which.max(table(n_comm))))
table(n_comm)

comm                 <- community_list
aligned              <- sapply(community_list, align_to_ref, ref = community_ref)   # nodes x iterations
rownames(aligned)    <- names(community_list[[1]])

community_mode       <- apply(aligned, 1, function(x) as.integer(names(which.max(table(x)))))
community_stability  <- apply(aligned, 1, function(x) max(table(x)) / length(x))

community_colour     <- community_mode[colnames(mean_adj_matrix)]

node_fill_community  <- c('#050505', '#DDDBF1', '#FFBC42') 
node_fill_community  <- node_fill_community[community_colour]
node_fill_community  <- ifelse(is.na(node_fill_community), 'white', node_fill_community)

### Figure 3A: down-sampled whole network ----

downsample_whole_network_plot <- qgraph(
  mean_adj_matrix,
  layout = 'spring',
  labels = colnames(mean_adj_matrix), 
  color = node_fill_community,  
  theme = "colorblind",               
  edge.labels = FALSE, 
  threshold = 0.1, 
  repulsion = 0.9
)

# Reported edge weights and centrality
ggcorrplot::ggcorrplot(mean_adj_matrix, lab = T, lab_size = 2)
final_centrality_means_boot %>% arrange(-Mean_EI)
final_centrality_means_boot %>% arrange(-Mean_Strength)
round(mean_adj_matrix['PAR', ], 3)

## 4.3 REF / PER split network (Figure 3C) ---------------------------------
# Manuscript: REF ~ FNE (0.22), LON (0.12), SFQ (0.05), LAD (0.04);
#             PER ~ TRM (0.10), SUB (0.08), SFQ (0.07), MIN (0.07).

ggcorrplot::ggcorrplot(mean_adj_matrix_spl, lab = T, lab_size = 2)
round(mean_adj_matrix_spl['REF', ], 3)
round(mean_adj_matrix_spl['PER', ], 3)


mean_adj_matrix_spl_p <- mean_adj_matrix_spl
mean_adj_matrix_spl_p[-1:-2, -1:-2] <- 0
mean_adj_matrix_spl_p[abs(mean_adj_matrix_spl_p)<0.03] <- 0

alpha_trans <- c(255, 255, 255, 255, 255, 255, 0, 0, 255, 0, 0, 0, 0, 255, 255)

layout_spl <- downsample_whole_network_plot$layout
layout_spl[ 2, ] <- c(-0.7, 0.35)
layout_spl[ 3, ] <- c(0.32, 0.72)
layout_spl[ 4, ] <- c(-0.2, 0.1)
layout_spl[ 8, ] <- c(0., 0.15)
layout_spl[10, ] <- c(0.51, -0.9)
layout_spl[14, ] <- c(0.15, 0.45)
layout_spl <- rbind(c(-.3, 0.90), layout_spl)

downsample_whole_network_plot_spl <- qgraph::qgraph(
  mean_adj_matrix_spl_p,
  layout = layout_spl,
  labels = colnames(mean_adj_matrix_spl),
  color = c("black", node_fill_community),  
  theme = "colorblind",               
  edge.labels = FALSE,
  #vTrans = alpha_trans,
  threshold = 0.08
)

## 4.4 Country-wise networks (Figure 3B, nested panels) --------------------

net_grouped_data <- all_site_data %>%
  filter(RGPTS_only==0) %>%
  group_split(country) %>% 
  set_names(unique(sort(all_site_data$country))[c(1:length(unique(all_site_data$country)))])

graph_by_state <- net_grouped_data %>%
  map(~ {
    
    if(length(unique(.x$data_pop))>1){
      use_dat <- .x %>% 
      filter(!is.na(age_num), !is.na(sex), !is.na(edu_num)) %>% 
      dplyr::select(all_of(my_nodes), age_num, sex, edu_num, data_pop) %>% 
      mutate(across(all_of(my_nodes), ~ {
        fit <- lm(.x ~ age_num + sex + edu_num + data_pop, na.action = na.exclude)
        residuals(fit)
      }))  
    } else {
      use_dat <- .x %>% 
      filter(!is.na(age_num), !is.na(sex), !is.na(edu_num)) %>% 
      dplyr::select(all_of(my_nodes), age_num, sex, edu_num) %>% 
      mutate(across(all_of(my_nodes), ~ {
        fit <- lm(.x ~ age_num + sex + edu_num, na.action = na.exclude)
        residuals(fit)
      }))  
    }
      
    use_dat %>%
    dplyr::select(all_of(my_nodes)) %>% 
    rename_with(~ var_names, everything()) %>%
    bootnet::estimateNetwork(
      default = 'ggmModSelect',
      corMethod = "cor_auto", 
      missing = 'pairwise'
    )
      
})

graph_by_state_spl <- net_grouped_data %>%
  map(~ {
    
    if(length(unique(.x$data_pop))>1){
      use_dat <- .x %>% 
      filter(!is.na(age_num), !is.na(sex), !is.na(edu_num)) %>% 
      dplyr::select(all_of(my_nodes_spl), age_num, sex, edu_num, data_pop) %>% 
      mutate(across(all_of(my_nodes_spl), ~ {
        fit <- lm(.x ~ age_num + sex + edu_num + data_pop, na.action = na.exclude)
        residuals(fit)
      }))  
    } else {
      use_dat <- .x %>% 
      filter(!is.na(age_num), !is.na(sex), !is.na(edu_num)) %>% 
      dplyr::select(all_of(my_nodes_spl), age_num, sex, edu_num) %>% 
      mutate(across(all_of(my_nodes_spl), ~ {
        fit <- lm(.x ~ age_num + sex + edu_num, na.action = na.exclude)
        residuals(fit)
      }))  
    }
    use_dat %>%
    dplyr::select(all_of(my_nodes_spl)) %>% 
    rename_with(~ var_names_spl, everything()) %>%
    bootnet::estimateNetwork(
      default = 'ggmModSelect',
      corMethod = "cor_auto", 
      missing = 'pairwise'
    )
      
})

graph_by_state[[length(graph_by_state)+1]] <- mean_adj_matrix
names(graph_by_state)[length(graph_by_state)] <- 'W'
graph_by_state_spl[[length(graph_by_state_spl)+1]] <- mean_adj_matrix_spl
names(graph_by_state_spl)[length(graph_by_state_spl)] <- 'W_spl'

do = 0
if(do==1){
  old_par <- par(no.readonly = TRUE)
  par(mfrow = c(4, 4)) 
  
  lapply(names(graph_by_state), function(state_name) {
  
    net_obj <- graph_by_state[[state_name]]
    centrality_data <- centrality(net_obj)
    ei_values       <- centrality_data$OutExpectedInfluence
    scaled_vsize    <- 5 + ((ei_values - min(ei_values)) / (max(ei_values) - min(ei_values)) * 10)

    node_colors <- colorRampPalette(c("white", "darkred"))(100)
    color_indices <- as.numeric(cut(ei_values, breaks = 100))

    plot(graph_by_state[[state_name]], 
        layout = whole_network_plot$layout, 
        title = state_name,               
        labels = TRUE,
        threshold = 0.1,
        color = node_colors[color_indices],
        vsize = 6)                          
  })
  
  par(old_par)
}

### Centrality & Connections by Country ----

centrality_list <- list()
assoc_list_spl <- list()

#for average list

for(i in 1:length(graph_by_state)){
  
  if(i==length(graph_by_state)){
  centrality_list[[i]] <- data.frame(
    EI = final_centrality_means_boot$Mean_EI,
    Strength = final_centrality_means_boot$Mean_Strength,
    Connection = as.vector(mean_adj_matrix[1,]),
    Var = var_names,
    Country = names(graph_by_state)[i]
  )
  assoc_list_spl[[i]] <- data.frame(
    Connection_R = as.vector(mean_adj_matrix_spl[2,]),
    Connection_P = as.vector(mean_adj_matrix_spl[1,]),
    Var = var_names_spl,
    Country = names(graph_by_state_spl)[i]
  )
  } else {
  centrality_data_c <- centrality(graph_by_state[[i]])
  par_strength_est  <- graph_by_state[[i]]$graph[,1]
  centrality_list[[i]] <- data.frame(
    EI = centrality_data_c$OutExpectedInfluence,
    Strength = centrality_data_c$OutDegree,
    Connection = par_strength_est,
    Var = var_names,
    Country = names(graph_by_state)[i]
  )
  
  spl_strength_est_ref  <- graph_by_state_spl[[i]]$graph[,2]
  spl_strength_est_per  <- graph_by_state_spl[[i]]$graph[,1]
  
  assoc_list_spl[[i]] <- data.frame(
    Connection_R = spl_strength_est_ref,
    Connection_P = spl_strength_est_per,
    Var = var_names_spl,
    Country = names(graph_by_state_spl)[i]
  )
  
  }
}

centrality_df <- do.call(rbind, centrality_list)
assoc_df_spl  <- do.call(rbind, assoc_list_spl)

relative_cent <- centrality_df %>%
  group_by(Country) %>%
  mutate(EI = EI/sum(abs(EI)),
         Strength = Strength/sum(Strength))
  
ggplot(relative_cent %>% filter(Var == 'PAR', Country != 'UW'), 
       aes(fct_reorder(Country, EI), EI, fill = Country))+
  geom_col(position = 'dodge', colour = 'black')+
  scale_y_continuous(expand = c(0,0), breaks = c(0, 0.1, 0.2))+
  labs(x = 'Country', y = 'Std. EI')+
  scale_fill_manual(values = rev(colours_site_ref))+

  theme_modern(base_size = 20)+
  theme_sub_legend(position = 'none')+
  theme_sub_axis_x(title = element_blank(), text = element_text(angle = 45, hjust = 1))+
  theme_sub_axis_y(title = element_blank())+
  theme_sub_panel(background = element_rect(fill = 'transparent'))
#
ggplot(relative_cent %>% filter(Var == 'PAR', Country != 'UW'), 
       aes(fct_reorder(Country, Strength), Strength, fill = Country))+
  geom_col(position = 'dodge', colour = 'black')+
  scale_y_continuous(expand = c(0,0), breaks = c(0, 0.1, 0.2))+
  labs(x = 'Country', y = 'Std. STR')+
  scale_fill_manual(values = rev(colours_site_ref))+

  theme_modern(base_size = 20)+
  theme_sub_legend(position = 'none')+
  theme_sub_axis_x(title = element_blank(), text = element_text(angle = 45, hjust = 1))+
  theme_sub_axis_y(title = element_blank())+
  theme_sub_panel(background = element_rect(fill = 'transparent'))
#

sum_EI_par <- relative_cent %>%
  filter(Country == 'W') %>%
  arrange(-EI)
ordered_vars     <- sum_EI_par$Var
relative_cent_p1_EI <- relative_cent %>%
  mutate(Var = factor(Var, levels = rev(ordered_vars))) %>%
  arrange(desc(Country == "W"))

sum_ST_par <- relative_cent %>%
  filter(Country == 'W') %>%
  arrange(-Strength)
ordered_vars_ST     <- sum_ST_par$Var
relative_cent_p1_ST <- relative_cent %>%
  mutate(Var = factor(Var, levels = rev(ordered_vars_ST))) %>%
  arrange(desc(Country == "W"))

sum_CON_per <- assoc_df_spl %>%
  filter(Country == 'W_spl', !Var %in% c('PER', 'REF')) %>%
  arrange(-Connection_P)
ordered_vars_CON_per     <- sum_CON_per$Var
relative_cent_p1_CON_per <- assoc_df_spl %>%
  filter(!Var %in% c('PER', 'REF')) %>%
  mutate(Var = factor(Var, levels = rev(ordered_vars_CON_per))) %>%
  arrange(desc(Country == "W_spl")) 

sum_CON_ref <- assoc_df_spl %>%
  filter(Country == 'W_spl', !Var %in% c('PER', 'REF')) %>%
  arrange(-Connection_R)
ordered_vars_CON_ref     <- sum_CON_ref$Var
relative_cent_p1_CON_ref <- assoc_df_spl %>%
  filter(!Var %in% c('PER', 'REF')) %>%
  mutate(Var = factor(Var, levels = rev(ordered_vars_CON_ref))) %>%
  arrange(desc(Country == "W_spl")) 

EI_plot <- ggplot(relative_cent_p1_EI %>% filter(Country != 'UW'), aes(Var, EI, fill = Country, colour = Country)) +
  geom_hline(yintercept = 0, linewidth = 0.5) +
  geom_line(aes(group = Country, alpha = ifelse(Country == 'W', 1, 0.2))) +
  geom_point(shape = 21, aes(size = ifelse(Country == 'W', 2, 0.5), alpha = ifelse(Country == 'W', 1, 0.2))) +
  scale_fill_manual(values = rev(colours_site_ref), name = "Country") +
  scale_colour_manual(values = rev(colours_site_ref), name = "Country") +
  scale_alpha_continuous(guide = "none", range = c(0.2, 1)) +
  scale_size_continuous(guide = "none", range = c(1, 2)) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE, title.position = "top"), colour = "none") +
  labs(y = 'Std. EI') +
  coord_flip(ylim = c(min(relative_cent_p1_EI$EI), max(relative_cent_p1_EI$EI))) +
  theme_modern(base_size = 16) +
  theme_sub_legend(position = 'top', justification.top = -0.1, title = element_blank()) +
  theme_sub_axis_left(title = element_blank())

STR_plot <- ggplot(relative_cent_p1_ST %>% filter(Country!='UW'),
                    aes(Var, Strength, fill = Country))+
  geom_hline(yintercept = 0, linewidth = 0.5)+
  
  geom_line(aes(group = Country, 
                colour = Country, 
                alpha = ifelse(Country == 'W', 1, 0.2))) +
   
  geom_point(shape = 21, 
             aes(size = ifelse(Country == 'W', 2, 0.5),
                 alpha = ifelse(Country == 'W', 1, 0.2))) +
  
  scale_fill_manual(values = rev(colours_site_ref))+
  scale_colour_manual(values = rev(colours_site_ref))+
  scale_alpha_continuous(guide = F, range = c(0.2, 1))+
  scale_size_continuous(guide = F, range = c(1, 2))+
  guides(fill = guide_legend(nrow = 1, title.position = "top"))+
  labs(y = 'Std. STR')+
  coord_flip(ylim = c(min(relative_cent_p1_EI$Strength), max(relative_cent_p1_EI$Strength)))+
  theme_modern(base_size = 16)+
  theme_sub_legend(position = 'none')+
  theme_sub_axis_left(title = element_blank()) 

CON_plot_P <- ggplot(relative_cent_p1_CON_per %>% filter(Country!='UW'), 
                   aes(Var, Connection_P, fill = Country))+
  geom_hline(yintercept = 0, linewidth = 0.5)+
  
  geom_line(aes(group = Country, 
                colour = Country, 
                alpha = ifelse(Country == 'W_spl', 1, 0.2))) +
   
  geom_point(shape = 21, 
             aes(size = ifelse(Country == 'W_spl', 2, 0.5),
                 alpha = ifelse(Country == 'W_spl', 1, 0.2))) +
  
  scale_fill_manual(values =   rev(colours_site_ref))+
  scale_colour_manual(values = rev(colours_site_ref))+
  scale_alpha_continuous(guide = F, range = c(0.2, 1))+
  scale_size_continuous(guide = F, range = c(1, 2))+
  guides(fill = guide_legend(nrow = 1, title.position = "top"))+
  labs(y = 'Assoc. [PER]')+
  coord_flip()+
  theme_modern(base_size = 16)+
  theme_sub_legend(position = 'none')+
  theme_sub_axis_left(title = element_blank())

CON_plot_R <- ggplot(relative_cent_p1_CON_ref %>% filter(Country!='UW'), 
                   aes(Var, Connection_R, fill = Country))+
  geom_hline(yintercept = 0, linewidth = 0.5)+
  
  geom_line(aes(group = Country, 
                colour = Country, 
                alpha = ifelse(Country == 'W_spl', 1, 0.2))) +
   
  geom_point(shape = 21, 
             aes(size = ifelse(Country == 'W_spl', 2, 0.5),
                 alpha = ifelse(Country == 'W_spl', 1, 0.2))) +
  
  scale_fill_manual(values =   rev(colours_site_ref))+
  scale_colour_manual(values = rev(colours_site_ref))+
  scale_alpha_continuous(guide = F, range = c(0.2, 1))+
  scale_size_continuous(guide = F, range = c(1, 2))+
  guides(fill = guide_legend(nrow = 1, title.position = "top"))+
  labs(y = 'Assoc. [REF]')+
  coord_flip()+
  theme_modern(base_size = 16)+
  theme_sub_legend(position = 'none')+
  theme_sub_axis_left(title = element_blank())

(EI_plot | STR_plot) / (CON_plot_R|CON_plot_P )

# 5. Paranoia is linguistically associated with fear and anxiety ===========

## 5.1 Word frequency -------------------------------------------------------
# Manuscript: fear 25.6%, anxiety 21.3%, suspicion 12.8% across all countries.

library(tidytext)
library(ggwordcloud)
library(polyglotr)

# NB: `[-12]` hard-codes dropping the 12th country in appearance order (JPN,
# the site without free-association data). It is positional, so it silently
# drops the wrong country if the row order of data/ICPRData_Clean.csv changes.
# HRV also has no free-association data and is handled by the nrow() guard
# below, leaving 10 countries with word data.

states_list <- unique(all_site_data$country)[-12]
word_counts_all <- list() 

for (i in seq_along(states_list)) {
  
  current_state <- states_list[i]
  
  temp_counts <- all_site_data %>%
    filter(country == current_state) %>%
    unnest_tokens(word, par_assoc) %>%
    filter(!is.na(word)) %>%
    anti_join(stop_words, by = "word") %>%
    count(word, sort = TRUE) %>%
    slice(1:10) %>%
    mutate(prob = n / sum(n))
  
  if (nrow(temp_counts) > 0) {
    word_counts_all[[current_state]] <- temp_counts %>%
      mutate(
        state = current_state, # Add the state label back in
        text_en = translate_word(word),
        # Only words with no dictionary entry at all are candidates for the
        # network. 
        text_en = {
          unknown <- is.na(text_en) & !translate_word_dropped(word)
          if (any(unknown)) {
            fetched <- tryCatch(
              google_translate(word[unknown], target_lang = "en"))
            replace(text_en, unknown, fetched)
          } else text_en
        },
        text_en = sanitize_translated_text(text_en),
        text_en = case_when(
            text_en == 'anxious' ~ 'anxiety',
            text_en == 'Suspicion' ~ 'suspicious',
            text_en == 'suspicion' ~ 'suspicious',
            text_en == 'THAT' ~ NA_character_,
            text_en == "i don't know" ~ NA_character_,
            TRUE ~ text_en
        )
      ) %>%
      filter(!is.na(text_en))
  }
  message(paste("Processed:", current_state))
}

final_word_data <- bind_rows(word_counts_all) %>%
  as.data.frame() %>%
  mutate(text_en = str_to_title(text_en))

ggplot(final_word_data, aes(label = text_en, size = prob, color = prob)) +
  geom_text_wordcloud_area(shape = "circle") + 
  scale_size_area(max_size = 15) +             
  scale_color_gradient(low = "grey", high = "darkred") +
  facet_wrap(~state)+
  theme_minimal(base_size = 18)

ggplot(final_word_data %>%
         group_by(text_en) %>%
         mutate(sum_p = sum(n)) %>%
         ungroup() %>%
         arrange(-sum_p) %>%
         distinct(text_en, sum_p) %>%
         slice(1:10) %>%
         mutate(p = sum_p/sum(sum_p)),
       aes(fct_reorder(text_en, p, .desc = T), p)) +
  geom_col(colour = 'black')+
  scale_x_discrete(expand = c(0,0))+
  scale_y_continuous(expand = c(0,0))+
  theme_bw(base_size = 24)+
  theme_sub_axis_bottom(text = element_text(angle = 45, hjust = 0.9), title = element_blank())+
  theme_sub_axis_left(title = element_blank())+
  theme_sub_panel(grid = element_blank())

final_word_data %>% group_by(state) %>% slice_max(prob, n = 1) %>% arrange(state)

## 5.2 Word co-occurrence networks ------------------------------------------
# Manuscript: anxiety-fear strongest (z = 0.07), anxiety-suspicion (z = 0.03).

library(tidytext)
library(widyr)
library(tidygraph)
library(ggraph)

states_list <- c(unique(all_site_data$country)[c(-12)], 'ALL')
word_network_list <- list() 
word_network_plot_list <- list() 

for (current_state in states_list) {
  
  message('Now calculating: ', current_state)

  if(current_state!='ALL'){
  total_n_state <- all_site_data %>% 
    filter(country == current_state) %>% 
    summarise(n_distinct(participant_id)) %>% 
    pull()
  
  word_cors_raw <- all_site_data %>%
    filter(country == current_state) %>%
    mutate(participant_id = row_number()) %>%
    unnest_tokens(word, par_assoc) %>%
    anti_join(stop_words) %>%
    pairwise_count(word, participant_id, sort = TRUE) %>%
    mutate(rel_n = n / total_n_state) %>% 
    slice(1:10)
  } else {
    
  total_n_state <- all_site_data %>% 
    summarise(n_distinct(participant_id)) %>% 
    pull()
  
  word_cors_raw <- all_site_data %>%
    mutate(participant_id = row_number()) %>%
    unnest_tokens(word, par_assoc) %>%
    anti_join(stop_words) %>%
    pairwise_count(word, participant_id, sort = TRUE) %>%
    mutate(rel_n = n / total_n_state) %>% 
    slice(1:10) 
  }
  
  if (nrow(word_cors_raw) > 0) {
    
    words_to_translate <- unique(c(word_cors_raw$item1, word_cors_raw$item2))

    translation_lookup <- data.frame(word = words_to_translate) %>%
      mutate(
        state = current_state, # Add the state label back in
        text_en = translate_word(word),
        # Only words with no dictionary entry at all are candidates for the
        # network. Words translate_word() deliberately maps to NA -- Slovak
        # non-responses, tokenisation artefacts -- are already decided, and
        # sending them to google_translate() can trigger HTTP 429 / CAPTCHA
        # failures even when nothing needs translating.
        text_en = {
          unknown <- is.na(text_en) & !translate_word_dropped(word)
          if (any(unknown)) {
            fetched <- tryCatch(
              google_translate(word[unknown], target_lang = "en"))
            replace(text_en, unknown, fetched)
          } else text_en
        },
        text_en = sanitize_translated_text(text_en),
        text_en = case_when(
            text_en == 'anxious' ~ 'anxiety',
            text_en == 'Suspicion' ~ 'suspicious',
            text_en == 'suspicion' ~ 'suspicious',
            text_en == 'THAT' ~ NA_character_,
            text_en == "i don't know" ~ NA_character_,
            TRUE ~ text_en
        )
      ) %>%
      filter(!is.na(text_en))
    
    word_cors_translated <- word_cors_raw %>%
      left_join(translation_lookup, by = c("item1" = "word")) %>%
      rename(item1_en = text_en) %>%
      left_join(translation_lookup, by = c("item2" = "word")) %>%
      rename(item2_en = text_en) %>%
      filter(!is.na(item1_en), !is.na(item2_en))
    
    word_cors_clean <- word_cors_translated %>%
      mutate(
        temp_item1 = pmin(item1_en, item2_en),
        temp_item2 = pmax(item1_en, item2_en)
      ) %>%
      distinct(temp_item1, temp_item2, .keep_all = TRUE) %>%
      select(item1 = item1_en, item2 = item2_en, rel_n)

    word_network_list[[current_state]] <- word_cors_clean %>%
      as_tbl_graph(directed = FALSE) %>%
      mutate(
        importance = centrality_degree(weights = rel_n),
        state = current_state
      )
    
    message(paste("Done"))
    
  } else {
    message(paste("No associations met threshold for:", current_state))
  }
}

word_network_list[['ALL']]

word_network_plot_list <- lapply(
  setNames(names(word_network_list), names(word_network_list)), 
  function(current_state) {
    plot_network(word_network_list[[current_state]], current_state)
  }
)

word_network_plot_list <- word_network_plot_list[order(names(word_network_plot_list))]
wrap_plots(word_network_plot_list)

# Reported dyad weights
word_network_list[['ALL']] %>% tidygraph::activate(edges) %>%
  as_tibble() %>% arrange(-rel_n)

# 6. Supplementary. Demographic splines (Supplementary Figure S2) ==========
# Referenced in the Discussion: education shows an inverted-U relationship
# with paranoia in the US.

library(splines)
library(ggeffects)
library(marginaleffects)

spline_data <- all_site_data %>% 
  filter(RGPTS_only == 0) %>%
  mutate(country = factor(country))

model_age_spline <- fit_spline_model(spline_data, 'agez', 3)
model_edu_spline <- fit_spline_model(spline_data, 'eduz', 3)
model_sub_spline <- fit_spline_model(spline_data, 'substusez', 3)

age_predictions <- get_country_preds(model_age_spline, "agez")
edu_predictions <- get_country_preds(model_edu_spline, "eduz")
sub_predictions <- get_country_preds(model_sub_spline, "substusez")

plot_country_splines(age_predictions, "Age")
plot_country_splines(edu_predictions, "Edu")
plot_country_splines(sub_predictions, "Sub")

# Session info -------------------------------------------------------------

sessionInfo()
