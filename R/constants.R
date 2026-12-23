## Ported verbatim from Manuscripts/paper1_data_quality/shiny_app/tar_core.R
## (lines 14-25). Do not change the logic here without re-running the
## paper-match test of the research repository.

TARP_DEFAULTS <- list(
  h_within = 3.5, h_cross = 3.5, spike_revert = 0.40, ls_thr = 4.0,
  span = 0.6, mat_frac = 0.25, zcap = 1000, K = 6, rho = 0.3,
  shock_k = 5, err_cut = 0.70, review_cut = 0.35,
  cor_method = "pearson")   # "spearman" = rank correlation, for non-linear relations

DOMAIN <- c(under5_mortality_rate = 300, infant_mortality_rate = 250,
            maternal_mortality_ratio = 2500)
PCT_UNITS <- c("%", "% of children", "% of children under 5", "% of population",
               "% of total deaths", "% of land area", "% of final energy")
GROWTH_VARS <- c("population_growth_rate", "urban_population_growth_rate",
                 "gdp_per_capita_growth")
