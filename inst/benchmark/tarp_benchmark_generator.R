# ===========================================================================
# TARP simulated benchmark panel: generator
#
# A synthetic panel shaped like the Sustainable Development Goal (SDG)
# indicators, with known data errors and known real events, for testing
# methods that flag data errors (such as TARP) against a known truth.
#
#   195 synthetic countries in 7 regions (synthetic names, synthetic map)
#   35 years, 1990-2024
#   85 indicators: 5 for each of the 17 SDGs, each with a unit and bounds
#
# The panel is built in four stages, all from one random seed:
#   1. Countries: positions on a synthetic map, regions and clusters,
#      population, urban share, development level and growth.
#   2. Clean indicator series: a development trend, a goal-level factor that
#      is correlated across neighbouring countries and across years, and
#      indicator-level noise.
#   3. Real events, which a method must KEEP: global shocks (2009, 2020),
#      regional shocks, country-year shocks and lasting structural breaks.
#      A real event moves many related indicators together.
#   4. Missing values, then injected data errors, which a method should FLAG:
#      spikes, unit slips, decimal shifts, sign flips, digit transpositions,
#      twin values, duplicated columns and frozen values. Some are hard on
#      purpose: small spikes, errors at the first or last year of a series,
#      and errors inside a real event. Frozen values are outside the scope of
#      TARP and are included so that its limits show.
#
# Nothing here uses TARP: every error and every event is placed at random.
# One setting was changed after a trial run of TARP, before release: the
# series moved more from one year to the next than published SDG series do,
# so the year-to-year noise was reduced (a clean series now typically moves
# about 4% a year; the data dictionary gives the figure for each indicator).
# This made the series more realistic, and it also lowered TARP's false
# alarms. No other setting was changed after TARP was run.
#
# Requirements: R 4.0 or later, base R only. The same seed gives the same
# panel on every machine; the fingerprint (MD5) of the panel file is printed
# so that a copy can be checked against the published one.
#
# Use:
#   Rscript tarp_benchmark_generator.R             # writes the files to ./tarp_benchmark
#   Rscript tarp_benchmark_generator.R my_folder   # or to my_folder
# or in R:
#   source("tarp_benchmark_generator.R")
#   bm <- tarp_benchmark_generate()                # a list of data frames
#   tarp_benchmark_write(bm, "my_folder")          # the CSV files
#
# License: MIT. Getnet B., Temesgen Z. and Solomon H. (2026).
# ===========================================================================

BENCHMARK_VERSION <- "1.0"
BENCHMARK_SEED <- 20261208L

# ---- the 85 indicators -----------------------------------------------------
# form: "pct"  value = 100 * plogis(mid + dir * spread * z), bounded 0-100
#       "log"  value = exp(mid + dir * spread * z), positive
#       "lin"  value = mid + dir * spread * z, within [lo, hi]
# dir:  +1 rises with development, -1 falls with development
# dev:  weight of the development trend (0 for rates of change)
.bm_indicators <- function() {
  L <- log
  r <- function(code, goal, label, unit, form, mid, spread, dir, dev = 1, lo = NA, hi = NA)
    data.frame(code = code, goal = goal, label = label, unit = unit, form = form, mid = mid,
               spread = spread, dir = dir, dev = dev, lo = lo, hi = hi, stringsAsFactors = FALSE)
  rbind(
    r("g01_poverty_extreme_pct", 1, "Population below the international poverty line", "%", "pct", -1.5, 1.6, -1),
    r("g01_poverty_national_pct", 1, "Population below the national poverty line", "%", "pct", -0.6, 1.2, -1),
    r("g01_social_protection_pct", 1, "Population covered by social protection", "%", "pct", 0, 1.5, 1),
    r("g01_disaster_deaths_per100k", 1, "Deaths from disasters", "per 100,000", "log", L(0.8), 0.8, -1),
    r("g01_basic_services_pct", 1, "Population with access to basic services", "%", "pct", 1, 1.4, 1),
    r("g02_undernourishment_pct", 2, "Prevalence of undernourishment", "%", "pct", -2, 1.1, -1),
    r("g02_stunting_pct", 2, "Stunting among children under 5", "%", "pct", -1.3, 0.9, -1),
    r("g02_wasting_pct", 2, "Wasting among children under 5", "%", "pct", -2.8, 0.7, -1),
    r("g02_cereal_yield_t_ha", 2, "Cereal yield", "tonnes per hectare", "log", L(2.8), 0.55, 1),
    r("g02_food_price_anomaly", 2, "Food price anomaly indicator", "index", "lin", 0, 0.6, -1, dev = 0, lo = -Inf, hi = Inf),
    r("g03_under5_mortality_per1000", 3, "Under-five mortality rate", "per 1,000 live births", "log", L(35), 1.0, -1),
    r("g03_maternal_mortality_per100k", 3, "Maternal mortality ratio", "per 100,000 live births", "log", L(150), 1.2, -1),
    r("g03_tb_incidence_per100k", 3, "Tuberculosis incidence", "per 100,000", "log", L(80), 1.1, -1),
    r("g03_dtp3_coverage_pct", 3, "DTP3 immunisation coverage", "%", "pct", 2.2, 1.0, 1),
    r("g03_life_expectancy_years", 3, "Life expectancy at birth", "years", "lin", 68, 7, 1, lo = 0, hi = Inf),
    r("g04_primary_completion_pct", 4, "Primary completion rate", "%", "pct", 1.5, 1.4, 1),
    r("g04_secondary_enrolment_pct", 4, "Secondary school enrolment", "%", "pct", 0.8, 1.5, 1),
    r("g04_youth_literacy_pct", 4, "Youth literacy rate", "%", "pct", 2.5, 1.3, 1),
    r("g04_preprimary_participation_pct", 4, "Participation in pre-primary education", "%", "pct", 0.3, 1.4, 1),
    r("g04_trained_teachers_pct", 4, "Trained teachers in primary education", "%", "pct", 1.6, 1.0, 1),
    r("g05_women_parliament_pct", 5, "Seats held by women in parliament", "%", "pct", -1.2, 0.6, 1),
    r("g05_child_marriage_pct", 5, "Women married before age 18", "%", "pct", -1.8, 1.0, -1),
    r("g05_female_labour_ratio_pct", 5, "Female to male labour force participation", "%", "pct", 0.6, 0.7, 1),
    r("g05_women_managers_pct", 5, "Women in managerial positions", "%", "pct", -1.1, 0.5, 1),
    r("g05_skilled_birth_attendance_pct", 5, "Births attended by skilled health personnel", "%", "pct", 2, 1.6, 1),
    r("g06_basic_water_pct", 6, "Population using basic drinking water", "%", "pct", 2.2, 1.4, 1),
    r("g06_basic_sanitation_pct", 6, "Population using basic sanitation", "%", "pct", 1.2, 1.6, 1),
    r("g06_wastewater_treated_pct", 6, "Wastewater safely treated", "%", "pct", 0, 1.3, 1),
    r("g06_water_stress_pct", 6, "Freshwater withdrawal (water stress)", "% of resources", "log", L(25), 0.9, -1),
    r("g06_water_use_efficiency_usd_m3", 6, "Water use efficiency", "US$ per m3", "log", L(20), 1.0, 1),
    r("g07_electricity_access_pct", 7, "Population with access to electricity", "%", "pct", 2.5, 1.8, 1),
    r("g07_clean_cooking_pct", 7, "Population with clean cooking fuels", "%", "pct", 1, 2.0, 1),
    r("g07_renewable_share_pct", 7, "Renewable share of final energy", "%", "pct", 0, 1.0, -1, dev = 0.5),
    r("g07_energy_intensity_mj_usd", 7, "Energy intensity of the economy", "MJ per US$", "log", L(5), 0.4, -1),
    r("g07_electricity_per_capita_kwh", 7, "Electricity use per person", "kWh", "log", L(1500), 1.4, 1),
    r("g08_gdp_per_capita_usd", 8, "GDP per person", "US$ (constant)", "log", L(6000), 1.3, 1),
    r("g08_gdp_per_capita_growth_pct", 8, "Growth of GDP per person", "% per year", "lin", 2, 1.2, 1, dev = 0, lo = -Inf, hi = Inf),
    r("g08_unemployment_pct", 8, "Unemployment rate", "%", "pct", -2.6, 0.5, -1),
    r("g08_youth_neet_pct", 8, "Youth not in education, employment or training", "%", "pct", -1.5, 0.6, -1),
    r("g08_account_ownership_pct", 8, "Adults with a financial account", "%", "pct", 0.5, 1.8, 1),
    r("g09_manufacturing_share_pct", 9, "Manufacturing value added", "% of GDP", "pct", -2, 0.5, 1),
    r("g09_internet_users_pct", 9, "Population using the internet", "%", "pct", 0, 2.2, 1),
    r("g09_mobile_coverage_pct", 9, "Population covered by a mobile network", "%", "pct", 3, 1.5, 1),
    r("g09_research_spending_pct", 9, "Research and development spending", "% of GDP", "log", L(0.6), 0.8, 1),
    r("g09_co2_per_value_added", 9, "CO2 per unit of manufacturing value added", "kg per US$", "log", L(0.4), 0.4, -1),
    r("g10_gini_index", 10, "Gini index of income", "index (0-100)", "lin", 38, 6, -1, lo = 0, hi = 100),
    r("g10_bottom40_growth_pct", 10, "Income growth of the poorest 40%", "% per year", "lin", 2, 1.5, 1, dev = 0, lo = -Inf, hi = Inf),
    r("g10_labour_share_pct", 10, "Labour share of GDP", "%", "pct", 0, 0.4, 1),
    r("g10_remittance_cost_pct", 10, "Cost of sending remittances", "% of amount sent", "log", L(7), 0.3, -1),
    r("g10_refugees_per100k", 10, "Refugees by country of origin", "per 100,000", "log", L(40), 1.2, -1),
    r("g11_slum_population_pct", 11, "Urban population living in slums", "%", "pct", -1, 1.3, -1),
    r("g11_pm25_ug_m3", 11, "Fine particulate matter (PM2.5)", "micrograms per m3", "log", L(30), 0.5, -1),
    r("g11_public_transport_pct", 11, "Convenient access to public transport", "%", "pct", 0.5, 1.2, 1),
    r("g11_waste_collected_pct", 11, "Municipal waste collected", "%", "pct", 1, 1.3, 1),
    r("g11_urban_population_pct", 11, "Urban population", "%", "pct", 0.2, 1.0, 1),
    r("g12_material_footprint_t", 12, "Material footprint per person", "tonnes", "log", L(10), 0.6, 1),
    r("g12_domestic_material_t", 12, "Domestic material consumption per person", "tonnes", "log", L(9), 0.5, 1),
    r("g12_ewaste_kg", 12, "Electronic waste per person", "kg", "log", L(5), 1.0, 1),
    r("g12_fossil_subsidies_pct", 12, "Fossil-fuel subsidies", "% of GDP", "log", L(1), 0.9, -1),
    r("g12_recycling_rate_pct", 12, "National recycling rate", "%", "pct", -1, 1.1, 1),
    r("g13_ghg_per_capita_t", 13, "Greenhouse gas emissions per person", "tonnes CO2-eq", "log", L(4), 0.9, 1),
    r("g13_co2_per_capita_t", 13, "CO2 emissions per person", "tonnes", "log", L(2.5), 1.1, 1),
    r("g13_disaster_affected_per100k", 13, "People affected by disasters", "per 100,000", "log", L(800), 1.1, -1),
    r("g13_climate_finance_usd", 13, "Climate finance received per person", "US$", "log", L(5), 1.0, -1),
    r("g13_temperature_anomaly_c", 13, "Temperature anomaly", "degrees C", "lin", 0.8, 0.3, 1, dev = 0.3, lo = -Inf, hi = Inf),
    r("g14_marine_protected_pct", 14, "Marine areas protected", "%", "pct", -2, 0.9, 1),
    r("g14_sustainable_fish_stocks_pct", 14, "Fish stocks within sustainable levels", "%", "pct", 0.8, 0.5, 1),
    r("g14_ocean_health_index", 14, "Ocean health index", "index (0-100)", "lin", 65, 6, 1, lo = 0, hi = 100),
    r("g14_coastal_eutrophication", 14, "Coastal eutrophication index", "index", "log", L(1.2), 0.5, -1),
    r("g14_fisheries_share_pct", 14, "Sustainable fisheries", "% of GDP", "log", L(0.8), 0.9, -1),
    r("g15_forest_area_pct", 15, "Forest area", "% of land area", "pct", -0.3, 1.2, -1, dev = 0.4),
    r("g15_protected_land_pct", 15, "Terrestrial areas protected", "%", "pct", -1.6, 0.6, 1),
    r("g15_red_list_index", 15, "Red List index", "index (0-1)", "lin", 0.8, 0.08, 1, lo = 0, hi = 1),
    r("g15_mountain_green_cover_pct", 15, "Mountain green cover", "%", "pct", 1.4, 0.8, 1),
    r("g15_degraded_land_pct", 15, "Degraded land", "% of land area", "pct", -2, 0.8, -1),
    r("g16_homicide_per100k", 16, "Intentional homicides", "per 100,000", "log", L(6), 0.9, -1),
    r("g16_conflict_deaths_per100k", 16, "Conflict-related deaths", "per 100,000", "log", L(0.5), 1.5, -1),
    r("g16_birth_registration_pct", 16, "Births registered", "%", "pct", 2, 1.6, 1),
    r("g16_unsentenced_detainees_pct", 16, "Unsentenced detainees", "% of prisoners", "pct", -0.3, 0.8, -1),
    r("g16_bribery_pct", 16, "Businesses asked for a bribe", "%", "pct", -1.8, 0.8, -1),
    r("g17_tax_revenue_pct", 17, "Tax revenue", "% of GDP", "pct", -1.6, 0.4, 1),
    r("g17_aid_received_pct", 17, "Development aid received", "% of GNI", "log", L(2), 1.3, -1),
    r("g17_debt_service_pct", 17, "Debt service", "% of exports", "log", L(10), 0.7, -1),
    r("g17_broadband_per100", 17, "Fixed broadband subscriptions", "per 100 people", "log", L(8), 1.4, 1),
    r("g17_statistical_capacity", 17, "Statistical capacity index", "index (0-100)", "lin", 65, 12, 1, lo = 0, hi = 100))
}

SDG_NAMES <- c("No poverty", "Zero hunger", "Good health and well-being", "Quality education",
               "Gender equality", "Clean water and sanitation", "Affordable and clean energy",
               "Decent work and economic growth", "Industry, innovation and infrastructure",
               "Reduced inequalities", "Sustainable cities and communities",
               "Responsible consumption and production", "Climate action", "Life below water",
               "Life on land", "Peace, justice and strong institutions", "Partnerships for the goals")

# rounding: 3 decimals, 5 for values below 1
.bm_round <- function(x) ifelse(abs(x) >= 1, round(x, 3), round(x, 5))

#' Generate the benchmark panel
#' @param seed The random seed.
#' @param years The years.
#' @return A list of data frames: panel (with errors), clean (before errors),
#'   dictionary, countries, errors, events, truth, and info.
tarp_benchmark_generate <- function(seed = BENCHMARK_SEED, years = 1990:2024) {
  # a fixed random number generator, whatever the R session uses; restored on exit
  old_kind <- RNGkind(); old_seed <- if (exists(".Random.seed", globalenv())) get(".Random.seed", globalenv())
  on.exit({ do.call(RNGkind, as.list(old_kind))
            if (!is.null(old_seed)) assign(".Random.seed", old_seed, globalenv()) }, add = TRUE)
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  set.seed(seed)

  ind <- .bm_indicators(); V <- nrow(ind)
  Tn <- length(years); tt <- years - mean(years)

  # ---- 1. countries ---------------------------------------------------------
  reg <- data.frame(region = paste("Region", LETTERS[1:7]),
                    n = c(48, 25, 14, 18, 33, 16, 41),          # 195 countries
                    x = c(30, 45, 62, 80, 12, 88, 40), y = c(35, 55, 50, 58, 30, 20, 80),
                    dev = c(-1.1, -0.1, -0.5, 0.2, 0.1, -0.3, 1.3), stringsAsFactors = FALSE)
  C <- sum(reg$n)
  ctry <- data.frame(country = sprintf("Country %03d", seq_len(C)),
                     region = rep(reg$region, reg$n), stringsAsFactors = FALSE)
  # 2 to 4 clusters (subregions) in each region; countries scattered around them
  ctry$cluster <- NA_character_; ctry$x <- NA_real_; ctry$y <- NA_real_
  for (k in seq_len(nrow(reg))) {
    i <- which(ctry$region == reg$region[k]); nk <- sample(2:4, 1)
    cx <- reg$x[k] + rnorm(nk, 0, 6); cy <- reg$y[k] + rnorm(nk, 0, 6)
    cl <- sample(rep_len(seq_len(nk), length(i)))
    ctry$cluster[i] <- sprintf("%s-%d", sub("Region ", "", reg$region[k]), cl)
    ctry$x[i] <- round(cx[cl] + rnorm(length(i), 0, 2.5), 2)
    ctry$y[i] <- round(cy[cl] + rnorm(length(i), 0, 2.5), 2)
  }
  D <- as.matrix(dist(ctry[, c("x", "y")]))
  # spatially correlated noise: exponential covariance, range 12 map units
  Lsp <- t(chol(exp(-D / 12) + diag(1e-8, C)))
  sp_field <- function() as.numeric(Lsp %*% rnorm(C))

  dev0 <- reg$dev[match(ctry$region, reg$region)] + 0.45 * sp_field() + rnorm(C, 0, 0.25)
  growth <- pmax(0.005, 0.045 - 0.012 * dev0 + rnorm(C, 0, 0.012))   # poorer countries grow faster
  curve <- rnorm(C, 0, 0.0006)                                         # some trends bend
  cyc_a <- abs(rnorm(C, 0, 0.08)); cyc_p <- runif(C, 7, 14); cyc_f <- runif(C, 0, 2 * pi)
  Dev <- outer(dev0, rep(1, Tn)) + outer(growth, tt) + outer(curve, tt^2) +
    cyc_a * sin(outer(1 / cyc_p, 2 * pi * tt) + cyc_f)               # C x T development level

  logpop <- rnorm(C, 15.6, 1.6)
  ctry$population_2024_millions <- round(exp(logpop) / 1e6, 2)
  ctry$urban_share_2024_pct <- round(100 * plogis(0.9 * Dev[, Tn] - 0.4 + rnorm(C, 0, 0.35)), 1)
  q <- quantile(Dev[, Tn], c(0.25, 0.5, 0.75))
  ctry$income_group <- c("Low income", "Lower-middle income", "Upper-middle income", "High income")[
    findInterval(Dev[, Tn], q) + 1]
  ctry$development_index_1990 <- round(Dev[, 1], 3)
  ctry$development_growth_per_year <- round(growth, 4)

  # ---- 2. clean series (latent scale z) ------------------------------------
  # goal factors: spatially correlated across countries, AR(1) over years
  Fg <- array(0, c(C, Tn, 17))
  for (g in 1:17) {
    f <- sp_field()
    for (j in seq_len(Tn)) { f <- 0.9 * f + sqrt(1 - 0.9^2) * sp_field(); Fg[, j, g] <- f }
  }
  Z <- array(0, c(C, Tn, V))
  a <- runif(V, 0.65, 0.9) * ind$dev; b <- runif(V, 0.12, 0.25); cc <- runif(V, 0.03, 0.07)
  # year-to-year movement on the value scale stays moderate whatever the spread of the indicator
  kv <- pmin(1, 0.7 / ind$spread)
  Dz <- (Dev - mean(Dev)) / sd(Dev)
  for (v in seq_len(V)) {
    u <- matrix(0, C, Tn); e <- rnorm(C)
    for (j in seq_len(Tn)) { e <- 0.6 * e + sqrt(1 - 0.36) * rnorm(C); u[, j] <- e }
    lvl <- rnorm(C, 0, 0.35)                                            # country level of this indicator
    Z[, , v] <- a[v] * Dz + kv[v] * (b[v] * Fg[, , ind$goal[v]] + cc[v] * u) + lvl
    if (ind$dev[v] == 0) Z[, , v] <- Z[, , v] + 0.6 * b[v] * Fg[, , ind$goal[v]]
  }

  # ---- 3. real events (added on the latent scale; kept by a good method) ---
  E <- array(0, c(C, Tn, V)); Eid <- array("", c(C, Tn, V))
  ev <- list()
  goals_of <- function(gs) which(ind$goal %in% gs)
  add_event <- function(id, type, who, yr0, dur, gs, size, recover = 0.5, persistent = FALSE, mult = NULL) {
    vv <- goals_of(gs); j0 <- match(yr0, years)
    if (is.na(j0)) return(invisible())
    js <- j0:min(Tn, if (persistent) Tn else j0 + dur - 1 + 2)
    for (k in seq_along(js)) {
      j <- js[k]
      w <- if (persistent) 1 else if (j - j0 < dur) 1 else recover^(j - j0 - dur + 1)
      m <- if (is.null(mult)) rep(1, length(who)) else mult
      for (v in vv) {
        # a negative shift on the latent scale worsens every indicator, whatever its direction
        eff <- -size * w * m * runif(length(who), 0.7, 1.3)
        E[who, j, v] <<- E[who, j, v] + eff
        big <- abs(eff) >= 0.25 & abs(eff) >= abs(E[who, j, v]) / 2
        Eid[who[big], j, v] <<- id
      }
    }
    ev[[length(ev) + 1]] <<- data.frame(event_id = id, type = type,
      countries = if (length(who) > 6) sprintf("%d countries", length(who)) else paste(ctry$country[who], collapse = "; "),
      first_year = yr0, last_year = if (persistent) max(years) else min(max(years), yr0 + dur - 1),
      goals = paste(gs, collapse = ", "), size_latent_sd = round(size, 2),
      description = "", stringsAsFactors = FALSE)
  }
  # global shocks: the 2009 financial crisis and the 2020 pandemic
  add_event("G2009", "global shock", seq_len(C), 2009, 1, c(1, 8, 9, 10, 17), 0.9, mult = runif(C, 0.5, 1.5))
  ev[[length(ev)]]$description <- "Global economic crisis: incomes, jobs, industry and trade fall in 2009 and recover"
  add_event("G2020", "global shock", seq_len(C), 2020, 1, c(3, 4, 8, 10), 1.1, mult = runif(C, 0.5, 1.5))
  ev[[length(ev)]]$description <- "Global pandemic: health, schooling and incomes fall in 2020 and recover"
  # regional shocks: a cluster of neighbouring countries
  rtypes <- list(drought = c(2, 6, 15, 1), flood = c(6, 11, 3, 1), epidemic = c(3, 8), "economic crisis" = c(8, 1, 10, 17))
  for (k in 1:10) {
    cl <- sample(unique(ctry$cluster), 1); who <- which(ctry$cluster == cl)
    ty <- names(rtypes)[sample(length(rtypes), 1)]
    add_event(sprintf("R%02d", k), paste("regional shock:", ty), who, sample(1993:2022, 1), sample(1:2, 1),
              rtypes[[ty]], runif(1, 0.9, 1.6))
    ev[[length(ev)]]$description <- sprintf("A %s hits cluster %s", ty, cl)
  }
  # country-year shocks: conflict, disaster, economic collapse
  ctypes <- list(conflict = c(16, 1, 2, 3, 4, 8, 10), disaster = c(1, 6, 11, 13, 3), "economic collapse" = c(8, 1, 9, 10, 17))
  for (k in 1:45) {
    who <- sample.int(C, 1); ty <- names(ctypes)[sample(length(ctypes), 1)]
    gs <- ctypes[[ty]]; gs <- gs[sort(sample(length(gs), sample(3:length(gs), 1)))]
    add_event(sprintf("C%02d", k), paste("country shock:", ty), who, sample(1992:2023, 1), sample(1:3, 1),
              gs, runif(1, 1.0, 2.2))
    ev[[length(ev)]]$description <- sprintf("%s in %s", tools::toTitleCase(ty), ctry$country[who])
  }
  # structural breaks: a lasting change in one goal of one country (a policy, a new survey method)
  for (k in 1:20) {
    who <- sample.int(C, 1); g <- sample(17, 1); s <- sample(c(-1, 1), 1)
    add_event(sprintf("B%02d", k), "structural break", who, sample(1995:2020, 1), 1, g, s * runif(1, 0.8, 1.5),
              persistent = TRUE)
    ev[[length(ev)]]$description <- sprintf("Lasting %s in goal %d (%s), %s",
      if (s > 0) "setback" else "improvement", g, SDG_NAMES[g], ctry$country[who])
  }
  events <- do.call(rbind, ev)

  # ---- from the latent scale to values --------------------------------------
  to_value <- function(z, v) {
    r <- ind[v, ]
    x <- switch(r$form, pct = 100 * plogis(r$mid + r$dir * r$spread * z),
                log = exp(r$mid + r$dir * r$spread * z),
                lin = r$mid + r$dir * r$spread * z)
    if (r$form == "lin") x <- pmin(pmax(x, r$lo), r$hi)
    .bm_round(x)
  }
  X <- array(NA_real_, c(C, Tn, V))
  for (v in seq_len(V)) X[, , v] <- to_value(Z[, , v] + E[, , v], v)

  # ---- 4a. missing values ------------------------------------------------------
  obs <- array(TRUE, c(C, Tn, V))
  for (v in seq_len(V)) for (i in seq_len(C)) {
    u <- runif(1)
    start <- if (u < 0.70) 1 else if (u < 0.90) sample(6:16, 1) else sample(17:26, 1)
    end <- if (runif(1) < 0.85) Tn else sample((Tn - 6):(Tn - 1), 1)
    o <- seq_len(Tn) >= start & seq_len(Tn) <= end
    o[runif(Tn) < 0.02] <- FALSE                                         # scattered gaps
    if (runif(1) < 0.03) { g0 <- sample(start:max(start, end - 4), 1); o[g0:min(Tn, g0 + sample(1:3, 1))] <- FALSE }
    obs[i, , v] <- o
  }
  X[!obs] <- NA

  # break exact ties within a country-year (they would look like copied values)
  for (i in seq_len(C)) for (j in seq_len(Tn)) {
    row <- X[i, j, ]; ok <- which(!is.na(row))
    d <- ok[duplicated(row[ok])]
    for (v in d) {
      step <- if (abs(X[i, j, v]) >= 1) 0.001 else 0.00001
      while (any(X[i, j, -v] == X[i, j, v], na.rm = TRUE)) X[i, j, v] <- .bm_round(X[i, j, v] + step)
    }
  }
  Xclean <- X

  # ---- 4b. data errors -------------------------------------------------------
  errs <- list(); used <- array(FALSE, c(C, Tn, V))
  noise_sd <- function(i, v) {                       # robust year-to-year noise of a clean series
    y <- Xclean[i, , v]; d <- diff(y[!is.na(y)])
    s <- if (length(d) >= 3) stats::mad(d) / sqrt(2) else NA
    if (!is.finite(s) || s <= 0) s <- stats::sd(y, na.rm = TRUE) / 10
    if (!is.finite(s) || s <= 0) s <- abs(mean(y, na.rm = TRUE)) / 100 + 1e-3
    s
  }
  pick_cell <- function(where = c("interior", "edge", "event", "any"), need = NULL) {
    where <- match.arg(where)
    for (try in 1:500) {
      i <- sample.int(C, 1); v <- sample.int(V, 1); oj <- which(obs[i, , v] & !used[i, , v])
      if (length(oj) < 8) next
      first <- min(which(obs[i, , v])); last <- max(which(obs[i, , v]))
      cand <- switch(where,
        interior = oj[oj > first & oj < last & !nzchar(Eid[i, oj, v])],
        edge = oj[oj %in% c(first, last) & !nzchar(Eid[i, oj, v])],
        event = oj[nzchar(Eid[i, oj, v])],
        any = oj)
      # keep injected errors apart: no other error in the same series within 2 years
      cand <- cand[vapply(cand, function(j) !any(used[i, max(1, j - 2):min(Tn, j + 2), v]), logical(1))]
      if (!is.null(need)) cand <- cand[vapply(cand, function(j) need(Xclean[i, j, v], v), logical(1))]
      if (length(cand)) return(c(i, cand[sample.int(length(cand), 1)], v))
    }
    NULL
  }
  n_err <- 0
  record <- function(i, j, v, new, type, magnitude, scope = TRUE, note = "", tag = "", src = "") {
    n_err <<- n_err + 1
    used[i, j, v] <<- TRUE
    errs[[length(errs) + 1]] <<- data.frame(error_id = sprintf("E%04d", n_err), country = ctry$country[i],
      year = years[j], indicator = ind$code[v], error_type = type, value_clean = Xclean[i, j, v],
      value_reported = new, magnitude = magnitude, hard_case = tag, copied_from = src,
      in_tarp_scope = scope, real_event_id = Eid[i, j, v], note = note, stringsAsFactors = FALSE)
    X[i, j, v] <<- new
  }
  # draw until n errors of a kind are placed (at most 20 tries each)
  until <- function(n, place) { done <- 0; tries <- 0
    while (done < n && tries < 20 * n) { tries <- tries + 1; if (isTRUE(place())) done <- done + 1 } }
  spike <- function(where, kmin, kmax, n, tag = "") until(n, function() {
    s <- pick_cell(where); if (is.null(s)) return(FALSE)
    i <- s[1]; j <- s[2]; v <- s[3]; kk <- runif(1, kmin, kmax)
    new <- .bm_round(Xclean[i, j, v] + sample(c(-1, 1), 1) * kk * noise_sd(i, v))
    if (new == Xclean[i, j, v]) return(FALSE)
    record(i, j, v, new, "spike", sprintf("%.1f x noise", kk), tag = tag); TRUE
  })
  spike("interior", 5, 15, 420)
  spike("interior", 2.5, 4, 120, "small spike")
  spike("edge", 5, 15, 60, "first or last year of the series")
  spike("event", 5, 15, 60, "inside a real event")
  slip <- function(f, type, n, need = NULL) until(n, function() {
    s <- pick_cell("interior", need); if (is.null(s)) return(FALSE)
    i <- s[1]; j <- s[2]; v <- s[3]
    record(i, j, v, .bm_round(Xclean[i, j, v] * f), type, sprintf("x %s", format(f, scientific = FALSE))); TRUE
  })
  big <- function(x, v) abs(x) >= 0.5
  slip(10, "decimal shift", 90, big); slip(0.1, "decimal shift", 90, big)
  lv <- function(x, v) ind$form[v] == "log" && x >= 1
  slip(1000, "unit slip", 50, lv); slip(0.001, "unit slip", 50, lv)
  slip(-1, "sign flip", 80, function(x, v) x >= 1)
  # digit transposition: two neighbouring digits swapped
  until(80, function() {
    s <- pick_cell("interior", function(x, v) abs(x) >= 10); if (is.null(s)) return(FALSE)
    i <- s[1]; j <- s[2]; v <- s[3]
    ch <- strsplit(formatC(Xclean[i, j, v], format = "f", digits = 3), "")[[1]]
    dig <- which(ch %in% as.character(0:9))
    pairs <- dig[dig + 1 <= length(ch) & (dig + 1) %in% dig]               # two neighbouring digits
    pairs <- pairs[ch[pairs] != ch[pairs + 1]][1:2]; pairs <- pairs[!is.na(pairs)]   # among the leading ones
    if (!length(pairs)) return(FALSE)
    p <- pairs[sample.int(length(pairs), 1)]
    ch[c(p, p + 1)] <- ch[c(p + 1, p)]
    new <- .bm_round(as.numeric(paste(ch, collapse = "")))
    if (!is.finite(new) || abs(new / Xclean[i, j, v] - 1) < 0.05) return(FALSE)
    record(i, j, v, new, "digit transposition", sprintf("%+.0f%%", 100 * (new / Xclean[i, j, v] - 1))); TRUE
  })
  # twin values: one indicator's value copied into another in the same country-year
  until(60, function() {
    s <- pick_cell("interior", function(x, v) abs(x - round(x)) > 0.01); if (is.null(s)) return(FALSE)
    i <- s[1]; j <- s[2]; v <- s[3]
    src <- setdiff(which(!is.na(X[i, j, ]) & abs(X[i, j, ] - round(X[i, j, ])) > 0.01 & !used[i, j, ]), v)
    if (!length(src)) return(FALSE)
    w <- src[sample.int(length(src), 1)]
    record(i, j, v, X[i, j, w], "twin value", sprintf("copied from %s", ind$code[w]), src = ind$code[w]); TRUE
  })
  # duplicated columns: in one year, an indicator filled with another indicator's values
  pct <- which(ind$form == "pct")
  for (k in 1:3) {
    j <- sample(5:(Tn - 1), 1); ab <- sample(pct, 2); a1 <- ab[1]; b1 <- ab[2]
    ii <- which(!is.na(X[, j, a1]) & !is.na(X[, j, b1]) & !used[, j, b1])
    for (i in ii) record(i, j, b1, X[i, j, a1], "duplicated column",
                         sprintf("%s filled with %s in %d", ind$code[b1], ind$code[a1], years[j]),
                         note = sprintf("D%d", k), src = ind$code[a1])
  }
  # frozen values: the last value repeated for several years (outside the scope of TARP)
  nf <- 0
  until(40, function() {
    s <- pick_cell("interior"); if (is.null(s)) return(FALSE)
    i <- s[1]; j <- s[2]; v <- s[3]; L <- sample(3:5, 1)
    if (j + L > Tn) return(FALSE)
    js <- (j + 1):(j + L)
    if (!all(obs[i, js, v]) || any(used[i, js, v]) || any(Xclean[i, js, v] == Xclean[i, j, v])) return(FALSE)
    nf <<- nf + 1
    for (jj in js) record(i, jj, v, Xclean[i, j, v], "frozen value", sprintf("repeats %d", years[j]),
                          scope = FALSE, note = sprintf("F%02d", nf))
    TRUE
  })
  errors <- do.call(rbind, errs)

  # ---- tables -------------------------------------------------------------------
  wide <- function(A) {
    out <- data.frame(country = rep(ctry$country, each = Tn), region = rep(ctry$region, each = Tn),
                      year = rep(years, C), stringsAsFactors = FALSE)
    for (v in seq_len(V)) out[[ind$code[v]]] <- as.vector(t(A[, , v]))
    out
  }
  ev_cells <- which(nzchar(Eid) & obs, arr.ind = TRUE)
  truth <- rbind(
    data.frame(country = errors$country, year = errors$year, indicator = errors$indicator,
               truth = "data error", type = errors$error_type, id = errors$error_id,
               in_tarp_scope = errors$in_tarp_scope, stringsAsFactors = FALSE),
    data.frame(country = ctry$country[ev_cells[, 1]], year = years[ev_cells[, 2]],
               indicator = ind$code[ev_cells[, 3]], truth = "real event",
               type = events$type[match(Eid[ev_cells], events$event_id)], id = Eid[ev_cells],
               in_tarp_scope = TRUE, stringsAsFactors = FALSE))
  # an error placed inside a real event is an error first
  truth <- truth[!duplicated(truth[, c("country", "year", "indicator")]), ]
  truth <- truth[order(truth$truth, truth$country, truth$indicator, truth$year), ]; rownames(truth) <- NULL

  dict <- data.frame(indicator = ind$code, goal = ind$goal, goal_name = SDG_NAMES[ind$goal],
                     label = ind$label, unit = ind$unit,
                     lower_bound = ifelse(ind$form == "pct", 0, ifelse(ind$form == "log", 0, ind$lo)),
                     upper_bound = ifelse(ind$form == "pct", 100, ifelse(ind$form == "log", Inf, ind$hi)),
                     rises_with_development = ind$dir > 0, form = ind$form, stringsAsFactors = FALSE)
  # how much a clean series typically moves from one year to the next (median of the median
  # absolute change, as % of the series median), so the noise level of the benchmark is open
  dict$typical_yearly_change_pct <- vapply(seq_len(V), function(v) {
    m <- vapply(seq_len(C), function(i) {
      y <- Xclean[i, , v]; y <- y[!is.na(y)]
      if (length(y) < 3 || stats::median(abs(y)) == 0) NA_real_ else
        100 * stats::median(abs(diff(y))) / stats::median(abs(y))
    }, numeric(1))
    round(stats::median(m, na.rm = TRUE), 2)
  }, numeric(1))
  list(panel = wide(X), clean = wide(Xclean), dictionary = dict, countries = ctry,
       errors = errors, events = events, truth = truth,
       info = list(version = BENCHMARK_VERSION, seed = seed, years = range(years),
                   countries = C, indicators = V, cells = C * Tn * V,
                   observed = sum(obs), errors = nrow(errors), event_cells = nrow(ev_cells)))
}

# ---- writing the files -------------------------------------------------------
.bm_write_csv <- function(d, file) {
  # the same bytes on every system: "\n" line ends, numbers as R prints them, NA as empty
  esc <- function(s) ifelse(grepl("[\",\n]", s), paste0("\"", gsub("\"", "\"\"", s), "\""), s)
  cols <- lapply(d, function(z) {
    s <- if (is.numeric(z)) ifelse(is.na(z), "", ifelse(is.infinite(z), ifelse(z > 0, "Inf", "-Inf"),
                                                         format(z, digits = 15, scientific = FALSE, trim = TRUE, drop0trailing = TRUE)))
         else if (is.logical(z)) ifelse(is.na(z), "", ifelse(z, "TRUE", "FALSE"))
         else ifelse(is.na(z), "", esc(as.character(z)))
    s
  })
  lines <- c(paste(esc(names(d)), collapse = ","), do.call(paste, c(cols, sep = ",")))
  con <- file(file, "wb"); on.exit(close(con))
  writeLines(enc2utf8(lines), con, sep = "\n", useBytes = TRUE)
}

#' Write the benchmark as CSV files, and print the fingerprint of the panel
tarp_benchmark_write <- function(bm, dir = "tarp_benchmark") {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  files <- c(panel = "tarp_benchmark_panel.csv", clean = "tarp_benchmark_clean_panel.csv",
             dictionary = "tarp_benchmark_dictionary.csv", countries = "tarp_benchmark_countries.csv",
             errors = "tarp_benchmark_injected_errors.csv", events = "tarp_benchmark_real_events.csv",
             truth = "tarp_benchmark_truth.csv")
  for (k in names(files)) .bm_write_csv(bm[[k]], file.path(dir, files[[k]]))
  md5 <- unname(tools::md5sum(file.path(dir, files[["panel"]])))
  cat(sprintf("TARP benchmark %s (seed %d): %s countries x %d years x %d indicators, %s injected errors.\n",
              bm$info$version, bm$info$seed, bm$info$countries, diff(bm$info$years) + 1,
              bm$info$indicators, format(bm$info$errors, big.mark = ",")))
  cat(sprintf("Files written to %s\nFingerprint (MD5) of %s: %s\n", normalizePath(dir), files[["panel"]], md5))
  invisible(md5)
}

# run from the command line: Rscript tarp_benchmark_generator.R [folder]
if (sys.nframe() == 0L && !interactive()) {
  args <- commandArgs(trailingOnly = TRUE)
  tarp_benchmark_write(tarp_benchmark_generate(), if (length(args)) args[1] else "tarp_benchmark")
}
