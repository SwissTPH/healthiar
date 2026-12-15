# QUANTITATIVE TEST ############################################################

# Study: Karlinsky & Kobak (2021), eLife 10:e69336, doi:10.7554/eLife.69336.
# Expected deaths (baseline) of Ukraine in 2020 and 2021 for the estimation of
# excess mortality during the COVID-19 pandemic.
# Input: monthly deaths 2015-2019 of the World Mortality Dataset
# (github.com/akarlinsky/world_mortality, world_mortality.csv, commit e4117dd),
# summed per year.
# Expected: monthly baselines of the study (github.com/dkobak/excess-mortality,
# baselines-per-year.csv, commit 2f2c629), summed per year.
# Derivation: the study fits the monthly deaths 2015-2019 with ordinary least
# squares on a linear trend in year plus one indicator per month. With all
# 12 months in each year, the sum of the 12 monthly baselines equals the linear
# trend fitted to the annual deaths, i.e. project_bhd() with "linear" and
# without anchoring. Tolerance: the 12 monthly baselines are published with one
# decimal, so their sum can differ by up to 0.6 deaths (relative 1E-6)
testthat::test_that("results correct |project_bhd|linear|not_anchored|excess_mortality_study|", {

  output <-
    healthiar::project_bhd(
      bhd_rate_observed = c(594795, 583631, 574123, 587665, 581114),
      bhd_rate_metric_observed = "deaths",
      year_observed = 2015:2019,
      year_projected = 2020:2021,
      is_anchored = FALSE)

  testthat::expect_equal(
    object = output$bhd_main$bhd_rate[output$bhd_main$type == "projected"],
    expected = c(577267.2, 574934.4),
    tolerance = 1E-6
  )
})

# Study: Fracheboud et al. (2004), Br J Cancer 91(5):861-867,
# doi:10.1038/sj.bjc.6602075.
# Breast cancer incidence in the Netherlands (nine regions), all ages,
# 1989-1997, with the estimated annual percentage change (EAPC) from a
# regression of the natural logarithm of the rate on the year
# (t distribution for the confidence interval).
# Input: age-standardised incidence rates per 100 000 woman-years
# (Table 1 of the study).
# Expected: EAPC with 95% confidence interval, 2.46% (0.98-3.96%)
# (Table 1 of the study).
# Tolerance: published with two decimals
testthat::test_that("results correct |project_bhd|log_linear|annual_change|trend_study|", {

  output <-
    healthiar::project_bhd(
      bhd_rate_observed = c(103.1, 108.8, 114.5, 123.5, 127.3, 129.8, 124.0,
                            125.8, 126.3),
      bhd_rate_metric_observed = "cases_per_100k_inhab",
      year_observed = 1989:1997,
      year_projected = 1998,
      trend_model = "log_linear")

  testthat::expect_equal(
    object =
      output$bhd_detailed |>
      dplyr::select(annual_change, annual_change_lower, annual_change_upper) |>
      unlist(use.names = FALSE),
    expected = c(2.46, 0.98, 3.96),
    tolerance = 1E-3
  )
})

# Hand calculation with an exactly log-linear trend (+2% per year).
# The log-linear trend fits the data exactly, so all residuals are 0, the
# smearing factor is exp(0) = 1 and the projected rates continue the trend:
#   2023: 800 * 1.02^8, 2024: 800 * 1.02^9, 2025: 800 * 1.02^10
testthat::test_that("results the same |project_bhd|log_linear|hand_calculation|", {

  output <-
    healthiar::project_bhd(
      bhd_observed = 800 * 1.02^(0:7),
      population_observed = rep(100000, 8),
      year_observed = 2015:2022,
      year_projected = 2023:2025,
      trend_model = "log_linear")

  testthat::expect_equal(
    object = output$bhd_main$bhd_rate[output$bhd_main$type == "projected"],
    expected = 800 * 1.02^(8:10)
  )
})

# Study: Karlinsky & Kobak (2021), eLife 10:e69336, doi:10.7554/eLife.69336.
# Same input as the first test (Ukraine, annual deaths 2015-2019), but with
# anchoring to the deaths observed in 2019 (581 114).
# Derivation from the baselines of the study (b2020 = 577 267.2,
# b2021 = 574 934.4, see first test):
# - The baselines lie on a straight line, so the fitted value of 2019 is
#   2 x b2020 - b2021 = 579600.0
# - Anchoring adds the difference between observed and fitted 2019:
#   581114 - 579600.0 = 1514.0
# - Expected: 2020: 577267.2 + 1514.0 = 578781.2
#             2021: 574934.4 + 1514.0 = 576448.4
# Tolerance: up to 4 rounded baselines enter the expected values, i.e. up to
# 2.4 deaths (relative 5E-6)
testthat::test_that("results correct |project_bhd|linear|anchoring|excess_mortality_study|", {

  output <-
    healthiar::project_bhd(
      bhd_rate_observed = c(594795, 583631, 574123, 587665, 581114),
      bhd_rate_metric_observed = "deaths",
      year_observed = 2015:2019,
      year_projected = 2020:2021)

  testthat::expect_equal(
    object = output$bhd_main$bhd_rate[output$bhd_main$type == "projected"],
    expected = c(578781.2, 576448.4),
    tolerance = 5E-6
  )
})

# Source: European Centre for Disease Prevention and Control (ECDC) (2023),
# Trend analysis guidance for surveillance data, Part C, section 2.3,
# https://www.ecdc.europa.eu/sites/default/files/documents/trends-analysis-guidance-jan23.pdf.
# Worked example with illustrative (not real) data of a "disease X",
# 2005-2016: linear regression of the rate per 100 000 on the year.
# Input: cases and population per year (Table 11 of the guidance).
# Expected: slope with 95% confidence interval, -0.408 (-0.487 to -0.329)
# cases per 100 000 per year (Table 12 of the guidance).
# Tolerance: published with three decimals
testthat::test_that("results correct |project_bhd|linear|annual_change|trend_guidance|", {

  output <-
    healthiar::project_bhd(
      bhd_observed = c(221, 225, 225, 223, 222, 206, 203, 195, 182, 164, 158,
                       150),
      population_observed = c(2001068, 2021554, 2034601, 2045570, 2054662,
                              2066919, 2085989, 2097938, 2108507, 2119017,
                              2126017, 2132917),
      year_observed = 2005:2016,
      year_projected = 2017,
      trend_model = "linear")

  testthat::expect_equal(
    object =
      output$bhd_detailed |>
      dplyr::select(annual_change, annual_change_lower, annual_change_upper) |>
      unlist(use.names = FALSE),
    expected = c(-0.408, -0.487, -0.329),
    tolerance = 1E-3
  )
})

# Study: Alahmad et al. (2021), BMC Public Health 21:1668,
# doi:10.1186/s12889-021-11693-w.
# Expected deaths of Kuwaitis in 2020 with the simple averaging method, i.e.
# the mean of the deaths in 2015-2019, i.e. project_bhd() with "constant"
# and without anchoring.
# Input: deaths of Kuwaitis 2015-2019 (Table 1 of the study).
# Expected: 3450 deaths (Table 2 of the study, simple averaging estimate).
# Tolerance: the study publishes whole numbers, so the expected value can
# differ by up to 0.5 deaths (relative 1.5E-4)
testthat::test_that("results correct |project_bhd|constant|not_anchored|excess_mortality_study|", {

  output <-
    healthiar::project_bhd(
      bhd_rate_observed = c(3261, 3439, 3432, 3433, 3687),
      bhd_rate_metric_observed = "deaths",
      year_observed = 2015:2019,
      year_projected = 2020,
      trend_model = "constant",
      is_anchored = FALSE)

  testthat::expect_equal(
    object = output$bhd_main$bhd_rate[output$bhd_main$type == "projected"],
    expected = 3450,
    tolerance = 1.5E-4
  )
})

# Hand calculation: with "constant" and anchoring, the projected rate is the
# rate of the last observed year, i.e. 860
testthat::test_that("results the same |project_bhd|constant|anchored|", {

  output <-
    healthiar::project_bhd(
      bhd_rate_observed = c(820, 815, 830, 825, 840, 760, 870, 860),
      bhd_rate_metric_observed = "cases_per_100k_inhab",
      year_observed = 2015:2022,
      year_projected = 2023:2024,
      trend_model = "constant")

  testthat::expect_equal(
    object = output$bhd_main$bhd_rate[output$bhd_main$type == "projected"],
    expected = c(860, 860)
  )
})

# Study: Fracheboud et al. (2004), Br J Cancer 91(5):861-867,
# doi:10.1038/sj.bjc.6602075 (same input as the test
# |log_linear|annual_change|trend_study|).
# Expected: EAPC, 2.46% (Table 1 of the study).
# Derivation: EAPC = 100 x (exp(slope) - 1). With anchoring, the projection
# is the fitted trend multiplied by a constant ratio (the smearing factor
# cancels out), so each projected rate divided by the one of the year before
# is exp(slope) = 1 + EAPC / 100 = 1.0246.
# Tolerance: the EAPC is published with two decimals, i.e. the ratio can
# differ by up to 0.00005 (relative 5E-5)
testthat::test_that("results correct |project_bhd|log_linear|anchoring|trend_study|", {

  output <-
    healthiar::project_bhd(
      bhd_rate_observed = c(103.1, 108.8, 114.5, 123.5, 127.3, 129.8, 124.0,
                            125.8, 126.3),
      bhd_rate_metric_observed = "cases_per_100k_inhab",
      year_observed = 1989:1997,
      year_projected = 1998:2000,
      trend_model = "log_linear")

  projected_rate <-
    output$bhd_main$bhd_rate[output$bhd_main$type == "projected"]

  testthat::expect_equal(
    object = projected_rate[-1] / projected_rate[-3],
    expected = c(1.0246, 1.0246),
    tolerance = 5E-5
  )
})

# Study: Nascimento et al. (2026), Cureus 18(11):e119118,
# doi:10.7759/cureus.119118.
# Hospitalizations for postpartum hemorrhage per live births in Espirito Santo
# (Brazil), 2010-2024, fitted with a quasi-Poisson regression of the
# hospitalizations on the year with log(live births) as offset.
# Input: hospitalizations and live births per year (Table 1 of the study).
# Expected: annual percentage change (APC) of the quasi-Poisson model,
# 9.36% (Table 2 of the study).
# Derivation: APC = 100 x (exp(slope) - 1). With anchoring, the projection
# is the fitted trend multiplied by a constant ratio, so each projected rate
# divided by the one of the year before is exp(slope) = 1 + APC / 100 = 1.0936.
# Tolerance: the APC is published with two decimals, i.e. the ratio can differ
# by up to 0.00005 (relative 5E-5)
testthat::test_that("results correct |project_bhd|quasi_poisson|anchoring|trend_study|", {

  output <-
    healthiar::project_bhd(
      bhd_observed = c(20, 11, 18, 22, 16, 39, 36, 52, 73, 67, 39, 53, 49, 54, 52),
      population_observed = c(51853, 53053, 52835, 54065, 56548, 56941, 53413,
                              55846, 56721, 54925, 53767, 52493, 51729, 52187,
                              49937),
      year_observed = 2010:2024,
      year_projected = 2025:2027,
      trend_model = "quasi_poisson")

  projected_rate <-
    output$bhd_main$bhd_rate[output$bhd_main$type == "projected"]

  testthat::expect_equal(
    object = projected_rate[-1] / projected_rate[-3],
    expected = c(1.0936, 1.0936),
    tolerance = 5E-5
  )
})

# Study: Nascimento et al. (2026), Cureus 18(11):e119118,
# doi:10.7759/cureus.119118 (same input as the test above).
# Expected: annual percentage change of the quasi-Poisson model with 95%
# confidence interval, 9.36% (4.57-14.37%) (Table 2 of the study).
# Tolerance: published with two decimals
testthat::test_that("results correct |project_bhd|quasi_poisson|annual_change|trend_study|", {

  output <-
    healthiar::project_bhd(
      bhd_observed = c(20, 11, 18, 22, 16, 39, 36, 52, 73, 67, 39, 53, 49, 54, 52),
      population_observed = c(51853, 53053, 52835, 54065, 56548, 56941, 53413,
                              55846, 56721, 54925, 53767, 52493, 51729, 52187,
                              49937),
      year_observed = 2010:2024,
      year_projected = 2025,
      trend_model = "quasi_poisson")

  testthat::expect_equal(
    object =
      output$bhd_detailed |>
      dplyr::select(annual_change, annual_change_lower, annual_change_upper) |>
      unlist(use.names = FALSE),
    expected = c(9.36, 4.57, 14.37),
    tolerance = 1E-3
  )
})

# The confidence interval of the quasi-Poisson projection uses the
# t distribution (the dispersion is estimated from the data) on the link
# scale and is multiplied by the anchoring factor as the projected rate
testthat::test_that("results the same |project_bhd|quasi_poisson_confidence_interval|", {

  bhd <- c(820, 740, 910, 780, 900, 790, 960, 850)
  population <- seq(100000, 107000, 1000)
  year <- 2015:2022

  fit <-
    stats::glm(bhd ~ year + offset(log(population)),
               family = stats::quasipoisson)

  # Factor of the anchoring (observed divided by fitted rate of 2022)
  factor_2022 <-
    (bhd[8] / population[8] * 1E5) /
    (unname(stats::predict(
      fit,
      newdata = data.frame(year = 2022, population = population[8]),
      type = "response")) / population[8] * 1E5)

  # Logarithm of the rate per inhabitant (population = 1)
  prediction <-
    stats::predict(
      fit,
      newdata = data.frame(year = 2023:2025, population = 1),
      type = "link",
      se.fit = TRUE)
  t_value <- stats::qt(0.975, df = length(year) - 2)

  projected <-
    healthiar::project_bhd(
      bhd_observed = bhd,
      population_observed = population,
      year_observed = year,
      year_projected = 2023:2025,
      trend_model = "quasi_poisson")$bhd_main |>
    dplyr::filter(type == "projected")

  testthat::expect_equal(
    object = projected$bhd_rate_lower,
    expected =
      unname(exp(prediction$fit - t_value * prediction$se.fit)) * 1E5 * factor_2022
  )

  testthat::expect_equal(
    object = projected$bhd_rate_upper,
    expected =
      unname(exp(prediction$fit + t_value * prediction$se.fit)) * 1E5 * factor_2022
  )
})

# The confidence interval of the log-linear projection is the confidence
# interval of the linear regression on the log scale, back-transformed with
# the smearing factor and multiplied by the anchoring factor as the
# projected rate
testthat::test_that("results the same |project_bhd|log_linear_confidence_interval|", {

  bhd <- c(820, 740, 910, 780, 900, 790, 960, 850)
  year <- 2015:2022

  fit <- stats::lm(log(bhd) ~ year)
  smear <- mean(exp(stats::residuals(fit)))

  # Factor of the anchoring (observed divided by fitted rate of 2022)
  factor_2022 <-
    bhd[8] /
    (exp(unname(stats::predict(fit, newdata = data.frame(year = 2022)))) * smear)

  prediction <-
    stats::predict(fit, newdata = data.frame(year = 2023:2025),
                   interval = "confidence")

  projected <-
    healthiar::project_bhd(
      bhd_observed = bhd,
      population_observed = rep(100000, 8),
      year_observed = year,
      year_projected = 2023:2025,
      trend_model = "log_linear")$bhd_main |>
    dplyr::filter(type == "projected")

  testthat::expect_equal(
    object = projected$bhd_rate_lower,
    expected = unname(exp(prediction[, "lwr"])) * smear * factor_2022
  )

  testthat::expect_equal(
    object = projected$bhd_rate_upper,
    expected = unname(exp(prediction[, "upr"])) * smear * factor_2022
  )
})

# With cases that are not overdispersed (variance < mean), the quasi-Poisson
# trend has to work without warnings. The negative binomial regression used
# before gave the warning "iteration limit reached" in this case
testthat::test_that("results the same |project_bhd|quasi_poisson|no_overdispersion|", {

  testthat::expect_no_warning(
    object =
      healthiar::project_bhd(
        bhd_observed = c(820, 815, 830, 825, 840, 835, 870, 860), # variance < mean
        population_observed = seq(100000, 107000, 1000),
        year_observed = 2015:2022,
        year_projected = 2023:2025,
        trend_model = "quasi_poisson")
  )
})

# "quasi_poisson" is meant for few cases with zeros. With zeros in the
# observed years (but not in the anchor year), it has to work without
# warnings and give the hand-fitted quasi-Poisson projection
testthat::test_that("results the same |project_bhd|quasi_poisson|zeros|", {

  bhd <- c(3, 0, 2, 1, 0, 2, 1, 1)
  population <- rep(100000, 8)
  year <- 2015:2022

  fit <-
    stats::glm(bhd ~ year + offset(log(population)),
               family = stats::quasipoisson)

  # Factor of the anchoring (observed divided by fitted rate of 2022)
  factor_2022 <-
    bhd[8] /
    unname(stats::predict(
      fit,
      newdata = data.frame(year = 2022, population = population[8]),
      type = "response"))

  testthat::expect_no_warning(
    object =
      output <-
      healthiar::project_bhd(
        bhd_observed = bhd,
        population_observed = population,
        year_observed = year,
        year_projected = 2023:2025,
        trend_model = "quasi_poisson")
  )

  testthat::expect_equal(
    object =
      output$bhd_main |>
      dplyr::filter(type == "projected") |>
      dplyr::pull(bhd_rate),
    expected =
      unname(stats::predict(
        fit,
        newdata = data.frame(year = 2023:2025, population = 1),
        type = "response")) * 1E5 * factor_2022
  )
})

# An excluded year must not influence the projection, i.e. the result has to
# be the same as if that year had not been entered
testthat::test_that("results the same |project_bhd|years_excluded|", {

  bhd <- c(820, 815, 830, 825, 840, 600, 870, 860) # 2020 is an outlier
  year <- 2015:2022

  projected <- function(output){
    output$bhd_main |> dplyr::filter(type == "projected") |> dplyr::pull(bhd_rate)
  }

  testthat::expect_equal(
    object =
      projected(healthiar::project_bhd(
        bhd_observed = bhd,
        population_observed = rep(100000, 8),
        year_observed = year,
        year_projected = 2023:2025,
        years_excluded = 2020)),
    expected =
      projected(healthiar::project_bhd(
        bhd_observed = bhd[year != 2020],
        population_observed = rep(100000, 7),
        year_observed = year[year != 2020],
        year_projected = 2023:2025))
  )
})

# If the last observed year has no value (NA), the projection is anchored to
# the last year with a value. The result has to be the same as if the last
# year had not been entered, for all three models of the time trend
testthat::test_that("results the same |project_bhd|na_in_last_year|", {

  bhd <- c(820, 740, 910, 780, 900, 790, 960, NA) # no value in 2022
  population <- seq(100000, 107000, 1000)
  year <- 2015:2022

  projected <- function(output){
    output$bhd_main |> dplyr::filter(type == "projected") |> dplyr::pull(bhd_rate)
  }

  for (trend_model in c("linear", "log_linear", "quasi_poisson")) {

    testthat::expect_equal(
      object =
        projected(suppressWarnings(healthiar::project_bhd(
          bhd_observed = bhd,
          population_observed = population,
          year_observed = year,
          year_projected = 2023:2025,
          trend_model = trend_model))),
      expected =
        projected(healthiar::project_bhd(
          bhd_observed = bhd[1:7],
          population_observed = population[1:7],
          year_observed = year[1:7],
          year_projected = 2023:2025,
          trend_model = trend_model))
    )
  }
})

# A separate trend is fitted for each age group, so the result for each age
# group has to be the same as when projecting it alone
testthat::test_that("results the same |project_bhd|age_group|", {

  bhd_young <- c(820, 815, 830, 825, 840, 835, 870, 860)
  bhd_old <- c(3000, 3100, 3050, 3200, 3150, 3300, 3250, 3400)

  output <-
    healthiar::project_bhd(
      bhd_observed = c(bhd_young, bhd_old),
      population_observed = rep(100000, 16),
      year_observed = rep(2015:2022, 2),
      age_group_observed = rep(c("0-64", "65+"), each = 8),
      year_projected = 2023:2025)

  output_old <-
    healthiar::project_bhd(
      bhd_observed = bhd_old,
      population_observed = rep(100000, 8),
      year_observed = 2015:2022,
      year_projected = 2023:2025)

  testthat::expect_equal(
    object =
      output$bhd_main |>
      dplyr::filter(type == "projected", age_group == "65+") |>
      dplyr::pull(bhd_rate),
    expected =
      output_old$bhd_main |>
      dplyr::filter(type == "projected") |>
      dplyr::pull(bhd_rate)
  )
})

# A separate trend is also fitted for each sex and health outcome, so the result for
# each group has to be the same as when projecting it alone. The warning
# about negative rates only names the group concerned
testthat::test_that("results the same |project_bhd|sex_and_health_outcome|", {

  bhd_female_deaths <- c(820, 815, 830, 825, 840, 835, 870, 860)
  bhd_male_deaths <- c(50, 40, 30, 20, 15, 10, 5, 3) # below 0 with "linear"
  bhd_female_admissions <- c(3000, 3100, 3050, 3200, 3150, 3300, 3250, 3400)

  testthat::expect_warning(
    object =
      output <-
      healthiar::project_bhd(
        bhd_observed = c(bhd_female_deaths, bhd_male_deaths, bhd_female_admissions),
        population_observed = rep(100000, 24),
        year_observed = rep(2015:2022, 3),
        sex_observed = rep(c("female", "male", "female"), each = 8),
        health_outcome_observed = rep(c("deaths", "deaths", "admissions"), each = 8),
        year_projected = 2023:2025),
    regexp = "Projected rates below 0 for: health_outcome = deaths, sex = male. Consider",
    fixed = TRUE
  )

  projected_alone <- function(bhd){
    suppressWarnings(healthiar::project_bhd(
      bhd_observed = bhd,
      population_observed = rep(100000, 8),
      year_observed = 2015:2022,
      year_projected = 2023:2025))$bhd_main |>
      dplyr::filter(type == "projected") |>
      dplyr::pull(bhd_rate)
  }

  projected_group <- function(sex_value, health_outcome_value){
    output$bhd_main |>
      dplyr::filter(type == "projected",
                    sex == sex_value, health_outcome == health_outcome_value) |>
      dplyr::pull(bhd_rate)
  }

  testthat::expect_equal(
    object = projected_group("female", "deaths"),
    expected = projected_alone(bhd_female_deaths)
  )

  testthat::expect_equal(
    object = projected_group("male", "deaths"),
    expected = projected_alone(bhd_male_deaths)
  )

  testthat::expect_equal(
    object = projected_group("female", "admissions"),
    expected = projected_alone(bhd_female_admissions)
  )
})

# age_group keeps its type (here numeric) and the order of the input
# (here not sorted)
testthat::test_that("results the same |project_bhd|age_group_type|", {

  output <-
    healthiar::project_bhd(
      bhd_observed = rep(c(820, 815, 830, 825, 840, 835, 870, 860), 3),
      population_observed = rep(100000, 24),
      year_observed = rep(2015:2022, 3),
      age_group_observed = rep(c(65, 0, 15), each = 8),
      year_projected = 2023:2025)

  testthat::expect_true(
    object = is.numeric(output$bhd_main$age_group)
  )

  testthat::expect_equal(
    object = unique(output$bhd_main$age_group),
    expected = c(65, 0, 15)
  )
})

# Entering the rates instead of the cases has to give the same projected rates
testthat::test_that("results the same |project_bhd|bhd_rate_observed|", {

  bhd <- c(820, 815, 830, 825, 840, 835, 870, 860)
  population <- seq(100000, 107000, 1000)

  projected <- function(output){
    output$bhd_main |> dplyr::filter(type == "projected") |> dplyr::pull(bhd_rate)
  }

  testthat::expect_equal(
    object =
      projected(healthiar::project_bhd(
        bhd_rate_observed = bhd / population * 1E5,
        bhd_rate_metric_observed = "cases_per_100k_inhab",
        year_observed = 2015:2022,
        year_projected = 2023:2025)),
    expected =
      projected(healthiar::project_bhd(
        bhd_observed = bhd,
        population_observed = population,
        year_observed = 2015:2022,
        year_projected = 2023:2025))
  )
})

# Rates entered with another metric are projected in that metric, so the
# projected rows have to keep the metric of the observed rows.
# Previously they were always labelled "cases_per_100k_inhab"
testthat::test_that("results the same |project_bhd|bhd_rate_metric_observed|", {

  output <-
    healthiar::project_bhd(
      bhd_rate_observed = seq(8.0, 8.7, 0.1),
      bhd_rate_metric_observed = "cases_per_1000_inhab",
      year_observed = 2015:2022,
      year_projected = 2023:2025)

  testthat::expect_equal(
    object = unique(output$bhd_main$bhd_rate_metric),
    expected = "cases_per_1000_inhab"
  )
})

# Without age_group_observed, sex_observed and health_outcome_observed (default
# NULL), there is no stratification and these columns are not in the output
testthat::test_that("results the same |project_bhd|default_null|", {

  output <-
    healthiar::project_bhd(
      bhd_observed = seq(800, 870, 10),
      population_observed = rep(100000, 8),
      year_observed = 2015:2022,
      year_projected = 2023:2025)

  testthat::expect_false(
    object =
      any(c("health_outcome", "sex", "age_group") %in% names(output$bhd_main))
  )
})

# The confidence interval of the projected rates has to contain the
# projected rate, for all three models of the time trend
testthat::test_that("results the same |project_bhd|confidence_interval|", {

  for (trend_model in c("linear", "log_linear", "quasi_poisson")) {

    projected <-
      healthiar::project_bhd(
        bhd_observed = c(820, 740, 910, 780, 900, 790, 960, 850),
        population_observed = seq(100000, 107000, 1000),
        year_observed = 2015:2022,
        year_projected = 2023:2025,
        trend_model = trend_model)$bhd_main |>
      dplyr::filter(type == "projected")

    testthat::expect_true(
      object =
        all(projected$bhd_rate_lower <= projected$bhd_rate) &&
        all(projected$bhd_rate <= projected$bhd_rate_upper)
    )
  }
})

# The same has to hold if small and falling rates are projected below 0
# (with a warning), i.e. the lower limit must not be cut at 0
testthat::test_that("results the same |project_bhd|confidence_interval_negative_rates|", {

  for (trend_model in c("linear", "log_linear", "quasi_poisson")) {

    projected <-
      suppressWarnings(healthiar::project_bhd(
        bhd_observed = c(50, 40, 30, 20, 15, 10, 5, 3),
        population_observed = rep(100000, 8),
        year_observed = 2015:2022,
        year_projected = 2023:2025,
        trend_model = trend_model))$bhd_main |>
      dplyr::filter(type == "projected")

    testthat::expect_true(
      object =
        all(projected$bhd_rate_lower <= projected$bhd_rate) &&
        all(projected$bhd_rate <= projected$bhd_rate_upper)
    )
  }
})

# With the multiplicative anchoring, small and falling rates stay above 0
# with "log_linear" and "quasi_poisson" (with the additive anchoring used
# before, they were projected below 0)
testthat::test_that("results the same |project_bhd|log_scale_rates_above_0|", {

  for (trend_model in c("log_linear", "quasi_poisson")) {

    projected <-
      healthiar::project_bhd(
        bhd_observed = c(50, 40, 30, 20, 15, 10, 5, 3),
        population_observed = rep(100000, 8),
        year_observed = 2015:2022,
        year_projected = 2023:2027,
        trend_model = trend_model)$bhd_main |>
      dplyr::filter(type == "projected")

    testthat::expect_true(
      object = all(projected$bhd_rate_lower > 0)
    )
  }
})

# Real data: deaths and mid-year population of Switzerland by sex and age group
# (0-64, 65-79, 80+) in 2014-2024 from Eurostat (built by
# data-raw/eurostat_ch_2014_2024.R). The years of the COVID-19 pandemic
# (2020-2022) are excluded. For each of the 6 groups and each trend model, the
# projection has to equal the trend fitted by hand to that group, anchored to
# the rate of 2024
testthat::test_that("results the same |project_bhd|real_data|", {

  data <- readRDS(testthat::test_path("testdata", "eurostat_ch_2014_2024.rds"))

  years_excluded <- 2020:2022
  year_projected <- 2025:2027

  # Projection of one group by hand
  project_by_hand <- function(group, trend_model){

    fit_data <-
      group |>
      dplyr::filter(!year %in% years_excluded) |>
      dplyr::mutate(rate = deaths / population * 1E5)
    anchor_rate <- fit_data$rate[fit_data$year == 2024]
    new_years <- data.frame(year = c(2024, year_projected), population = 1)

    if (trend_model == "linear") {
      fit <- stats::lm(rate ~ year, data = fit_data)
      pred <- unname(stats::predict(fit, newdata = new_years))
      pred[-1] + (anchor_rate - pred[1])
    } else if (trend_model == "log_linear") {
      fit <- stats::lm(log(rate) ~ year, data = fit_data)
      smear <- mean(exp(stats::residuals(fit)))
      pred <- exp(unname(stats::predict(fit, newdata = new_years))) * smear
      pred[-1] * anchor_rate / pred[1]
    } else {
      fit <-
        stats::glm(deaths ~ year + offset(log(population)),
                   family = stats::quasipoisson, data = fit_data)
      pred <-
        unname(stats::predict(fit, newdata = new_years, type = "response")) * 1E5
      pred[-1] * anchor_rate / pred[1]
    }
  }

  for (trend_model in c("linear", "log_linear", "quasi_poisson")) {

    projected <-
      healthiar::project_bhd(
        bhd_observed = data$deaths,
        population_observed = data$population,
        sex_observed = data$sex,
        age_group_observed = data$age_group,
        year_observed = data$year,
        year_projected = year_projected,
        years_excluded = years_excluded,
        trend_model = trend_model)$bhd_main |>
      dplyr::filter(type == "projected") |>
      dplyr::arrange(sex, age_group, year)

    expected <-
      data |>
      dplyr::arrange(sex, age_group, year) |>
      split(~ sex + age_group, drop = TRUE, lex.order = TRUE) |>
      lapply(project_by_hand, trend_model = trend_model) |>
      unlist(use.names = FALSE)

    testthat::expect_equal(
      object = projected$bhd_rate,
      expected = expected
    )
  }
})

# Without anchoring, the projection and its confidence interval are the
# prediction of the fitted trend without shift (for "log_linear" with the
# smearing estimate)
testthat::test_that("results the same |project_bhd|not_anchored|", {

  bhd <- c(820, 815, 830, 825, 840, 835, 870, 860)
  population <- seq(100000, 107000, 1000)
  year <- 2015:2022
  rate <- bhd / population * 1E5
  new_years <- data.frame(year = 2023:2025, population = 1E5)

  # linear
  fit <- stats::lm(rate ~ year)
  pred <- stats::predict(fit, newdata = new_years, interval = "confidence")
  expected_linear <- unname(pred)

  # log_linear
  fit <- stats::lm(log(rate) ~ year)
  smear <- mean(exp(stats::residuals(fit)))
  pred <- stats::predict(fit, newdata = new_years, interval = "confidence")
  expected_log_linear <- unname(exp(pred) * smear)

  # quasi_poisson
  fit <-
    stats::glm(bhd ~ year + offset(log(population)),
               family = stats::quasipoisson)
  pred <- stats::predict(fit, newdata = new_years, type = "link", se.fit = TRUE)
  t_value <- stats::qt(0.975, df = stats::df.residual(fit))
  expected_quasi_poisson <-
    unname(exp(cbind(pred$fit,
                     pred$fit - t_value * pred$se.fit,
                     pred$fit + t_value * pred$se.fit)))

  expected <-
    list(linear = expected_linear,
         log_linear = expected_log_linear,
         quasi_poisson = expected_quasi_poisson)

  for (trend_model in names(expected)) {

    projected <-
      healthiar::project_bhd(
        bhd_observed = bhd,
        population_observed = population,
        year_observed = year,
        year_projected = 2023:2025,
        trend_model = trend_model,
        is_anchored = FALSE)$bhd_main |>
      dplyr::filter(type == "projected")

    testthat::expect_equal(
      object =
        unname(as.matrix(
          projected[, c("bhd_rate", "bhd_rate_lower", "bhd_rate_upper")])),
      expected = expected[[trend_model]]
    )
  }
})

# The warnings about the anchor year are not relevant without anchoring
testthat::test_that("results the same |project_bhd|not_anchored|no_warning|", {

  # No value in the last observed year
  testthat::expect_no_warning(
    object =
      healthiar::project_bhd(
        bhd_observed = c(820, 740, 910, 780, 900, 790, 960, NA),
        population_observed = seq(100000, 107000, 1000),
        year_observed = 2015:2022,
        year_projected = 2023:2025,
        is_anchored = FALSE)
  )

  # Rate of 0 in the anchor year with "quasi_poisson"
  testthat::expect_no_warning(
    object =
      healthiar::project_bhd(
        bhd_observed = c(5, 4, 4, 3, 2, 2, 1, 0),
        population_observed = rep(100000, 8),
        year_observed = 2015:2022,
        year_projected = 2023:2025,
        trend_model = "quasi_poisson",
        is_anchored = FALSE)
  )
})

# With population_projected, the projected cases are the projected rates
# multiplied by the projected population. 4 groups with exactly linear trends
# (+10 per year), entered by sex (male first) and age group ("65+" first).
# population_projected is entered in reverse order: the values are matched by
# year_projected, age_group_projected and sex_projected, not by
# position. E.g. male, 65+, 2023:
#   rate = 100 + 80 = 180, bhd = 180 * 1000 / 100 000 = 1.8
testthat::test_that("results the same |project_bhd|population_projected|", {

  base <- c(100, 800, 200, 900)

  expected <-
    tibble::tibble(
      sex = rep(c("male", "female"), each = 4),
      age_group = rep(rep(c("65+", "0-64"), each = 2), times = 2),
      year = rep(2023:2024, times = 4),
      population = seq(1000, 8000, 1000),
      bhd = (rep(base, each = 2) + rep(c(80, 90), times = 4)) *
        population / 1E5)

  output <-
    healthiar::project_bhd(
      bhd_observed = as.vector(sapply(base, function(b) b + seq(0, 70, 10))),
      population_observed = rep(100000, 32),
      sex_observed = rep(c("male", "female"), each = 16),
      age_group_observed = rep(rep(c("65+", "0-64"), each = 8), times = 2),
      year_observed = rep(2015:2022, times = 4),
      population_projected = rev(expected$population),
      year_projected = rev(expected$year),
      age_group_projected = rev(expected$age_group),
      sex_projected = rev(expected$sex))$bhd_main |>
    dplyr::filter(type == "projected")

  testthat::expect_equal(
    object =
      output |>
      dplyr::select(sex, age_group, year, population, bhd) |>
      dplyr::arrange(sex, age_group, year),
    expected =
      expected |>
      dplyr::arrange(sex, age_group, year)
  )
})

# The same population is used for all health outcomes, and the confidence interval
# of the cases is the confidence interval of the rates multiplied by the
# population
testthat::test_that("results the same |project_bhd|population_projected|health_outcome|", {

  population_projected <- c(104000, 104500, 105000)

  projected <-
    healthiar::project_bhd(
      bhd_observed = c(820, 815, 830, 825, 840, 835, 870, 860,
              310, 290, 305, 300, 280, 295, 285, 270),
      population_observed = rep(seq(100000, 107000, 1000), times = 2),
      health_outcome_observed = rep(c("deaths", "hospital_admissions"), each = 8),
      year_observed = rep(2015:2022, times = 2),
      population_projected = population_projected,
      year_projected = 2023:2025)$bhd_main |>
    dplyr::filter(type == "projected")

  testthat::expect_equal(
    object =
      as.matrix(projected[, c("bhd", "bhd_lower", "bhd_upper")]),
    expected =
      as.matrix(projected[, c("bhd_rate", "bhd_rate_lower", "bhd_rate_upper")] *
                  rep(population_projected, times = 2) / 1E5),
    ignore_attr = TRUE
  )
})

# Without population_projected, the columns of the cases contain the entered
# values in the observed years and NA in the projected years
testthat::test_that("results the same |project_bhd|population_projected|not_entered|", {

  bhd <- seq(800, 870, 10)
  population_observed <- seq(100000, 107000, 1000)

  output <-
    healthiar::project_bhd(
      bhd_observed = bhd,
      population_observed = population_observed,
      year_observed = 2015:2022,
      year_projected = 2023:2025)$bhd_main

  testthat::expect_equal(
    object =
      output |>
      dplyr::select(population, bhd, bhd_lower, bhd_upper),
    expected =
      tibble::tibble(
        population = c(population_observed, rep(NA, 3)),
        bhd = c(bhd, rep(NA, 3)),
        bhd_lower = NA_real_,
        bhd_upper = NA_real_)
  )
})

# ERROR OR WARNING ########
## ERROR #########

testthat::test_that("error if year_observed or year_projected missing|project_bhd", {

  testthat::expect_error(
    object =
      healthiar::project_bhd(
        bhd_observed = seq(800, 870, 10),
        population_observed = rep(100000, 8),
        year_observed = 2015:2022), # year_projected missing
    regexp = "year_observed and year_projected must be entered."
  )
})

testthat::test_that("error if not numeric|project_bhd", {

  testthat::expect_error(
    object =
      healthiar::project_bhd(
        bhd_observed = as.character(seq(800, 870, 10)), # should be numeric
        population_observed = rep(100000, 8),
        year_observed = 2015:2022,
        year_projected = 2023:2025),
    regexp = "bhd_observed must contain numeric value"
  )
})

testthat::test_that("error if NA in year_observed|project_bhd", {

  testthat::expect_error(
    object =
      healthiar::project_bhd(
        bhd_observed = seq(800, 870, 10),
        population_observed = rep(100000, 8),
        year_observed = c(2015:2021, NA), # NA in year
        year_projected = c(2023, NA)), # and in year_projected
    regexp = "The following arguments must not contain NA: year_observed, year_projected.",
    fixed = TRUE
  )
})

testthat::test_that("error if year_projected not whole number|project_bhd", {

  testthat::expect_error(
    object =
      healthiar::project_bhd(
        bhd_observed = seq(800, 870, 10),
        population_observed = rep(100000, 8),
        year_observed = 2015:2022,
        year_projected = 2023.5), # not a whole number
    regexp = "year_projected must contain whole numeric value"
  )
})

testthat::test_that("error if bhd_observed lower than 0|project_bhd", {

  testthat::expect_error(
    object =
      healthiar::project_bhd(
        bhd_observed = c(-800, seq(810, 870, 10)), # negative value
        population_observed = rep(100000, 8),
        year_observed = 2015:2022,
        year_projected = 2023:2025),
    regexp = "The value\\(s\\) of bhd_observed must be 0 or higher."
  )
})

testthat::test_that("error if population is 0|project_bhd", {

  testthat::expect_error(
    object =
      healthiar::project_bhd(
        bhd_observed = seq(800, 870, 10),
        population_observed = c(0, rep(100000, 7)), # 0 should not be there
        year_observed = 2015:2022,
        year_projected = 2023:2025),
    regexp = "The value\\(s\\) of population_observed must be higher than 0."
  )
})

testthat::test_that("error if trend_model not an option|project_bhd", {

  testthat::expect_error(
    object =
      healthiar::project_bhd(
        bhd_observed = seq(800, 870, 10),
        population_observed = rep(100000, 8),
        year_observed = 2015:2022,
        year_projected = 2023:2025,
        trend_model = "quadratic"), # not an option
    regexp = "trend_model must be one of: constant, linear, log_linear, quasi_poisson."
  )
})

testthat::test_that("error if population_projected missing for a projected year|project_bhd", {

  testthat::expect_error(
    object =
      healthiar::project_bhd(
        bhd_observed = rep(seq(800, 870, 10), times = 2),
        population_observed = rep(100000, 16),
        age_group_observed = rep(c("0-64", "65+"), each = 8),
        year_observed = rep(2015:2022, times = 2),
        population_projected = rep(100000, 5),
        year_projected = c(2023:2025, 2023:2024), # 65+ without 2025
        age_group_projected = rep(c("0-64", "65+"), times = c(3, 2))),
    regexp = paste0(
      "population_projected is missing for: ",
      "age_group = 65+, year = 2025."),
    fixed = TRUE
  )
})

testthat::test_that("error if age_group_observed without age_group_projected|project_bhd", {

  testthat::expect_error(
    object =
      healthiar::project_bhd(
        bhd_observed = rep(seq(800, 870, 10), times = 2),
        population_observed = rep(100000, 16),
        age_group_observed = rep(c("0-64", "65+"), each = 8),
        year_observed = rep(2015:2022, times = 2),
        population_projected = rep(200000, 3),
        year_projected = 2023:2025),
    regexp = "age_group_projected must be entered if and only if age_group_observed is entered.",
    fixed = TRUE
  )
})

testthat::test_that("error if population_projected with bhd_rate_observed|project_bhd", {

  testthat::expect_error(
    object =
      healthiar::project_bhd(
        bhd_rate_observed = seq(800, 870, 10),
        bhd_rate_metric_observed = "cases_per_100k_inhab",
        year_observed = 2015:2022,
        year_projected = 2023:2025,
        population_projected = rep(100000, 3)),
    regexp = paste0(
      "population_projected can only be entered together with bhd_observed ",
      "and population_observed, not with bhd_rate_observed."),
    fixed = TRUE
  )
})

testthat::test_that("error if NA in population_projected|project_bhd", {

  testthat::expect_error(
    object =
      healthiar::project_bhd(
        bhd_observed = seq(800, 870, 10),
        population_observed = rep(100000, 8),
        year_observed = 2015:2022,
        year_projected = 2023:2025,
        population_projected = c(100000, NA, 100000)),
    regexp = "The following arguments must not contain NA: population_projected.",
    fixed = TRUE
  )
})

testthat::test_that("error if population_projected is 0|project_bhd", {

  testthat::expect_error(
    object =
      healthiar::project_bhd(
        bhd_observed = seq(800, 870, 10),
        population_observed = rep(100000, 8),
        year_observed = 2015:2022,
        year_projected = 2023:2025,
        population_projected = c(100000, 0, 100000)),
    regexp = "The value(s) of population_projected must be higher than 0.",
    fixed = TRUE
  )
})

testthat::test_that("error if is_anchored not TRUE or FALSE|project_bhd", {

  for (is_anchored in list("yes", NA, c(TRUE, FALSE))) {

    testthat::expect_error(
      object =
        healthiar::project_bhd(
          bhd_observed = seq(800, 870, 10),
          population_observed = rep(100000, 8),
          year_observed = 2015:2022,
          year_projected = 2023:2025,
          is_anchored = is_anchored),
      regexp = "is_anchored must be TRUE or FALSE."
    )
  }
})

testthat::test_that("error if both cases and rates|project_bhd", {

  testthat::expect_error(
    object =
      healthiar::project_bhd(
        bhd_observed = seq(800, 870, 10),
        population_observed = rep(100000, 8),
        bhd_rate_observed = seq(800, 870, 10), # either cases or rates
        bhd_rate_metric_observed = "cases_per_100k_inhab",
        year_observed = 2015:2022,
        year_projected = 2023:2025),
    regexp = "not both"
  )
})

# One argument of the other pair is already too much, because it would
# otherwise be ignored
testthat::test_that("error if cases and rates mixed|project_bhd", {

  testthat::expect_error(
    object =
      healthiar::project_bhd(
        bhd_observed = seq(800, 870, 10),
        population_observed = rep(100000, 8),
        bhd_rate_metric_observed = "deaths_per_1000_inhab", # would be ignored
        year_observed = 2015:2022,
        year_projected = 2023:2025),
    regexp = "not both"
  )
})

testthat::test_that("error if neither cases nor rates|project_bhd", {

  testthat::expect_error(
    object =
      healthiar::project_bhd(
        bhd_observed = seq(800, 870, 10), # population missing
        year_observed = 2015:2022,
        year_projected = 2023:2025),
    regexp = "Both arguments of a pair are needed"
  )
})

testthat::test_that("error if different length|project_bhd", {

  testthat::expect_error(
    object =
      healthiar::project_bhd(
        bhd_observed = seq(800, 870, 10),
        population_observed = rep(100000, 7), # one value missing
        year_observed = 2015:2022,
        year_projected = 2023:2025),
    regexp = "The vectors describing the observed data must have the same length"
  )
})

testthat::test_that("error if quasi_poisson with rates|project_bhd", {

  testthat::expect_error(
    object =
      healthiar::project_bhd(
        bhd_rate_observed = seq(800, 870, 10),
        bhd_rate_metric_observed = "cases_per_100k_inhab",
        year_observed = 2015:2022,
        year_projected = 2023:2025,
        trend_model = "quasi_poisson"), # requires cases
    regexp = "trend_model = \"quasi_poisson\" can only be used together with bhd_observed and population_observed, not with bhd_rate_observed."
  )
})

testthat::test_that("error if several metrics in one group|project_bhd", {

  testthat::expect_error(
    object =
      healthiar::project_bhd(
        bhd_rate_observed = c(8.0, 8.1, 8.2, 8.3, 840, 850, 860, 870),
        bhd_rate_metric_observed = rep(c("cases_per_1000_inhab", "cases_per_100k_inhab"),
                              each = 4), # two metrics in one time series
        year_observed = 2015:2022,
        year_projected = 2023:2025),
    regexp = "bhd_rate_metric_observed must be the same for all years"
  )
})

testthat::test_that("error if rate 0 with log_linear|project_bhd", {

  testthat::expect_error(
    object =
      healthiar::project_bhd(
        bhd_observed = c(0, 740, 910, 780, 900, 790, 960, 850), # 0 in 2015
        population_observed = seq(100000, 107000, 1000),
        year_observed = 2015:2022,
        year_projected = 2023:2025,
        trend_model = "log_linear"),
    regexp = "trend_model = \"log_linear\" requires rates above 0, but there are rates of 0 for: all observations.",
    fixed = TRUE
  )
})

testthat::test_that("error if year_observed duplicated|project_bhd", {

  testthat::expect_error(
    object =
      healthiar::project_bhd(
        bhd_observed = c(820, 740, 910, 780, 900, 790, 960, 850, 870),
        population_observed = c(seq(100000, 107000, 1000), 107000),
        year_observed = c(2015:2022, 2022), # 2022 twice
        year_projected = 2023:2025),
    regexp = "Each year must appear only once for each health outcome, sex and age group. Duplicated years for: all observations (2022).",
    fixed = TRUE
  )
})

testthat::test_that("error if year_projected not after observed years|project_bhd", {

  testthat::expect_error(
    object =
      healthiar::project_bhd(
        bhd_observed = seq(800, 870, 10),
        population_observed = rep(100000, 8),
        year_observed = 2015:2022,
        year_projected = 2021:2024), # 2021 and 2022 already observed
    regexp = "year_projected must be after the last observed year (2022), but contains: 2021, 2022.",
    fixed = TRUE
  )
})

testthat::test_that("error if too few years|project_bhd", {

  testthat::expect_error(
    object =
      healthiar::project_bhd(
        bhd_observed = c(820, 740, NA, 780),
        population_observed = seq(100000, 103000, 1000),
        year_observed = 2019:2022,
        year_projected = 2023:2025,
        years_excluded = 2020), # only 2019 and 2022 left
    regexp = "At least 3 years with a value are needed to fit the trend (excluding years_excluded and NA). Years available for: all observations (2).",
    fixed = TRUE
  )
})

## WARNING #########

# A straight line has no lower limit, so a small and falling rate is projected
# below 0 with trend_model = "linear" (10, 8, 7, 5, 3 → about -1.7 per year)
testthat::test_that("warning if projected rates below 0|project_bhd", {

  testthat::expect_warning(
    object =
      healthiar::project_bhd(
        bhd_observed = c(10, 8, 7, 5, 3),
        population_observed = rep(100000, 5),
        year_observed = 2018:2022,
        year_projected = 2023:2025),
    regexp = "Projected rates below 0 for: all observations"
  )
})

testthat::test_that("warning if last observed year has no value|project_bhd", {

  testthat::expect_warning(
    object =
      healthiar::project_bhd(
        bhd_observed = c(820, 740, 910, 780, 900, 790, 960, NA), # no value in 2022
        population_observed = seq(100000, 107000, 1000),
        year_observed = 2015:2022,
        year_projected = 2023:2025),
    regexp = "The last observed year has no value for: all observations (2022, anchored to 2021).",
    fixed = TRUE
  )
})

testthat::test_that("warning if years_excluded not observed|project_bhd", {

  testthat::expect_warning(
    object =
      healthiar::project_bhd(
        bhd_observed = seq(800, 870, 10),
        population_observed = rep(100000, 8),
        year_observed = 2015:2022,
        year_projected = 2023:2025,
        years_excluded = 2002), # typo for 2020
    regexp = "years_excluded contains years that are not observed: 2002. They are ignored.",
    fixed = TRUE
  )
})

# A constant relative change cannot pass through 0, so with "quasi_poisson"
# a group with 0 cases in the anchor year is not anchored (factor 1),
# i.e. the projection is the fitted trend
testthat::test_that("warning if rate of anchor year is 0|project_bhd", {

  bhd <- c(5, 4, 4, 3, 2, 2, 1, 0) # 0 cases in the anchor year 2022
  population <- rep(100000, 8)
  year <- 2015:2022

  fit <-
    stats::glm(bhd ~ year + offset(log(population)),
               family = stats::quasipoisson)

  testthat::expect_warning(
    object =
      output <-
      healthiar::project_bhd(
        bhd_observed = bhd,
        population_observed = population,
        year_observed = year,
        year_projected = 2023:2025,
        trend_model = "quasi_poisson"),
    regexp = "The rate of the anchor year is 0 for: all observations.",
    fixed = TRUE
  )

  testthat::expect_equal(
    object =
      output$bhd_main |>
      dplyr::filter(type == "projected") |>
      dplyr::pull(bhd_rate),
    expected =
      unname(stats::predict(
        fit,
        newdata = data.frame(year = 2023:2025, population = 1),
        type = "response")) * 1E5
  )
})
