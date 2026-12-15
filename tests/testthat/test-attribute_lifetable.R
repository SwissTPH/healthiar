# QUANTITATIVE TEST ############################################################

## YLL FROM LIFE TABLE ###########################################################

### SINGLE YEAR EXPOSURE & NO NEWBORNS ##########################################

#### ONE GEO UNIT ##############################################################

testthat::test_that("results correct |pathway_lifetable|exp_single|exp_time_single_year|newborns_FALSE|min_age_TRUE|max_age_FALSE|time_horizon_FALSE|iteration_FALSE|", {

  # AirQ+ life table assessment of the mortality attributable to PM2.5 in
  # Switzerland in 2019, with the exposure of one single year and without
  # newborns. Both the input data and the results of AirQ+ are read from this
  # export, so that the two tools are compared on exactly the same data
  data <-
    readRDS(
      testthat::test_path("testdata", "airqplus_pm_yll_single_year.rds"))

  # Only fraction_lived changes across the calls below,
  # so all the other arguments are entered here once
  attribute_lifetable_airqplus <-
    function(...){
      healthiar::attribute_lifetable(
        health_outcome = "yll",
        approach_exposure = "single_year",
        exp_central = data[["input"]]$mean_concentration,
        prop_pop_exp = 1,
        cutoff_central = data[["input"]]$cut_off_value, # WHO AQG 2021
        rr_central = data[["input"]]$relative_risk,
        rr_lower = data[["input"]]$relative_risk_lower,
        rr_upper = data[["input"]]$relative_risk_upper,
        rr_increment = data[["input"]]$relative_risk_increment,
        erf_shape = gsub("-", "_", data[["input"]]$calculation_method),
        age_group = rep(data[["pop"]]$age_from, times = 2),
        sex = rep(c("male", "female"), each = 100),
        population = c(data[["pop"]]$midyear_population_male,
                       data[["pop"]]$midyear_population_female),
        bhd_central = c(data[["pop"]]$number_of_deaths_male,
                        data[["pop"]]$number_of_deaths_female),
        year_of_analysis = data[["input"]]$start_year,
        info = data[["input"]]$pollutant,
        min_age = data[["input"]]$apply_rr_from_age,
        ...)
    }

  # The YLL of AirQ+ over 100 years, added up over both sexes.
  # They have to be taken by sex, because the "All genders" results of AirQ+
  # are not the sum of its male and female ones but a life table with both
  # sexes pooled, which gives 1.6% more YLL (29274.89, in the column
  # value_central_allgenders_yll_over_100_years_all_ages). healthiar returns
  # that value too when the population and the deaths of both sexes are
  # entered as one single life table. See the chapter
  # "YLL & deaths with life table" of the vignette
  airqplus_yll <-
    c(data[["output"]]$value_central_male_yll_over_100_years_all_ages +
        data[["output"]]$value_central_female_yll_over_100_years_all_ages,
      data[["output"]]$value_lower_male_yll_over_100_years_all_ages +
        data[["output"]]$value_lower_female_yll_over_100_years_all_ages,
      data[["output"]]$value_upper_male_yll_over_100_years_all_ages +
        data[["output"]]$value_upper_female_yll_over_100_years_all_ages)

  # The tolerance covers the rounding of AirQ+, which exports 2 decimals
  testthat::expect_equal(
    object = attribute_lifetable_airqplus()$health_main$impact,
    expected = airqplus_yll, # c(28809.86, 15083.49, 42436.79)
    tolerance = 1E-6)

  # The same but using fraction_lived, whose default value is 0.5,
  # so that the result must not change
  testthat::expect_equal(
    object = attribute_lifetable_airqplus(fraction_lived = 0.5)$health_main$impact,
    expected = airqplus_yll,
    tolerance = 1E-6)

  # The same but using a different fraction_lived, which AirQ+ cannot do,
  # so there is no result to compare with
  testthat::expect_equal(
    object = attribute_lifetable_airqplus(fraction_lived = 0.4)$health_main$impact,
    expected = c(28853.1263, 15106.2348, 42500.2732)) # Result on 2026-09-03

  # Check the same but for impact_per_100k_inhab
  testthat::expect_equal(
    object = attribute_lifetable_airqplus()$health_main$impact_per_100k_inhab,
    expected =
      airqplus_yll /
      sum(data[["pop"]]$midyear_population_male,
                data[["pop"]]$midyear_population_female) * 1E5,
    tolerance = 1E-6)

  # Check the same but for impact_per_100k_inhab AND detailed results.
  # This is the comparison by sex, i.e. the one that AirQ+ can be compared with
  testthat::expect_equal(
    object =
      attribute_lifetable_airqplus()$health_detailed$results_by_sex$impact_per_100k_inhab,
    expected =
      c(c(data[["output"]]$value_central_male_yll_over_100_years_all_ages,
          data[["output"]]$value_lower_male_yll_over_100_years_all_ages,
          data[["output"]]$value_upper_male_yll_over_100_years_all_ages) /
          sum(data[["pop"]]$midyear_population_male),
        c(data[["output"]]$value_central_female_yll_over_100_years_all_ages,
          data[["output"]]$value_lower_female_yll_over_100_years_all_ages,
          data[["output"]]$value_upper_female_yll_over_100_years_all_ages) /
          sum(data[["pop"]]$midyear_population_female)) * 1E5,
    tolerance = 1E-6)
})

testthat::test_that("results the same |pathway_lifetable|exp_single|exp_time_single_year|newborns_FALSE|min_age_TRUE|max_age_FALSE|time_horizon_TRUE|iteration_FALSE|", {

  data <- readRDS(testthat::test_path("testdata", "airqplus_pm_deaths_yll.rds"))
  data_mort <- readRDS(testthat::test_path("testdata", "mortality_input.rds"))
  data_lifetable <- readRDS(testthat::test_path("testdata", "lifetable_with_population.rds"))

  # Check that decimals between 0 and 1 are allowed in bhd and population
  population <- 
    c(data_lifetable[["male"]]$population_2019,
      data_lifetable[["female"]]$population_2019)
  population[100] <- 0.5 

  bhd_central <- 
    c(data[["pop"]]$number_of_deaths_male,
      data[["pop"]]$number_of_deaths_female)
  bhd_central[100] <- 0.3  
    

    testthat::expect_equal(
    object =
      healthiar::attribute_lifetable(
        health_outcome = "yll",
        approach_exposure = "single_year",
        exp_central = data_mort$exp[2], #exp CH 2019
        prop_pop_exp = 1,
        cutoff_central = data_mort$cutoff[2], # WHO AQG 2021
        rr_central = data_mort[2,"rr_central"],
        rr_lower = data_mort[2,"rr_lower"],
        rr_upper = data_mort[2,"rr_upper"],
        rr_increment = 10,
        erf_shape = "log_linear",
        age_group = c(data_lifetable[["male"]]$age,
                      data_lifetable[["female"]]$age),
        sex = rep(c("male", "female"), each = 100),
        population = population,
        bhd_central = bhd_central,
        year_of_analysis = 2019,
        info = data_mort$pollutant[2],
        min_age = if(is.na(data_mort$min_age[2])) NULL else data_mort$min_age[2]
      )$health_main$impact,
    expected =
      c(28814.1063, 15085.5567, 42443.4722) # Result on 06 August 2026
  )
})



testthat::test_that("results correct |pathway_lifetable|exp_single|exp_time_single_year|newborns_FALSE|min_age_TRUE|max_age_FALSE|time_horizon_TRUE|iteration_FALSE|", {

  data <- readRDS(testthat::test_path("testdata", "airqplus_pm_deaths_yll.rds"))
  data_mort <- readRDS(testthat::test_path("testdata", "mortality_input.rds"))
  data_lifetable <- readRDS(testthat::test_path("testdata", "lifetable_with_population.rds"))

  testthat::expect_equal(
    object =
      healthiar::attribute_lifetable(
        health_outcome = "yll",
        approach_exposure = "single_year",
        exp_central = data_mort$exp[2], #exp CH 2019
        prop_pop_exp = 1,
        cutoff_central = data_mort$cutoff[2], # WHO AQG 2021
        rr_central = data_mort[2,"rr_central"],
        rr_lower = data_mort[2,"rr_lower"],
        rr_upper = data_mort[2,"rr_upper"],
        rr_increment = 10,
        erf_shape = "log_linear",
        age_group = c(data_lifetable[["male"]]$age,
                      data_lifetable[["female"]]$age),
        sex = rep(c("male", "female"), each = 100),
        population = c(data_lifetable[["male"]]$population_2019,
                       data_lifetable[["female"]]$population_2019),
        bhd_central = c(data[["pop"]]$number_of_deaths_male,
                        data[["pop"]]$number_of_deaths_female),
        year_of_analysis = 2019,
        info = data_mort$pollutant[2],
        time_horizon = 80,
        min_age = if(is.na(data_mort$min_age[2])) NULL else data_mort$min_age[2]
      )$health_main$impact,
    # Result on 01 Sept 2026.
    # The previous expected values (13417.327414, 7069.442606, 19639.461930)
    # were obtained before the fix of the projection of the population:
    # with a time_horizon shorter than the number of age groups
    # the oldest age groups were not projected and their impacts were lost.
    # Cross-check: the sum of the impacts by year of an assessment without
    # time_horizon, up to the 80th year, is equal to the central value below
    expected = c(28810.051073, 15083.590793, 42437.057422)
  )
})

testthat::test_that("results correct |pathway_lifetable|exp_single|exp_time_single_year|newborns_FALSE|min_age_TRUE|max_age_FALSE|time_horizon_FALSE|iteration_FALSE|", {

  data <- readRDS(testthat::test_path("testdata", "airqplus_pm_deaths_yll.rds"))
  data_mort <- readRDS(testthat::test_path("testdata", "mortality_input.rds"))
  data_lifetable <- readRDS(testthat::test_path("testdata", "lifetable_with_population.rds"))

  testthat::expect_equal(
    object =
      healthiar::attribute_lifetable(
        health_outcome = "yll",
        approach_exposure = "single_year",
        exp_central = 4, # If exposure lower than cutoff, impact should be 0
        cutoff_central = 5, # WHO AQG 2021
        rr_central = data_mort[2,"rr_central"],
        rr_lower = data_mort[2,"rr_lower"],
        rr_upper = data_mort[2,"rr_upper"],
        rr_increment = 10,
        erf_shape = "log_linear",
        age_group = c(data_lifetable[["male"]]$age,
                      data_lifetable[["female"]]$age),
        sex = rep(c("male", "female"), each = 100),
        population = c(data_lifetable[["male"]]$population_2019,
                       data_lifetable[["female"]]$population_2019),
        bhd_central = c(data[["pop"]]$number_of_deaths_male,
                        data[["pop"]]$number_of_deaths_female),
        year_of_analysis = 2019,
        info = data_mort$pollutant[2],
        min_age = if(is.na(data_mort$min_age[2])) NULL else data_mort$min_age[2]
      )$health_main$impact,
    expected =
      c(0, 0, 0) # Result on 09 July 2025
  )
})


testthat::test_that("results the same |pathway_lifetable|exp_single|exp_time_single_year|newborns_FALSE|min_age_TRUE|max_age_TRUE|time_horizon_FALSE|iteration_FALSE|", {

  data <- readRDS(testthat::test_path("testdata", "airqplus_pm_deaths_yll.rds"))
  data_mort <- readRDS(testthat::test_path("testdata", "mortality_input.rds"))
  data_lifetable <- readRDS(testthat::test_path("testdata", "lifetable_with_population.rds"))

  # Only min_age and max_age change across the calls below,
  # so they are the only arguments of this function
  attribute_lifetable_with_age_limits <-
    function(health_outcome, min_age, max_age = NULL){
      healthiar::attribute_lifetable(
        health_outcome = health_outcome,
        approach_exposure = "single_year",
        exp_central = data_mort$exp[2], #exp CH 2019
        prop_pop_exp = 1,
        cutoff_central = data_mort$cutoff[2], # WHO AQG 2021
        rr_central = data_mort[2,"rr_central"],
        rr_increment = 10,
        erf_shape = "log_linear",
        age_group = c(data_lifetable[["male"]]$age,
                      data_lifetable[["female"]]$age),
        sex = rep(c("male", "female"), each = 100),
        population = c(data_lifetable[["male"]]$population_2019,
                       data_lifetable[["female"]]$population_2019),
        bhd_central = c(data[["pop"]]$number_of_deaths_male,
                        data[["pop"]]$number_of_deaths_female),
        year_of_analysis = 2019,
        min_age = min_age,
        max_age = max_age)$health_main$impact
    }

  # Impacts with an upper age limit
  testthat::expect_equal(
    object = attribute_lifetable_with_age_limits("yll", min_age = 20, max_age = 60),
    expected = 6986.725237) # Result on 01 Sept 2026

  testthat::expect_equal(
    object = attribute_lifetable_with_age_limits("deaths", min_age = 20, max_age = 60),
    expected = 214.912935) # Result on 01 Sept 2026

  # The higher the max_age, the higher the impact
  # (more age groups affected by the exposure)
  testthat::expect_equal(
    object = attribute_lifetable_with_age_limits("deaths", min_age = 20, max_age = 70),
    expected = 512.62539) # Result on 01 Sept 2026

  # A max_age equal to the last age group must deliver the same result
  # as not entering max_age at all (default)
  testthat::expect_equal(
    object = attribute_lifetable_with_age_limits("yll", min_age = 20, max_age = 99),
    expected = attribute_lifetable_with_age_limits("yll", min_age = 20))

  # If max_age is lower than min_age, no age group is affected by the exposure
  testthat::expect_equal(
    object = attribute_lifetable_with_age_limits("yll", min_age = 20, max_age = 10),
    expected = 0)

  # Premature deaths in the year of analysis are calculated for each age group
  # separately (no projection involved), so the impacts of two consecutive
  # age ranges must add up to the impact of the whole age range.
  # This checks that max_age cuts the age range where it should
  testthat::expect_equal(
    object = attribute_lifetable_with_age_limits("deaths", min_age = 20, max_age = 99),
    expected =
      attribute_lifetable_with_age_limits("deaths", min_age = 20, max_age = 59) +
      attribute_lifetable_with_age_limits("deaths", min_age = 60, max_age = 99))
})


testthat::test_that("results the same |fake_lifetable|exp_dist|exp_time_single_year|newborns_FALSE|min_age_TRUE|max_age_FALSE|time_horizon_FALSE|iteration_FALSE|", {

  data <- readRDS(testthat::test_path("testdata", "airqplus_pm_deaths_yll.rds"))
  data_mort <- readRDS(testthat::test_path("testdata", "mortality_input.rds"))
  data_lifetable <- readRDS(testthat::test_path("testdata", "lifetable_with_population.rds"))

  testthat::expect_equal(
    object =
      healthiar::attribute_lifetable(
        health_outcome = "yll",
        exp_central = rep(c(8, 9, 10), each = 100*2), # Fake data just for testing purposes
        prop_pop_exp = rep(c(0.2, 0.3, 0.5), each = 100*2), # Fake data just for testing purposes
        cutoff_central = data_mort$cutoff[2], # WHO AQG 2021
        rr_central = data_mort[2,"rr_central"],
        rr_lower = data_mort[2,"rr_lower"],
        rr_upper = data_mort[2,"rr_upper"],
        rr_increment = 10,
        erf_shape = "log_linear",
        age_group = rep(
          c(data_lifetable[["male"]]$age,
            data_lifetable[["female"]]$age),
          times = 3),
        sex = rep(
          c("male", "female"),
          each = 100,
          times = 3),
        population = rep(
          c(data_lifetable[["male"]]$population_2019,
            data_lifetable[["female"]]$population_2019),
          times = 3),
        bhd_central = rep(
          c(data[["pop"]]$number_of_deaths_male,
            data[["pop"]]$number_of_deaths_female),
          times = 3),
        year_of_analysis = 2019,
        info = data_mort$pollutant[2],
        min_age = if(is.na(data_mort$min_age[2])) NULL else data_mort$min_age[2]
        )$health_main$impact,
    expected =
      c(32185.20309, 16848.80840, 47413.39984) # Result on 09 July 2025 (AirQ+ approach); no comparison study to
  )
})

##### ONE SEX ###########################
testthat::test_that("results the same |fake_lifetable|exp_dist|exp_time_single_year|newborns_FALSE|min_age_TRUE|max_age_FALSE|time_horizon_FALSE|iteration_FALSE|", {
  # EKV2010 data
  data <- readRDS(testthat::test_path("testdata", "lifetable_male_ekv_2010.rds"))

  testthat::expect_equal(
    object =
      healthiar::attribute_lifetable(
        health_outcome = "yll",
        exp_central = 10,
        cutoff_central = 0,
        rr_central = 1.045,
        rr_increment = 10,
        erf_shape = "log_linear",
        age_group = data$age,
        sex = rep(c("male"), each = 106),
        population = data$population_male,
        bhd_central = as.numeric(data$deaths_natural_male),
        year_of_analysis = 2010,
        min_age = 20
      )$health_main$impact,
    expected = 14973.76248)
  # The result of the EKV2010 was 14029 but they applied a slightly different method
  # e.g. entering probability of dying as input data.

})

#### MULTIPLE GEO UNITS ######

testthat::test_that("results the same |pathway_lifetable|exp_single|exp_time_single_year|newborns_FALSE|min_age_TRUE|max_age_FALSE|time_horizon_FALSE|iteration_TRUE|", {

  data <- readRDS(testthat::test_path("testdata", "airqplus_pm_deaths_yll.rds"))
  data_lifetable <- readRDS(testthat::test_path("testdata", "lifetable_with_population.rds"))

  testthat::expect_equal(
    object =
      healthiar::attribute_lifetable(
        health_outcome = "yll",
        exp_central = rep(c(8.85, 8.0), each = 2 * 100) , # Fake data just for testing purposes
        prop_pop_exp = 1, # Fake data just for testing purposes
        cutoff_central = 5,   # PM2.5=5, WHO AQG 2021
        rr_central = 1.118,
        rr_lower = 1.060,
        rr_upper = 1.179,
        rr_increment = 10,
        erf_shape = "log_linear",
        approach_exposure = "single_year",
        approach_newborns = "without_newborns",
        sex = rep(c("male", "female"), each = 100, times = 2),
        age_group = rep(0:99, times = 2*2),
        bhd_central = rep(
          c(data[["pop"]]$number_of_deaths_male,
            data[["pop"]]$number_of_deaths_female),
          times = 2),
        population = rep(
          c(data_lifetable[["male"]]$population_2019,
            data_lifetable[["female"]]$population_2019),
          times = 2),
        year_of_analysis = 2019,
        min_age = 20,
        geo_id_micro = rep(c("a", "b"), each = 2* 100),
        geo_id_macro = rep("ch", each = 2 * 2 * 100))$health_main$impact,
    expected = c(51282.460, 26843.268, 75555.482) # Results on 2026-01-15

  )
})



### SINGLE YEAR EXPOSURE & WITH NEWBORNS ########################################

testthat::test_that("results correct |pathway_lifetable|exp_single|exp_time_single_year|newborns_TRUE|min_age_FALSE|max_age_FALSE|time_horizon_FALSE|iteration_FALSE|", {

  data <- exdat_lifetable

  # With a single year exposure the newborns of the following years were never
  # exposed, so with_newborns must give the same result as without_newborns
  # (30099.1685528). Before, the newborns inherited the impact of
  # the cohort born in the year of analysis, which inflated the YLL to 89435
  testthat::expect_warning(
    testthat::expect_equal(
      object = healthiar::attribute_lifetable(
        health_outcome = "yll",
        approach_exposure = "single_year",
        approach_newborns = "with_newborns",
        exp_central = 8.85,
        prop_pop_exp = 1,
        cutoff_central = 5,
        rr_central = 1.118,
        rr_increment = 10,
        erf_shape = "log_linear",
        age_group = data$age_group,
        sex = data$sex,
        bhd_central = data$deaths,
        population = data$midyear_population,
        year_of_analysis = 2019
      )$health_main$impact,
      expected = 30099.1685528), # Result on 2026-09-02
    regexp = "has no effect")

})

### CONSTANT EXPOSURE & NO NEWBORNS #############################################

#### ONE GEO UNIT #####################################
testthat::test_that("results the same |pathway_lifetable|exp_single|exp_time_constant|newborns_FALSE|min_age_TRUE|max_age_FALSE|time_horizon_FALSE|iteration_FALSE|", {

  data <- readRDS(testthat::test_path("testdata", "airqplus_pm_deaths_yll.rds"))

  testthat::expect_equal(
    object =
      healthiar::attribute_lifetable(
        health_outcome = "yll",
        approach_exposure = "constant",
        approach_newborns = "without_newborns",
        exp_central = data[["input"]]$mean_concentration,
        cutoff_central = data[["input"]]$cut_off_value,
        rr_central = data[["input"]]$relative_risk,
        rr_lower = data[["input"]]$relative_risk_lower,
        rr_upper = data[["input"]]$relative_risk_upper,
        rr_increment = 10,
        erf_shape = gsub("-", "_", data[["input"]]$calculation_method),
        age_group = rep(data[["pop"]][["age_from..."]], times = 2),
        sex = rep(c("male", "female"), each = 100),
        population = c(data[["pop"]]$midyear_population_male,
                       data[["pop"]]$midyear_population_female),
        bhd_central = c(data[["pop"]]$number_of_deaths_male,
                        data[["pop"]]$number_of_deaths_female),
        year_of_analysis =  data[["input"]]$start_year,
        min_age = data[["input"]]$apply_rr_from_age
      )$health_main$impact,
    expected = c(2738323.2, 1432078.6, 4037910.4) # Results on 2025-07-09

  )
})

#### MULTIPLE GEO UNITS ######

testthat::test_that("results the same |pathway_lifetable|exp_single|exp_time_constant|newborns_FALSE|min_age_TRUE|max_age_FALSE|time_horizon_FALSE|iteration_TRUE|", {

  data <- readRDS(testthat::test_path("testdata", "airqplus_pm_deaths_yll.rds"))
  data_lifetable <- readRDS(testthat::test_path("testdata", "lifetable_with_population.rds"))

  testthat::expect_equal(
    object =
      healthiar::attribute_lifetable(
        health_outcome = "yll",
        approach_exposure = "constant",
        approach_newborns = "without_newborns",
        exp_central = rep(c(8.85, 8.0), each = 2 * 100) , # Fake data just for testing purposes
        prop_pop_exp = 1, # Fake data just for testing purposes
        cutoff_central = 5,   # PM2.5=5, WHO AQG 2021
        rr_central = 1.118,
        rr_lower = 1.060,
        rr_upper = 1.179,
        rr_increment = 10,
        erf_shape = "log_linear",
        sex = rep(c("male", "female"), each = 100, times = 2),
        age_group = rep(0:99, times = 2*2),
        bhd_central = rep(
          c(data[["pop"]]$number_of_deaths_male,
            data[["pop"]]$number_of_deaths_female),
          times = 2),
        population = rep(
          c(data_lifetable[["male"]]$population_2019,
            data_lifetable[["female"]]$population_2019),
          times = 2),
        year_of_analysis = 2019,
        min_age = 20,
        geo_id_micro = rep(c("a", "b"), each = 2* 100),
        geo_id_macro = rep("ch", each = 2 * 2 * 100))$health_main$impact,
    expected = c(4873223.7, 2548295.7, 7186872.3) # Results on 2025-07-09

  )
})

### CONSTANT EXPOSURE & WITH NEWBORNS ###########################################

#### ONE GEO UNIT #############################################################

testthat::test_that("results correct |pathway_lifetable|exp_single|exp_time_constant|newborns_TRUE|min_age_TRUE|max_age_FALSE|time_horizon_FALSE|iteration_FALSE|", {

  data <- readRDS(testthat::test_path("testdata", "airqplus_pm_deaths_yll.rds"))

  cumulative_impact <-
    healthiar::attribute_lifetable(
      health_outcome = "yll",
      approach_exposure = "constant",
      approach_newborns = "with_newborns",
      exp_central = data[["input"]]$mean_concentration,
      cutoff_central = data[["input"]]$cut_off_value,
      rr_central = data[["input"]]$relative_risk,
      rr_increment = 10,
      erf_shape = gsub("-", "_", data[["input"]]$calculation_method),
      age_group = rep(data[["pop"]][["age_from..."]], times = 2),
      sex = rep(c("male", "female"), each = 100),
      population = c(data[["pop"]]$midyear_population_male,
                     data[["pop"]]$midyear_population_female),
      bhd_central = c(data[["pop"]]$number_of_deaths_male,
                      data[["pop"]]$number_of_deaths_female),
      year_of_analysis = data[["input"]]$start_year,
      min_age = data[["input"]]$apply_rr_from_age
    )$health_detailed$results_raw |>
    dplyr::summarize(impact = sum(impact), .by = c(sex, year)) |>
    dplyr::arrange(sex, as.numeric(year)) |>
    dplyr::mutate(impact = cumsum(impact), .by = sex) |>
    dplyr::pull(impact)

  # AirQ+ accumulates the impacts of an exposure that is repeated every year,
  # so its results over several years correspond to approach_exposure =
  # "constant". The comparison is done by sex because the "All genders"
  # results of AirQ+ are not the sum of its male and female ones but a life
  # table with both sexes pooled. Only its "all ages" results are comparable:
  # its "age 20-99" ones are the accumulation over one year more.
  # See the chapter "YLL & deaths with life table" of the vignette
  testthat::expect_equal(
    object =
      # 10, 20 and 50 years of each sex; the rows are sorted by sex, so the
      # 100 years of the females come before the 100 years of the males
      cumulative_impact[c(10, 20, 50, 110, 120, 150)],
    expected =
      c(data[["output"]]$value_central_female_yll_over_10_years_all_ages,
        data[["output"]]$value_central_female_yll_over_20_years_all_ages,
        data[["output"]]$value_central_female_yll_over_50_years_all_ages,
        data[["output"]]$value_central_male_yll_over_10_years_all_ages,
        data[["output"]]$value_central_male_yll_over_20_years_all_ages,
        data[["output"]]$value_central_male_yll_over_50_years_all_ages),
    tolerance = 1e-6)
})

testthat::test_that("results the same |pathway_lifetable|exp_single|exp_time_constant|newborns_TRUE|min_age_TRUE|max_age_FALSE|time_horizon_FALSE|iteration_FALSE|", {

  data <- readRDS(testthat::test_path("testdata", "airqplus_pm_deaths_yll.rds"))

  testthat::expect_equal(
    object = healthiar::attribute_lifetable(
      health_outcome = "yll",
      approach_exposure = "constant",
      approach_newborns = "with_newborns",
      exp_central = data[["input"]]$mean_concentration,
      cutoff_central = data[["input"]]$cut_off_value,
      rr_central = data[["input"]]$relative_risk,
      rr_lower = data[["input"]]$relative_risk_lower,
      rr_upper = data[["input"]]$relative_risk_upper,
      rr_increment = 10,
      erf_shape = gsub("-", "_", data[["input"]]$calculation_method),
      age_group = rep(data[["pop"]][["age_from..."]], times = 2),
      sex = rep(c("male", "female"), each = 100),
      population = c(data[["pop"]]$midyear_population_male,
                     data[["pop"]]$midyear_population_female),
      bhd_central = c(data[["pop"]]$number_of_deaths_male,
                      data[["pop"]]$number_of_deaths_female),
      year_of_analysis =  data[["input"]]$start_year,
      min_age = data[["input"]]$apply_rr_from_age
    )$health_main$impact,
    expected =c(3207650.6, 1678688.5, 4726739.3) # Results on 2025-07-09
  )
})

#### MULTIPLE GEO UNITS ######

testthat::test_that("results the same |pathway_lifetable|exp_single|exp_time_constant|newborns_TRUE|min_age_TRUE|max_age_FALSE|time_horizon_FALSE|iteration_TRUE|", {

  data <- readRDS(testthat::test_path("testdata", "airqplus_pm_deaths_yll.rds"))
  data_lifetable <- readRDS(testthat::test_path("testdata", "lifetable_with_population.rds"))

  testthat::expect_equal(
    object =
      healthiar::attribute_lifetable(
        health_outcome = "yll",
        approach_exposure = "constant",
        approach_newborns = "with_newborns",
        exp_central = rep(c(8.85, 8.0), each = 2 * 100) , # Fake data just for testing purposes
        prop_pop_exp = 1, # Fake data just for testing purposes
        cutoff_central = 5,   # PM2.5=5, WHO AQG 2021
        rr_central = 1.118,
        rr_lower = 1.060,
        rr_upper = 1.179,
        rr_increment = 10,
        erf_shape = "log_linear",
        sex = rep(c("male", "female"), each = 100, times = 2),
        age_group = rep(0:99, times = 2*2),
        bhd_central = rep(
          c(data[["pop"]]$number_of_deaths_male,
            data[["pop"]]$number_of_deaths_female),
          times = 2),
        population = rep(
          c(data_lifetable[["male"]]$population_2019,
            data_lifetable[["female"]]$population_2019),
          times = 2),
        year_of_analysis = 2019,
        min_age = 20,
        geo_id_micro = rep(c("a", "b"), each = 2* 100),
        geo_id_macro = rep("ch", each = 2 * 2 * 100))$health_main$impact,
    expected = c(5709248.8, 2987339.5, 8414599.0) # Results on 2025-07-09

  )
})

## PREMATURE DEATHS #############################################################

### SINGLE YEAR EXPOSURE & WITH NEWBORNS ###########################################

testthat::test_that("results correct |pathway_lifetable|exp_single|exp_time_single_year|newborns_TRUE|min_age_TRUE|max_age_FALSE|time_horizon_FALSE|iteration_FALSE|", {

  data <- readRDS(testthat::test_path("testdata", "airqplus_pm_deaths_yll.rds"))

  # with_newborns has no effect with a single year exposure,
  # so healthiar warns about it
  testthat::expect_warning(
  testthat::expect_equal(
    object = healthiar::attribute_lifetable(
      health_outcome = "deaths",
      approach_exposure = "single_year",
      approach_newborns = "with_newborns",
      exp_central = data[["input"]]$mean_concentration,
      cutoff_central = data[["input"]]$cut_off_value,
      rr_central = data[["input"]]$relative_risk,
      rr_lower = data[["input"]]$relative_risk_lower,
      rr_upper = data[["input"]]$relative_risk_upper,
      rr_increment = 10,
      erf_shape = gsub("-", "_", data[["input"]]$calculation_method),
      age_group = rep(data[["pop"]][["age_from..."]], times = 2),
      sex = rep(c("male", "female"), each = 100),
      population = c(data[["pop"]]$midyear_population_male,
                     data[["pop"]]$midyear_population_female),
      bhd_central = c(data[["pop"]]$number_of_deaths_male,
                      data[["pop"]]$number_of_deaths_female),
      year_of_analysis =  data[["input"]]$start_year,
      min_age = data[["input"]]$apply_rr_from_age
    )$health_main$impact,
    expected =
      # AirQ+ reports c(2600.9, 1371, 3804) attributable deaths in the first
      # year, but under "All genders", i.e. from a life table with both sexes
      # pooled. Entering the pooled population and deaths as one single life
      # table, healthiar returns c(2600.87, 1371.42, 3804.14). The values
      # expected below are instead the sum of the two sex-specific life
      # tables, which is not the same quantity (see the first test of this
      # file)
      c(2599.365941, 1370.612959, 3801.987144) # Results on 2026-08-10;
  ),
  regexp = "has no effect")
})

### SINGLE YEAR EXPOSURE & NO NEWBORNS #########################################
# Note: approach_exposure is not passed, so the default "single_year" is used

testthat::test_that("results the same |pathway_lifetable|exp_dist|exp_time_constant|newborns_FALSE|min_age_TRUE|max_age_FALSE|time_horizon_FALSE|iteration_FALSE|", {

  data <- readRDS(testthat::test_path("testdata", "airqplus_pm_deaths_yll.rds"))
  data_mort <- readRDS(testthat::test_path("testdata", "mortality_input.rds"))
  data_lifetable <- readRDS(testthat::test_path("testdata", "lifetable_with_population.rds"))

  testthat::expect_equal(
    object =
      healthiar::attribute_lifetable(
        health_outcome = "deaths",
        exp_central = rep(c(8, 9, 10), each = 100*2), # Fake data just for testing purposes
        prop_pop_exp = rep(c(0.2, 0.3, 0.5), each = 100*2), # Fake data just for testing purposes
        cutoff_central = data_mort$cutoff[2], # WHO AQG 2021
        rr_central = data_mort[2,"rr_central"],
        rr_lower = data_mort[2,"rr_lower"],
        rr_upper = data_mort[2,"rr_upper"],
        rr_increment = 10,
        erf_shape = "log_linear",
        age_group = rep(
          c(data_lifetable[["male"]]$age,
            data_lifetable[["female"]]$age),
          times = 3),
        sex = rep(
          c("male", "female"),
          each = 100,
          times = 3),
        population = rep(
          c(data_lifetable[["male"]]$population_2019,
            data_lifetable[["female"]]$population_2019),
          times = 3),
        bhd_central = rep(
          c(data[["pop"]]$number_of_deaths_male,
            data[["pop"]]$number_of_deaths_female),
          times = 3),
        year_of_analysis = 2019,
        info = data_mort$pollutant[2],
        min_age = if(is.na(data_mort$min_age[2])) NULL else data_mort$min_age[2]
      )$health_main$impact,
    expected =
      c(2898.8254341, 1529.6159982, 4236.9347910) # Result on 20 August 2024; no comparison study
  )
})

### CONSTANT EXPOSURE & WITH NEWBORNS ###########################################
testthat::test_that("results the same |pathway_lifetable|exp_single|exp_time_constant|newborns_TRUE|min_age_TRUE|max_age_FALSE|time_horizon_FALSE|iteration_FALSE|", {

  data <- readRDS(testthat::test_path("testdata", "airqplus_pm_deaths_yll.rds"))

  testthat::expect_equal(
    object = healthiar::attribute_lifetable(
      health_outcome = "deaths",
      approach_exposure = "constant",
      approach_newborns = "with_newborns",
      exp_central = data[["input"]]$mean_concentration,
      cutoff_central = data[["input"]]$cut_off_value,
      rr_central = data[["input"]]$relative_risk,
      rr_lower = data[["input"]]$relative_risk_lower,
      rr_upper = data[["input"]]$relative_risk_upper,
      rr_increment = 10,
      erf_shape = gsub("-", "_", data[["input"]]$calculation_method),
      age_group = rep(data[["pop"]][["age_from..."]], times = 2),
      sex = rep(c("male", "female"), each = 100),
      population = c(data[["pop"]]$midyear_population_male,
                     data[["pop"]]$midyear_population_female),
      bhd_central = c(data[["pop"]]$number_of_deaths_male,
                      data[["pop"]]$number_of_deaths_female),
      year_of_analysis =  data[["input"]]$start_year,
      min_age = data[["input"]]$apply_rr_from_age
    )$health_main$impact,
    expected =
      c(59902.2923, 30852.311, 89698.1514) # Results on 2026-08-11;
  )
})


## ORDER OF THE AGE GROUPS ######################################################
# The life table calculations assume ascending ages within each life table,
# so compile_input() sorts the rows. Without that sorting the results were
# silently wrong (e.g. 130385 instead of 28810 YLL for descending age groups)

testthat::test_that("results the same |pathway_lifetable|age_group entered in any order", {

  data <- exdat_lifetable
  # Descending age groups within each sex
  data_descending <- data[order(data$sex, -data$age_group), ]

  testthat::expect_equal(
    object =
      healthiar::attribute_lifetable(
        health_outcome = "yll",
        approach_exposure = "single_year",
        exp_central = 8.85,
        prop_pop_exp = 1,
        cutoff_central = 5,
        rr_central = 1.118,
        rr_increment = 10,
        erf_shape = "log_linear",
        age_group = data_descending$age_group,
        sex = data_descending$sex,
        bhd_central = data_descending$deaths,
        population = data_descending$midyear_population,
        year_of_analysis = 2019,
        # max_age is left to its default, because that default
        # must not depend on the input order either
        min_age = 20
      )$health_main$impact,
    expected = 28809.8654) # Result on 2026-09-02 with ascending age groups

})

# Exposure that differs by age must not split the life table into pieces.
# The population exposed to the AirQ+ concentration is split into two exposure
# categories with the same concentration but different proportions by age
# (0.3 and 0.7 below the age of 50, 0.6 and 0.4 from 50). The population
# attributable fraction is identical to the one of the single exposure, so the
# results must be those of AirQ+. Before the fix the different proportions
# split the life tables at age 50 and the YLL were lower

testthat::test_that("results correct |pathway_lifetable|exp_dist|exposure differing by age", {

  data <-
    readRDS(
      testthat::test_path("testdata", "airqplus_pm_yll_single_year.rds"))

  is_under_50 <- rep(data[["pop"]]$age_from, times = 2) < 50

  testthat::expect_equal(
    object =
      healthiar::attribute_lifetable(
        health_outcome = "yll",
        approach_exposure = "single_year",
        exp_central = rep(data[["input"]]$mean_concentration, times = 2 * 200),
        prop_pop_exp = c(ifelse(is_under_50, 0.3, 0.6), ifelse(is_under_50, 0.7, 0.4)),
        cutoff_central = data[["input"]]$cut_off_value, # WHO AQG 2021
        rr_central = data[["input"]]$relative_risk,
        rr_lower = data[["input"]]$relative_risk_lower,
        rr_upper = data[["input"]]$relative_risk_upper,
        rr_increment = data[["input"]]$relative_risk_increment,
        erf_shape = gsub("-", "_", data[["input"]]$calculation_method),
        age_group = rep(data[["pop"]]$age_from, times = 2 * 2),
        sex = rep(rep(c("male", "female"), each = 100), times = 2),
        population = rep(c(data[["pop"]]$midyear_population_male,
                           data[["pop"]]$midyear_population_female), times = 2),
        bhd_central = rep(c(data[["pop"]]$number_of_deaths_male,
                            data[["pop"]]$number_of_deaths_female), times = 2),
        year_of_analysis = data[["input"]]$start_year,
        info = data[["input"]]$pollutant,
        min_age = data[["input"]]$apply_rr_from_age
      )$health_main$impact,
    # The YLL of AirQ+ over 100 years, added up over both sexes
    # (see the first test of this file)
    expected =
      c(data[["output"]]$value_central_male_yll_over_100_years_all_ages +
          data[["output"]]$value_central_female_yll_over_100_years_all_ages,
        data[["output"]]$value_lower_male_yll_over_100_years_all_ages +
          data[["output"]]$value_lower_female_yll_over_100_years_all_ages,
        data[["output"]]$value_upper_male_yll_over_100_years_all_ages +
          data[["output"]]$value_upper_female_yll_over_100_years_all_ages),
    tolerance = 1E-6) # tolerance because AirQ+ has results rounded to two decimals

})

# Info that only differs by age must not split the life table into pieces
# either. Here info contains the pollutant and an age band (below 50 and from 50),
# which does not change the assessment, so the results must be those of AirQ+.
# Before the fix the age band split the life tables at age 50 and the YLL were lower

testthat::test_that("results correct |pathway_lifetable|exp_single|info differing by age", {

  data <-
    readRDS(
      testthat::test_path("testdata", "airqplus_pm_yll_single_year.rds"))

  age_group <- rep(data[["pop"]]$age_from, times = 2)

  testthat::expect_equal(
    object =
      healthiar::attribute_lifetable(
        health_outcome = "yll",
        approach_exposure = "single_year",
        exp_central = data[["input"]]$mean_concentration,
        prop_pop_exp = 1,
        cutoff_central = data[["input"]]$cut_off_value, # WHO AQG 2021
        rr_central = data[["input"]]$relative_risk,
        rr_lower = data[["input"]]$relative_risk_lower,
        rr_upper = data[["input"]]$relative_risk_upper,
        rr_increment = data[["input"]]$relative_risk_increment,
        erf_shape = gsub("-", "_", data[["input"]]$calculation_method),
        age_group = age_group,
        sex = rep(c("male", "female"), each = 100),
        population = c(data[["pop"]]$midyear_population_male,
                       data[["pop"]]$midyear_population_female),
        bhd_central = c(data[["pop"]]$number_of_deaths_male,
                        data[["pop"]]$number_of_deaths_female),
        year_of_analysis = data[["input"]]$start_year,
        info = data.frame(
          pollutant = data[["input"]]$pollutant,
          age_band = ifelse(age_group < 50, "under_50", "50_plus")),
        min_age = data[["input"]]$apply_rr_from_age
      )$health_main$impact,
    # The YLL of AirQ+ over 100 years, added up over both sexes
    # (see the first test of this file)
    expected =
      c(data[["output"]]$value_central_male_yll_over_100_years_all_ages +
          data[["output"]]$value_central_female_yll_over_100_years_all_ages,
        data[["output"]]$value_lower_male_yll_over_100_years_all_ages +
          data[["output"]]$value_lower_female_yll_over_100_years_all_ages,
        data[["output"]]$value_upper_male_yll_over_100_years_all_ages +
          data[["output"]]$value_upper_female_yll_over_100_years_all_ages),
    tolerance = 1E-6) # tolerance because AirQ+ has results rounded to two decimals

})

## ERF AS FUNCTION ##############################################################
# The exposure-response function entered as function must give the same results
# as AirQ+ (see the test with rr_central and constant exposure above).
# Before the fix the life table calculations failed because they placed
# a column after the column rr, which does not exist if erf_eq is entered

testthat::test_that("results correct |pathway_lifetable|erf_eq as function", {

  data <- readRDS(testthat::test_path("testdata", "airqplus_pm_deaths_yll.rds"))

  # Log-linear function equivalent to the relative risk of AirQ+.
  # The function gets the exposure above the cutoff as argument
  rr <- data[["input"]]$relative_risk

  cumulative_impact <-
    healthiar::attribute_lifetable(
      health_outcome = "yll",
      approach_exposure = "constant",
      approach_newborns = "with_newborns",
      exp_central = data[["input"]]$mean_concentration,
      cutoff_central = data[["input"]]$cut_off_value,
      erf_eq_central = function(c) { exp(log(rr) * c / 10) },
      age_group = rep(data[["pop"]][["age_from..."]], times = 2),
      sex = rep(c("male", "female"), each = 100),
      population = c(data[["pop"]]$midyear_population_male,
                     data[["pop"]]$midyear_population_female),
      bhd_central = c(data[["pop"]]$number_of_deaths_male,
                      data[["pop"]]$number_of_deaths_female),
      year_of_analysis = data[["input"]]$start_year,
      min_age = data[["input"]]$apply_rr_from_age
    )$health_detailed$results_raw |>
    dplyr::summarize(impact = sum(impact), .by = c(sex, year)) |>
    dplyr::arrange(sex, as.numeric(year)) |>
    dplyr::mutate(impact = cumsum(impact), .by = sex) |>
    dplyr::pull(impact)

  testthat::expect_equal(
    object =
      # 10, 20 and 50 years of each sex (females first)
      cumulative_impact[c(10, 20, 50, 110, 120, 150)],
    expected =
      c(data[["output"]]$value_central_female_yll_over_10_years_all_ages,
        data[["output"]]$value_central_female_yll_over_20_years_all_ages,
        data[["output"]]$value_central_female_yll_over_50_years_all_ages,
        data[["output"]]$value_central_male_yll_over_10_years_all_ages,
        data[["output"]]$value_central_male_yll_over_20_years_all_ages,
        data[["output"]]$value_central_male_yll_over_50_years_all_ages),
    tolerance = 1e-6)
})

## TIME HORIZON ################################################################
testthat::test_that("results correct |pathway_lifetable|time_horizon of 1 year", {

  data <- exdat_lifetable

  # A time horizon of 1 covers only the year of analysis.

  testthat::expect_equal(
    object =
      healthiar::attribute_lifetable(
        health_outcome = "yll",
        approach_exposure = "single_year",
        exp_central = 8.85,
        prop_pop_exp = 1,
        cutoff_central = 5,
        rr_central = 1.118,
        rr_increment = 10,
        erf_shape = "log_linear",
        age_group = data$age_group,
        sex = data$sex,
        bhd_central = data$deaths,
        population = data$midyear_population,
        year_of_analysis = 2019,
        min_age = 20,
        time_horizon = 1
      )$health_main$impact,
    expected = 1299.682971) # Result on 2026-09-02

})



## RELATIVE IMPACT BY YEAR ######################################################

testthat::test_that("results correct |pathway_lifetable|impact_per_100k_inhab by year", {

  data <- exdat_lifetable

  results_by_year <-
    healthiar::attribute_lifetable(
      health_outcome = "yll",
      approach_exposure = "single_year",
      exp_central = 8.85,
      prop_pop_exp = 1,
      cutoff_central = 5,
      rr_central = 1.118,
      rr_increment = 10,
      erf_shape = "log_linear",
      age_group = data$age_group,
      sex = data$sex,
      bhd_central = data$deaths,
      population = data$midyear_population,
      year_of_analysis = 2019,
      min_age = 20
    )$health_detailed$results_by_year

  # The population is only kept in the year of analysis, so the years after it
  # have no denominator. Before, dividing by that missing population returned
  # Inf (or NaN if the impact was 0 too) instead of NA
  testthat::expect_false(
    object =
      any(
        is.infinite(results_by_year$impact_per_100k_inhab) |
          is.nan(results_by_year$impact_per_100k_inhab)))

})


# ERROR OR WARNING ########
## ERROR #########
testthat::test_that("error if length of age range higher than deaths", {

  data <- readRDS(testthat::test_path("testdata", "airqplus_pm_deaths_yll.rds"))
  data_mort <- readRDS(testthat::test_path("testdata", "mortality_input.rds"))
  data_lifetable <- readRDS(testthat::test_path("testdata", "lifetable_with_population.rds"))

  testthat::expect_error(
    object =
      healthiar::attribute_lifetable(
        health_outcome = "deaths",
        exp_central = rep(c(8, 9, 10), each = 100*2), # Fake data just for testing purposes
        prop_pop_exp = rep(c(0.2, 0.3, 0.5), each = 100*2), # Fake data just for testing purposes
        cutoff_central = data_mort$cutoff[2], # WHO AQG 2021
        rr_central = data_mort[2,"rr_central"],
        rr_lower = data_mort[2,"rr_lower"],
        rr_upper = data_mort[2,"rr_upper"],
        rr_increment = 10,
        erf_shape = "log_linear",
        age_group = rep(
          c(data_lifetable[["male"]]$age,
            data_lifetable[["female"]]$age),
          times = 3),
        sex = rep(
          c("male", "female"),
          each = 100,
          times = 20), # Should be 3
        population = rep(
          c(data_lifetable[["male"]]$population_2019,
            data_lifetable[["female"]]$population_2019),
          times = 3),
        bhd_central = rep(
          c(data[["pop"]]$number_of_deaths_male,
            data[["pop"]]$number_of_deaths_female),
          times = 3),
        year_of_analysis = 2019,
        info = data_mort$pollutant[2],
        min_age = if(is.na(data_mort$min_age[2])) NULL else data_mort$min_age[2]
      ),
    regexp = "Not clear what is the maximal length of your arguments: 600, 4000. Check: age_group, sex, exp_central."
  )
})


testthat::test_that("error if bhd argument contains 0", {

  data <- readRDS(testthat::test_path("testdata", "airqplus_pm_deaths_yll.rds"))

  data[["pop"]]$number_of_deaths_male[47] <- -1 # 47 chosen randomly

  ## argument deaths_male contains negative numbers
  testthat::expect_error(
    object = healthiar::attribute_lifetable(
      health_outcome = "deaths",
      approach_exposure = "constant",
      approach_newborns = "with_newborns",
      exp_central = data[["input"]]$mean_concentration,
      cutoff_central = data[["input"]]$cut_off_value,
      rr_central = data[["input"]]$relative_risk,
      rr_lower = data[["input"]]$relative_risk_lower,
      rr_upper = data[["input"]]$relative_risk_upper,
      rr_increment = 10,
      erf_shape = gsub("-", "_", data[["input"]]$calculation_method),
      age_group = rep(data[["pop"]][["age_from..."]], times = 2),
      sex = rep(c("male", "female"), each = 100),
      population = c(data[["pop"]]$midyear_population_male,
                     data[["pop"]]$midyear_population_female),
      bhd_central = c(data[["pop"]]$number_of_deaths_male,
                      data[["pop"]]$number_of_deaths_female),
      year_of_analysis =  data[["input"]]$start_year,
      min_age = data[["input"]]$apply_rr_from_age),

    regexp = "The values in the following arguments must be 0 or higher: bhd_central."
  )

})

testthat::test_that("error if population argument contains 0", {

  data <- readRDS(testthat::test_path("testdata", "airqplus_pm_deaths_yll.rds"))
  data_mort <- readRDS(testthat::test_path("testdata", "mortality_input.rds"))
  data_lifetable <- readRDS(testthat::test_path("testdata", "lifetable_with_population.rds"))

  data[["pop"]]$midyear_population_male[47] <- 0 # 47 chosen randomly

  ## argument population contains 0
  ## argument bhd contains 0
  testthat::expect_error(
    object = healthiar::attribute_lifetable(
      health_outcome = "deaths",
      approach_exposure = "constant",
      approach_newborns = "with_newborns",
      exp_central = data[["input"]]$mean_concentration,
      cutoff_central = data[["input"]]$cut_off_value,
      rr_central = data[["input"]]$relative_risk,
      rr_lower = data[["input"]]$relative_risk_lower,
      rr_upper = data[["input"]]$relative_risk_upper,
      rr_increment = 10,
      erf_shape = gsub("-", "_", data[["input"]]$calculation_method),
      age_group = rep(data[["pop"]][["age_from..."]], times = 2),
      sex = rep(c("male", "female"), each = 100),
      population = c(data[["pop"]]$midyear_population_male,
                     data[["pop"]]$midyear_population_female),
      bhd_central = c(data[["pop"]]$number_of_deaths_male,
                      data[["pop"]]$number_of_deaths_female),
      year_of_analysis =  data[["input"]]$start_year,
      min_age = data[["input"]]$apply_rr_from_age),

    regexp = "The values in the following arguments must be higher than 0: population."
  )
})

testthat::test_that("error if exposuer lower than 0 | lifetable", {

  data <- readRDS(testthat::test_path("testdata", "airqplus_pm_deaths_yll.rds"))
  data_mort <- readRDS(testthat::test_path("testdata", "mortality_input.rds"))
  data_lifetable <- readRDS(testthat::test_path("testdata", "lifetable_with_population.rds"))

  testthat::expect_error(
    object = healthiar::attribute_lifetable(
      health_outcome = "deaths",
      approach_exposure = "constant",
      approach_newborns = "with_newborns",
      exp_central = - 4,
      cutoff_central = 5,
      rr_central = data[["input"]]$relative_risk,
      rr_lower = data[["input"]]$relative_risk_lower,
      rr_upper = data[["input"]]$relative_risk_upper,
      rr_increment = 10,
      erf_shape = gsub("-", "_", data[["input"]]$calculation_method),
      age_group = rep(data[["pop"]][["age_from..."]], times = 2),
      sex = rep(c("male", "female"), each = 100),
      population = c(data[["pop"]]$midyear_population_male,
                     data[["pop"]]$midyear_population_female),
      bhd_central = c(data[["pop"]]$number_of_deaths_male,
                      data[["pop"]]$number_of_deaths_female),
      year_of_analysis =  data[["input"]]$start_year,
      min_age = data[["input"]]$apply_rr_from_age),

    regexp = "The values in the following arguments must not be lower than 0: exp_central."
  )
})

testthat::test_that("error if age_group is not a 1-year consecutive sequence", {

  data <- readRDS(testthat::test_path("testdata", "airqplus_pm_deaths_yll.rds"))

  attribute_lifetable_with_age_group <- function(age_group){
    healthiar::attribute_lifetable(
      health_outcome = "yll",
      approach_exposure = "single_year",
      exp_central = 8.85,
      prop_pop_exp = 1,
      cutoff_central = 5,
      rr_central = 1.118,
      rr_increment = 10,
      erf_shape = "log_linear",
      age_group = rep(age_group, times = 2),
      sex = rep(c("male", "female"), each = length(age_group)),
      population = rep(10000, 2 * length(age_group)),
      bhd_central = rep(50, 2 * length(age_group)),
      year_of_analysis = 2019,
      min_age = 20)
  }

  regexp_age_group <-
    "age_group must be a consecutive sequence of integer values where the difference between elements is 1."

  # 5-year age groups
  testthat::expect_error(
    object = attribute_lifetable_with_age_group(seq(0, 95, 5)),
    regexp = regexp_age_group,
    fixed = TRUE)

  # Gap in the sequence
  testthat::expect_error(
    object = attribute_lifetable_with_age_group(c(0:49, 60:99)),
    regexp = regexp_age_group,
    fixed = TRUE)

  # Not integers
  testthat::expect_error(
    object = attribute_lifetable_with_age_group(seq(0, 49.5, 0.5)),
    regexp = regexp_age_group,
    fixed = TRUE)

  # 1-year age groups must NOT raise the error
  # (the age groups are repeated for each sex, so the check must be done
  # on the distinct values and not on the vector as entered)
  testthat::expect_no_error(
    object = attribute_lifetable_with_age_group(0:99))
})

testthat::test_that("error if age_group is not a 1-year consecutive sequence in one life table", {

  # Age 50 is missing only for males. The ages of all life tables together
  # are consecutive (females have age 50), but the male cohort would jump
  # from age 49 to 51
  data <- exdat_lifetable[!(exdat_lifetable$sex == "male" & exdat_lifetable$age_group == 50), ]

  testthat::expect_error(
    object =
      healthiar::attribute_lifetable(
        health_outcome = "yll",
        approach_exposure = "single_year",
        exp_central = 8.85,
        cutoff_central = 5,
        rr_central = 1.118,
        rr_increment = 10,
        erf_shape = "log_linear",
        age_group = data$age_group,
        sex = data$sex,
        bhd_central = data$deaths,
        population = data$midyear_population,
        year_of_analysis = 2019),
    regexp = "This is not the case in: geo_id_micro = unspecified, sex = male.",
    fixed = TRUE)
})



testthat::test_that("error if health_outcome is missing or not an option", {

  data <- exdat_lifetable

  attribute_lifetable_with_health_outcome <-
    function(health_outcome) {
      healthiar::attribute_lifetable(
        health_outcome = health_outcome,
        exp_central = 8.85,
        cutoff_central = 5,
        rr_central = 1.118,
        rr_increment = 10,
        erf_shape = "log_linear",
        age_group = data$age_group,
        sex = data$sex,
        bhd_central = data$deaths,
        population = data$midyear_population,
        year_of_analysis = 2019,
        min_age = 20)
    }

  # health_outcome not entered (its default is NULL)
  testthat::expect_error(
    object = attribute_lifetable_with_health_outcome(health_outcome = NULL),
    regexp = "Please, enter a value for health_outcome")

  # Typo in health_outcome. Without this validation the wrong capitalization
  # led to a confusing error and, with constant exposure, even to YLL results
  testthat::expect_error(
    object = attribute_lifetable_with_health_outcome(health_outcome = "YLL"),
    regexp = "For health_outcome, please, type")

})

testthat::test_that("error if time_horizon lower than 1", {

  data <- exdat_lifetable

  # A time horizon of 1 covers only the year of analysis,
  # so lower values have no meaning
  testthat::expect_error(
    object =
      healthiar::attribute_lifetable(
        health_outcome = "yll",
        approach_exposure = "single_year",
        exp_central = 8.85,
        prop_pop_exp = 1,
        cutoff_central = 5,
        rr_central = 1.118,
        rr_increment = 10,
        erf_shape = "log_linear",
        age_group = data$age_group,
        sex = data$sex,
        bhd_central = data$deaths,
        population = data$midyear_population,
        year_of_analysis = 2019,
        min_age = 20,
        time_horizon = 0
      ),
    regexp = "time_horizon must be an integer value equal to or higher than 1.",
    fixed = TRUE)

})

## WARNING #########
testthat::test_that("warning if any bhd = 0", {

  data <- readRDS(testthat::test_path("testdata", "airqplus_pm_deaths_yll.rds"))
  data_mort <- readRDS(testthat::test_path("testdata", "mortality_input.rds"))
  data_lifetable <- readRDS(testthat::test_path("testdata", "lifetable_with_population.rds"))

  # Check that 0 in bhd is allowed allowed with warning
  population <- 
    c(data_lifetable[["male"]]$population_2019,
      data_lifetable[["female"]]$population_2019)
  population[99] <- 0.5 

  bhd_central <- 
    c(data[["pop"]]$number_of_deaths_male,
      data[["pop"]]$number_of_deaths_female)
  bhd_central[99] <- 0  
    

    testthat::expect_warning(
    object =
      healthiar::attribute_lifetable(
        health_outcome = "yll",
        approach_exposure = "single_year",
        exp_central = data_mort$exp[2], #exp CH 2019
        prop_pop_exp = 1,
        cutoff_central = data_mort$cutoff[2], # WHO AQG 2021
        rr_central = data_mort[2,"rr_central"],
        rr_lower = data_mort[2,"rr_lower"],
        rr_upper = data_mort[2,"rr_upper"],
        rr_increment = 10,
        erf_shape = "log_linear",
        age_group = c(data_lifetable[["male"]]$age,
                      data_lifetable[["female"]]$age),
        sex = rep(c("male", "female"), each = 100),
        population = population,
        bhd_central = bhd_central,
        year_of_analysis = 2019,
        info = data_mort$pollutant[2],
        min_age = if(is.na(data_mort$min_age[2])) NULL else data_mort$min_age[2]
      )$health_main$impact,
    regexp =
      "Zeros in bhd_ arguments are theoretically possible") # Result on 06 August 2026
})
