# QUANTITATIVE TEST ############################################################

# Hand calculation, e.g. female, age group 0:
#   bhd_micro = 10 * 400 / 4000 = 1
testthat::test_that("results correct |downscale_bhd|hand_calculation|", {

  testthat::expect_equal(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 65, 0, 65),
        sex_pop_macro = c("female", "female", "male", "male"),
        population_macro = c(4000, 1500, 4000, 1000),
        age_group_bhd_macro = c(0, 65, 0, 65),
        sex_bhd_macro = c("female", "female", "male", "male"),
        bhd_macro = c(10, 60, 20, 50),
        age_group_micro = c(0, 65, 0, 65),
        sex_micro = c("female", "female", "male", "male"),
        population_micro = c(400, 150, 400, 100))$bhd_micro,
    expected = c(1, 6, 2, 5)
  )
})

# Same hand calculation, but population_macro and population_micro are entered
# with the age groups c(0, 15, 65) and bhd_macro with c(0, 65).
# All data are aggregated to the common age groups c(0, 65) before
# downscaling, e.g. female, age group 0:
#   population_micro = 100 + 300 = 400
#   population_macro = 1000 + 3000 = 4000
#   bhd_micro = 10 * 400 / 4000 = 1
testthat::test_that("results correct |downscale_bhd|different_age_groups|", {

  testthat::expect_equal(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 15, 65, 0, 15, 65),
        sex_pop_macro = c("female", "female", "female", "male", "male", "male"),
        population_macro = c(1000, 3000, 1500, 1000, 3000, 1000),
        age_group_bhd_macro = c(0, 65, 0, 65),
        sex_bhd_macro = c("female", "female", "male", "male"),
        bhd_macro = c(10, 60, 20, 50),
        age_group_micro = c(0, 15, 65, 0, 15, 65),
        sex_micro = c("female", "female", "female", "male", "male", "male"),
        population_micro = c(100, 300, 150, 100, 300, 100)) |>
      dplyr::select(sex, age_group, age_group_range, bhd_micro),
    expected =
      tibble::tibble(
        sex = c("female", "female", "male", "male"),
        age_group = c(0, 65, 0, 65),
        age_group_range = c("0-64", "65+", "0-64", "65+"),
        bhd_micro = c(1, 6, 2, 5))
  )
})

# Same hand calculation, but the age groups of population_macro differ
# between the sexes (female c(0, 10, 65), male c(0, 15, 65)), while
# bhd_macro and population_micro have the age groups c(0, 10, 15, 65).
# The common age groups are determined for each sex and data set separately,
# i.e. c(0, 65) for both sexes (and not c(0, 10, 15, 65), which would require
# splitting [0, 15) of males and [10, 65) of females), e.g. male, age group 0:
#   population_micro = 100 + 100 + 200 = 400
#   population_macro = 2000 + 2000 = 4000
#   bhd_macro = 4 + 6 + 10 = 20
#   bhd_micro = 20 * 400 / 4000 = 2
testthat::test_that("results correct |downscale_bhd|different_age_groups_by_sex|", {

  testthat::expect_equal(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 10, 65, 0, 15, 65),
        sex_pop_macro = c("female", "female", "female", "male", "male", "male"),
        population_macro = c(1000, 3000, 1500, 2000, 2000, 1000),
        age_group_bhd_macro = rep(c(0, 10, 15, 65), times = 2),
        sex_bhd_macro = rep(c("female", "male"), each = 4),
        bhd_macro = c(2, 3, 5, 60, 4, 6, 10, 50),
        age_group_micro = rep(c(0, 10, 15, 65), times = 2),
        sex_micro = rep(c("female", "male"), each = 4),
        population_micro = c(50, 50, 300, 150, 100, 100, 200, 100)) |>
      dplyr::select(sex, age_group, age_group_range, bhd_micro),
    expected =
      tibble::tibble(
        sex = c("female", "female", "male", "male"),
        age_group = c(0, 65, 0, 65),
        age_group_range = c("0-64", "65+", "0-64", "65+"),
        bhd_micro = c(1, 6, 2, 5))
  )
})

# Without sex, the default "unspecified" is used.
# Hand calculation, e.g. age group 0:
#   bhd_micro = 100 * 2000 / 200000 = 1
testthat::test_that("results correct |downscale_bhd|without_sex|", {

  testthat::expect_equal(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 15, 65),
        population_macro = c(200000, 600000, 150000),
        age_group_bhd_macro = c(0, 15, 65),
        bhd_macro = c(100, 1500, 7000),
        age_group_micro = c(0, 15, 65),
        population_micro = c(2000, 6000, 3000)) |>
      dplyr::select(sex, age_group, bhd_micro),
    expected =
      tibble::tibble(
        sex = c("unspecified", "unspecified", "unspecified"),
        age_group = c(0, 15, 65),
        bhd_micro = c(1, 15, 140))
  )
})

# Same hand calculation as for different age groups, but with two micro units.
# Micro unit a is the one of the previous test, micro unit b is smaller, e.g.
# micro unit b, female, age group 0:
#   population_micro = 50 + 150 = 200
#   population_macro = 1000 + 3000 = 4000
#   bhd_micro = 10 * 200 / 4000 = 0.5
testthat::test_that("results correct |downscale_bhd|geo_id_micro|", {

  testthat::expect_equal(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 15, 65, 0, 15, 65),
        sex_pop_macro = c("female", "female", "female", "male", "male", "male"),
        population_macro = c(1000, 3000, 1500, 1000, 3000, 1000),
        age_group_bhd_macro = c(0, 65, 0, 65),
        sex_bhd_macro = c("female", "female", "male", "male"),
        bhd_macro = c(10, 60, 20, 50),
        age_group_micro = rep(c(0, 15, 65), times = 4),
        sex_micro = rep(c("female", "male"), each = 3, times = 2),
        population_micro = c(100, 300, 150, 100, 300, 100,
                             50, 150, 30, 50, 150, 20),
        geo_id_micro = rep(c("a", "b"), each = 6)) |>
      dplyr::select(geo_id_micro, sex, age_group, age_group_range, bhd_micro),
    expected =
      tibble::tibble(
        geo_id_micro = rep(c("a", "b"), each = 4),
        sex = rep(c("female", "male"), each = 2, times = 2),
        age_group = rep(c(0, 65), times = 4),
        age_group_range = rep(c("0-64", "65+"), times = 4),
        bhd_micro = c(1, 6, 2, 5, 0.5, 1.2, 1, 1))
  )
})

# A micro unit can be entered for only one of the sexes of the macro level.
# Only rows of that sex are returned (no empty rows for the other sex).
# Same hand calculation as above, female only
testthat::test_that("results correct |downscale_bhd|micro_unit_one_sex|", {

  testthat::expect_equal(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 65, 0, 65),
        sex_pop_macro = c("female", "female", "male", "male"),
        population_macro = c(4000, 1500, 4000, 1000),
        age_group_bhd_macro = c(0, 65, 0, 65),
        sex_bhd_macro = c("female", "female", "male", "male"),
        bhd_macro = c(10, 60, 20, 50),
        age_group_micro = c(0, 65),
        sex_micro = c("female", "female"),
        population_micro = c(400, 150)) |>
      dplyr::select(sex, age_group, bhd_micro),
    expected =
      tibble::tibble(
        sex = c("female", "female"),
        age_group = c(0, 65),
        bhd_micro = c(1, 6))
  )
})

# If the micro units cover the whole macro unit, the downscaled baseline
# health data have to add up to the baseline health data of the macro unit
testthat::test_that("results correct |downscale_bhd|micro_units_add_up_to_macro_unit|", {

  bhd_macro <- c(100, 1500, 7000)

  testthat::expect_equal(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 15, 65),
        population_macro = c(7000, 19000, 5000),
        age_group_bhd_macro = c(0, 15, 65),
        bhd_macro = bhd_macro,
        age_group_micro = c(0, 15, 65, 0, 15, 65),
        population_micro = c(2000, 7000, 1000, 5000, 12000, 4000),
        geo_id_micro = c("a", "a", "a", "b", "b", "b")) |>
      dplyr::summarize(.by = age_group, bhd = sum(bhd_micro)) |>
      dplyr::pull(bhd),
    expected = bhd_macro
  )
})

# Several health outcomes at once have to give the same results as one call
# per health outcome. Hospital admissions are only available for c(0, 65), but
# the deaths have to keep their finer age groups c(0, 15, 65), because the
# common age groups are determined for each health outcome separately
testthat::test_that("results the same |downscale_bhd|health_outcome|", {

  downscale_one <- function(age_group_bhd_macro, bhd_macro, health_outcome){
    healthiar::downscale_bhd(
      age_group_pop_macro = c(0, 15, 65),
      population_macro = c(200000, 600000, 150000),
      age_group_bhd_macro = age_group_bhd_macro,
      bhd_macro = bhd_macro,
      health_outcome = health_outcome,
      age_group_micro = c(0, 15, 65, 0, 15, 65),
      population_micro = c(2000, 7000, 1000, 5000, 12000, 4000),
      geo_id_micro = c("a", "a", "a", "b", "b", "b"))
  }

  testthat::expect_equal(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 15, 65),
        population_macro = c(200000, 600000, 150000),
        age_group_bhd_macro = c(0, 15, 65, 0, 65),
        bhd_macro = c(100, 1500, 7000, 3000, 9000),
        health_outcome = c("deaths", "deaths", "deaths",
                           "hospital_admissions", "hospital_admissions"),
        age_group_micro = c(0, 15, 65, 0, 15, 65),
        population_micro = c(2000, 7000, 1000, 5000, 12000, 4000),
        geo_id_micro = c("a", "a", "a", "b", "b", "b")),
    expected =
      dplyr::bind_rows(
        downscale_one(c(0, 15, 65), c(100, 1500, 7000), "deaths"),
        downscale_one(c(0, 65), c(3000, 9000), "hospital_admissions"))
  )
})

# The columns to be used in attribute_... functions have to be copies of the
# population and the downscaled baseline health data of the micro units
testthat::test_that("results the same |downscale_bhd|for_attribute|", {

  output <-
    healthiar::downscale_bhd(
      age_group_pop_macro = c(0, 15, 65),
      population_macro = c(200000, 600000, 150000),
      age_group_bhd_macro = c(0, 65),
      bhd_macro = c(1600, 7000),
      age_group_micro = c(0, 15, 65),
      population_micro = c(2000, 6000, 3000))

  testthat::expect_equal(
    object = output |>
      dplyr::select(population_for_attribute, bhd_for_attribute),
    expected = output |>
      dplyr::select(population_for_attribute = population_micro,
                    bhd_for_attribute = bhd_micro)
  )
})

# If bhd_macro starts at a higher age than the population, the younger age
# groups of the population are not used. The result has to be the same as if
# the population had been entered from that age on
testthat::test_that("results the same |downscale_bhd|bhd_starts_later|", {

  testthat::expect_equal(
    object =
      suppressWarnings(
        healthiar::downscale_bhd(
          age_group_pop_macro = c(0, 15, 65),
          population_macro = c(200000, 600000, 150000),
          age_group_bhd_macro = c(15, 65), # starts at 15
          bhd_macro = c(1500, 7000),
          age_group_micro = c(0, 15, 65),
          population_micro = c(2000, 6000, 3000))),
    expected =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(15, 65),
        population_macro = c(600000, 150000),
        age_group_bhd_macro = c(15, 65),
        bhd_macro = c(1500, 7000),
        age_group_micro = c(15, 65),
        population_micro = c(6000, 3000))
  )
})

# With several health outcomes, the age range is determined for each health
# outcome separately: the deaths keep the age group 0, the hospital admissions
# (from age 15) do not use the population below 15
testthat::test_that("results the same |downscale_bhd|health_outcome_starts_later|", {

  output <-
    suppressWarnings(
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 15, 65),
        population_macro = c(200000, 600000, 150000),
        age_group_bhd_macro = c(0, 15, 65, 15, 65),
        bhd_macro = c(100, 1500, 7000, 3000, 9000),
        health_outcome = c("deaths", "deaths", "deaths",
                           "hospital_admissions", "hospital_admissions"),
        age_group_micro = c(0, 15, 65),
        population_micro = c(2000, 6000, 3000)))

  testthat::expect_equal(
    object = output$age_group,
    expected = c(0, 15, 65, 15, 65)
  )

  testthat::expect_equal(
    object = output$bhd_micro,
    expected = c(100 * 2000 / 200000, 1500 * 6000 / 600000, 7000 * 3000 / 150000,
                 3000 * 6000 / 600000, 9000 * 3000 / 150000)
  )
})

# sex entered as factor with a level that does not occur in the data
# ("other") has to give the same result as sex entered as text
testthat::test_that("results the same |downscale_bhd|sex_factor|", {

  downscale_with_sex <- function(sex){
    healthiar::downscale_bhd(
      age_group_pop_macro = c(0, 65, 0, 65),
      sex_pop_macro = sex,
      population_macro = c(400000, 100000, 380000, 80000),
      age_group_bhd_macro = c(0, 65, 0, 65),
      sex_bhd_macro = sex,
      bhd_macro = c(200, 3000, 250, 2800),
      age_group_micro = c(0, 65, 0, 65),
      sex_micro = sex,
      population_micro = c(4000, 1000, 3800, 800))
  }

  sex_as_text <- c("female", "female", "male", "male")

  testthat::expect_equal(
    object =
      downscale_with_sex(
        factor(sex_as_text, levels = c("female", "male", "other"))),
    expected = downscale_with_sex(sex_as_text)
  )
})

# geo_id_micro entered as factor with a level that does not occur in the data
# ("c") has to give the same result as geo_id_micro entered as text,
# and the unused level must not appear in the output
testthat::test_that("results the same |downscale_bhd|geo_id_micro_factor|", {

  downscale_with_geo_id <- function(geo_id_micro){
    healthiar::downscale_bhd(
      age_group_pop_macro = c(0, 65),
      population_macro = c(400000, 100000),
      age_group_bhd_macro = c(0, 65),
      bhd_macro = c(200, 3000),
      age_group_micro = c(0, 65, 0, 65),
      population_micro = c(4000, 1000, 3800, 800),
      geo_id_micro = geo_id_micro)
  }

  geo_id_as_text <- c("a", "a", "b", "b")

  output_factor <-
    downscale_with_geo_id(
      factor(geo_id_as_text, levels = c("a", "b", "c")))

  testthat::expect_equal(
    object =
      dplyr::mutate(output_factor, geo_id_micro = as.character(geo_id_micro)),
    expected = downscale_with_geo_id(geo_id_as_text)
  )

  testthat::expect_equal(
    object = levels(output_factor$geo_id_micro),
    expected = c("a", "b")
  )
})

# health_outcome entered as factor with a level that does not occur in the
# data ("hospital_admissions") has to give the same result as health_outcome
# entered as text
testthat::test_that("results the same |downscale_bhd|health_outcome_factor|", {

  downscale_with_health_outcome <- function(health_outcome){
    healthiar::downscale_bhd(
      age_group_pop_macro = c(0, 65),
      population_macro = c(400000, 100000),
      age_group_bhd_macro = c(0, 65),
      bhd_macro = c(200, 3000),
      health_outcome = health_outcome,
      age_group_micro = c(0, 65),
      population_micro = c(4000, 1000))
  }

  health_outcome_as_text <- c("deaths", "deaths")

  testthat::expect_equal(
    object =
      downscale_with_health_outcome(
        factor(health_outcome_as_text,
               levels = c("deaths", "hospital_admissions"))),
    expected = downscale_with_health_outcome(health_outcome_as_text)
  )
})

# Without health_outcome, the default "unspecified" is used, i.e. the results
# have to be the same as with health_outcome = "unspecified" entered
testthat::test_that("results the same |downscale_bhd|without_health_outcome|", {

  testthat::expect_equal(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 65),
        population_macro = c(400000, 100000),
        age_group_bhd_macro = c(0, 65),
        bhd_macro = c(200, 3000),
        age_group_micro = c(0, 65),
        population_micro = c(4000, 1000)),
    expected =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 65),
        population_macro = c(400000, 100000),
        age_group_bhd_macro = c(0, 65),
        bhd_macro = c(200, 3000),
        health_outcome = "unspecified",
        age_group_micro = c(0, 65),
        population_micro = c(4000, 1000))
  )
})

# Real data: deaths and mid-year population of Switzerland and its 26 cantons
# by sex and 5-year age group in 2023 from Eurostat (built by
# data-raw/eurostat_ch_cantons_2023.R). The deaths of Switzerland are entered
# in the age groups c(0, 65, 80) only, the population in 5-year age groups.
# The downscaled deaths of each canton have to equal the rate of Switzerland
# multiplied by the population of the canton (by sex and common age group),
# and, as the cantons cover the whole country, they have to add up to the
# deaths of Switzerland
testthat::test_that("results correct |downscale_bhd|real_data|", {

  data <-
    readRDS(testthat::test_path("testdata", "eurostat_ch_cantons_2023.rds")) |>
    dplyr::mutate(
      age_group_common = c(0, 65, 80)[findInterval(age_group, c(0, 65, 80))])

  macro <- data |> dplyr::filter(geo == "CH")
  micro <- data |> dplyr::filter(geo != "CH")

  bhd_macro <-
    macro |>
    dplyr::summarise(
      deaths = sum(deaths),
      population = sum(population),
      .by = c(sex, age_group_common))

  output <-
    healthiar::downscale_bhd(
      age_group_pop_macro = macro$age_group,
      sex_pop_macro = macro$sex,
      population_macro = macro$population,
      age_group_bhd_macro = bhd_macro$age_group_common,
      sex_bhd_macro = bhd_macro$sex,
      bhd_macro = bhd_macro$deaths,
      age_group_micro = micro$age_group,
      sex_micro = micro$sex,
      population_micro = micro$population,
      geo_id_micro = micro$geo)

  # Downscaling by hand
  expected <-
    micro |>
    dplyr::summarise(
      population_micro = sum(population),
      .by = c(geo, sex, age_group_common)) |>
    dplyr::left_join(bhd_macro, by = c("sex", "age_group_common")) |>
    dplyr::mutate(bhd_micro = deaths * population_micro / population)

  testthat::expect_equal(
    object =
      output |>
      dplyr::select(geo = geo_id_micro, sex, age_group_common = age_group,
                    bhd_micro) |>
      dplyr::arrange(geo, sex, age_group_common),
    expected =
      expected |>
      dplyr::select(geo, sex, age_group_common, bhd_micro) |>
      dplyr::arrange(geo, sex, age_group_common) |>
      tibble::as_tibble()
  )

  testthat::expect_equal(
    object =
      output |>
      dplyr::summarise(bhd = sum(bhd_micro), .by = c(sex, age_group)) |>
      dplyr::arrange(sex, age_group) |>
      dplyr::pull(bhd),
    expected =
      bhd_macro |>
      dplyr::arrange(sex, age_group_common) |>
      dplyr::pull(deaths)
  )
})

# ERROR OR WARNING ########
## ERROR #########

testthat::test_that("error if not numeric|downscale_bhd", {

  testthat::expect_error(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 15, 65),
        population_macro = c(200000, 600000, 150000),
        age_group_bhd_macro = c(0, 15, 65),
        bhd_macro = c(100, 1500, 7000),
        age_group_micro = c("0-14", "15-64", "65+"), # should be numeric
        population_micro = c(2000, 6000, 3000)),
    regexp = "The following arguments should be numeric without NA or Inf: age_group_micro."
  )
})

testthat::test_that("error if NA in numeric argument|downscale_bhd", {

  testthat::expect_error(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 15, 65),
        population_macro = c(200000, 600000, 150000),
        age_group_bhd_macro = c(0, 15, 65),
        bhd_macro = c(100, NA, 7000), # NA should not be there
        age_group_micro = c(0, 15, 65),
        population_micro = c(2000, 6000, 3000)),
    regexp = "The following arguments should be numeric without NA or Inf: bhd_macro."
  )
})

# Inf in population_macro would otherwise silently give bhd_micro = 0
testthat::test_that("error if Inf in numeric argument|downscale_bhd", {

  testthat::expect_error(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 15, 65),
        population_macro = c(200000, Inf, 150000), # Inf should not be there
        age_group_bhd_macro = c(0, 15, 65),
        bhd_macro = c(100, 1500, 7000),
        age_group_micro = c(0, 15, 65),
        population_micro = c(2000, 6000, 3000)),
    regexp = "The following arguments should be numeric without NA or Inf: population_macro."
  )
})

testthat::test_that("error if NA in other argument|downscale_bhd", {

  testthat::expect_error(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 15, 65),
        population_macro = c(200000, 600000, 150000),
        age_group_bhd_macro = c(0, 15, 65),
        bhd_macro = c(100, 1500, 7000),
        age_group_micro = c(0, 15, 65),
        population_micro = c(2000, 6000, 3000),
        geo_id_micro = c("a", NA, "a")), # NA should not be there
    regexp = "The following arguments must not contain NA: geo_id_micro."
  )
})

testthat::test_that("error if different length|downscale_bhd", {

  testthat::expect_error(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 15, 65),
        population_macro = c(200000, 600000), # one value missing
        age_group_bhd_macro = c(0, 15, 65),
        bhd_macro = c(100, 1500, 7000),
        age_group_micro = c(0, 15, 65),
        population_micro = c(2000, 6000, 3000)),
    regexp = "The following variables must all have the same length: age_group_pop_macro, population_macro, sex_pop_macro."
  )
})

testthat::test_that("error if optional argument has different length|downscale_bhd", {

  testthat::expect_error(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 15, 65),
        population_macro = c(200000, 600000, 150000),
        age_group_bhd_macro = c(0, 15, 65),
        bhd_macro = c(100, 1500, 7000),
        health_outcome = c("deaths", "deaths"), # neither 1 nor 3 values
        age_group_micro = c(0, 15, 65),
        population_micro = c(2000, 6000, 3000)),
    regexp = "The following variables must all have the same length: age_group_bhd_macro, bhd_macro, sex_bhd_macro, health_outcome."
  )
})

testthat::test_that("error if lower than 0|downscale_bhd", {

  testthat::expect_error(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 15, 65),
        population_macro = c(200000, 600000, 150000),
        age_group_bhd_macro = c(0, 15, 65),
        bhd_macro = c(100, -1500, 7000), # negative value should not be there
        age_group_micro = c(0, 15, 65),
        population_micro = c(2000, 6000, 3000)),
    regexp = "The values of bhd_macro must be greater than or equal to 0."
  )
})

testthat::test_that("error if population_macro is 0|downscale_bhd", {

  testthat::expect_error(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 15, 65),
        population_macro = c(0, 600000, 150000), # 0 should not be there
        age_group_bhd_macro = c(0, 15, 65),
        bhd_macro = c(100, 1500, 7000),
        age_group_micro = c(0, 15, 65),
        population_micro = c(2000, 6000, 3000)),
    regexp = "The values of population_macro must be greater than 0."
  )
})

testthat::test_that("error if age group not whole number|downscale_bhd", {

  testthat::expect_error(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 15.5, 65), # 15.5 is not a whole number
        population_macro = c(200000, 600000, 150000),
        age_group_bhd_macro = c(0, 15, 65),
        bhd_macro = c(100, 1500, 7000),
        age_group_micro = c(0, 15, 65),
        population_micro = c(2000, 6000, 3000)),
    regexp = "age_group_pop_macro must contain whole numeric value"
  )
})

testthat::test_that("error if age group duplicated|downscale_bhd", {

  testthat::expect_error(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 15, 65),
        population_macro = c(200000, 600000, 150000),
        age_group_bhd_macro = c(0, 15, 65),
        bhd_macro = c(100, 1500, 7000),
        age_group_micro = c(0, 15, 15), # 15 twice
        population_micro = c(2000, 6000, 3000)),
    regexp = "Each age group must appear only once in population_micro"
  )
})

testthat::test_that("error if sex categories of bhd_macro do not match|downscale_bhd", {

  testthat::expect_error(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 0),
        sex_pop_macro = c("female", "male"),
        population_macro = c(1000, 1000),
        age_group_bhd_macro = 0,
        sex_bhd_macro = "female", # male is missing
        bhd_macro = 10,
        age_group_micro = c(0, 0),
        sex_micro = c("female", "male"),
        population_micro = c(100, 100)),
    regexp = "sex_bhd_macro must contain the same categories as sex_pop_macro"
  )
})

testthat::test_that("error if sex categories of micro do not match|downscale_bhd", {

  testthat::expect_error(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 0),
        sex_pop_macro = c("female", "male"),
        population_macro = c(1000, 1000),
        age_group_bhd_macro = c(0, 0),
        sex_bhd_macro = c("female", "male"),
        bhd_macro = c(10, 10),
        age_group_micro = 0,
        population_micro = 100), # sex_micro missing, i.e. "unspecified"
    regexp = "sex_micro must only contain categories of sex_pop_macro"
  )
})

testthat::test_that("error if youngest age group differs|downscale_bhd", {

  testthat::expect_error(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 15, 65),
        population_macro = c(200000, 600000, 150000),
        age_group_bhd_macro = c(0, 15, 65),
        bhd_macro = c(100, 1500, 7000),
        age_group_micro = c(5, 15, 65), # starts at 5 instead of 0
        population_micro = c(2000, 6000, 3000)),
    regexp = "The youngest age group must start at the same age in age_group_pop_macro and age_group_micro"
  )
})

testthat::test_that("error if youngest age group of bhd_macro differs between sexes|downscale_bhd", {

  testthat::expect_error(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = rep(c(0, 15, 65), times = 2),
        sex_pop_macro = rep(c("female", "male"), each = 3),
        population_macro = c(1000, 3000, 1500, 1000, 3000, 1000),
        age_group_bhd_macro = c(0, 65, 15, 65), # males start at 15
        sex_bhd_macro = c("female", "female", "male", "male"),
        bhd_macro = c(10, 60, 20, 50),
        age_group_micro = rep(c(0, 15, 65), times = 2),
        sex_micro = rep(c("female", "male"), each = 3),
        population_micro = c(100, 300, 150, 100, 300, 100)),
    regexp = "The youngest age group of age_group_bhd_macro must start at the same age for all sexes. The youngest age groups entered start at: 0, 15.",
    fixed = TRUE
  )
})

testthat::test_that("error if population starts later than bhd_macro|downscale_bhd", {

  testthat::expect_error(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(15, 65), # starts at 15
        population_macro = c(600000, 150000),
        age_group_bhd_macro = c(0, 15, 65), # starts at 0
        bhd_macro = c(100, 1500, 7000),
        age_group_micro = c(15, 65),
        population_micro = c(6000, 3000)),
    regexp = "The population starts at age 15, but bhd_macro starts at age 0"
  )
})

testthat::test_that("error if bhd_macro starts within an age group of the population|downscale_bhd", {

  testthat::expect_error(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 15, 65),
        population_macro = c(200000, 600000, 150000),
        age_group_bhd_macro = c(30, 65), # 30 is within the age group 15-64
        bhd_macro = c(1500, 7000),
        age_group_micro = c(0, 15, 65),
        population_micro = c(2000, 6000, 3000)),
    regexp = "bhd_macro starts at age 30, which is not the start of an age group"
  )
})

## WARNING #########

testthat::test_that("warning if population restricted to age range of bhd_macro|downscale_bhd", {

  testthat::expect_warning(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 15, 65),
        population_macro = c(200000, 600000, 150000),
        age_group_bhd_macro = c(15, 65), # starts at 15
        bhd_macro = c(1500, 7000),
        age_group_micro = c(0, 15, 65),
        population_micro = c(2000, 6000, 3000)),
    regexp = "bhd_macro starts at age 15. The age groups of population_macro and population_micro below 15 were not used."
  )
})

testthat::test_that("warning if population_micro larger than population_macro|downscale_bhd", {

  testthat::expect_warning(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 15, 65),
        population_macro = c(200000, 600000, 150000),
        age_group_bhd_macro = c(0, 15, 65),
        bhd_macro = c(100, 1500, 7000),
        age_group_micro = c(0, 15, 65),
        population_micro = c(2000, 6000, 300000)), # larger than macro
    regexp = "population_micro is larger than population_macro"
  )
})
