# QUANTITATIVE TEST ############################################################

# Curtin & Klein (1995). Direct standardization (age-adjusted death rates).
# Healthy People 2000 Statistical Notes No. 6 (Revised). National Center for
# Health Statistics. https://www.cdc.gov/nchs/data/statnt/statnt06rv.pdf
# Worked example of indirect standardization: the death rates of community A
# (Table A) are applied to the population of community B, giving the expected
# deaths of community B (Table IV): 120, 120 and 60.
# Adaptation: deaths and population of community A are multiplied by 10.
# This leaves the rates (20, 40 and 60 per 1,000) and therefore the expected
# deaths unchanged, but makes community B fit into community A (otherwise
# downscale_bhd() warns that population_micro is larger than population_macro)
testthat::test_that("results correct |downscale_bhd|curtin_1995|", {

  testthat::expect_equal(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 35, 65),
        population_macro = c(1000, 3000, 6000) * 10,
        age_group_bhd_macro = c(0, 35, 65),
        bhd_macro = c(20, 120, 360) * 10,
        age_group_micro = c(0, 35, 65),
        population_micro = c(6000, 3000, 1000))$bhd_micro,
    expected = c(120, 120, 60)
  )
})

# Curtin & Klein (1995), as above, with the population of age group 0-34
# split into 0-14 and 15-34 (macro: 4,000 + 6,000 = 10,000;
# micro: 2,500 + 3,500 = 6,000), while bhd_macro keeps c(0, 35, 65).
# downscale_bhd() has to aggregate the population back to the common age
# groups c(0, 35, 65), so the expected deaths of Table IV cannot change
testthat::test_that("results correct |downscale_bhd|different_age_groups|", {

  testthat::expect_equal(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 15, 35, 65),
        population_macro = c(4000, 6000, 30000, 60000),
        age_group_bhd_macro = c(0, 35, 65),
        bhd_macro = c(200, 1200, 3600),
        age_group_micro = c(0, 15, 35, 65),
        population_micro = c(2500, 3500, 3000, 1000)) |>
      dplyr::select(age_group_range, bhd_micro),
    expected =
      tibble::tibble(
        age_group_range = c("0-34", "35-64", "65+"),
        bhd_micro = c(120, 120, 60))
  )
})

# Curtin & Klein (1995), as above, for two sexes with the same data, but with
# the age group 0-34 split differently in each data set and sex
# (sums unchanged):
#   population_macro: female c(0, 15, 35, 65), male c(0, 25, 35, 65)
#   bhd_macro and population_micro: c(0, 15, 25, 35, 65) for both sexes
# The common age groups are determined for each sex and data set separately,
# i.e. c(0, 35, 65) (and not c(0, 15, 25, 35, 65), which would require
# splitting 0-24 of males and 15-34 of females). So the expected deaths of
# Table IV cannot change for either sex
testthat::test_that("results correct |downscale_bhd|different_age_groups_by_sex|", {

  testthat::expect_equal(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(0, 15, 35, 65, 0, 25, 35, 65),
        sex_pop_macro = rep(c("female", "male"), each = 4),
        population_macro = c(4000, 6000, 30000, 60000,
                             7000, 3000, 30000, 60000),
        age_group_bhd_macro = rep(c(0, 15, 25, 35, 65), times = 2),
        sex_bhd_macro = rep(c("female", "male"), each = 5),
        bhd_macro = rep(c(50, 50, 100, 1200, 3600), times = 2),
        age_group_micro = rep(c(0, 15, 25, 35, 65), times = 2),
        sex_micro = rep(c("female", "male"), each = 5),
        population_micro = rep(c(1000, 2000, 3000, 3000, 1000), times = 2)) |>
      dplyr::select(sex, age_group_range, bhd_micro),
    expected =
      tibble::tibble(
        sex = rep(c("female", "male"), each = 3),
        age_group_range = rep(c("0-34", "35-64", "65+"), times = 2),
        bhd_micro = rep(c(120, 120, 60), times = 2))
  )
})

# Schoenbach (1999). Standardization of rates and ratios. In: Understanding the
# fundamentals of epidemiology, chapter 6, Table 3 and SMR calculation.
# https://www.epidemiolog.net/evolving/Standardization.pdf
# The death rates of the standard population (40-49: 30 deaths / 30,000
# persons; 50-59: 120 / 40,000) are applied to two occupations at once.
# The expected deaths by age are given in the source:
#   occupation A: 0.001 * 1,000 = 1 and 0.003 * 5,000 = 15
#   occupation B: 0.001 * 5,000 = 5 and 0.003 * 1,000 = 3
testthat::test_that("results correct |downscale_bhd|schoenbach_1999|", {

  testthat::expect_equal(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = c(40, 50),
        population_macro = c(30000, 40000),
        age_group_bhd_macro = c(40, 50),
        bhd_macro = c(30, 120),
        age_group_micro = c(40, 50, 40, 50),
        population_micro = c(1000, 5000, 5000, 1000),
        geo_id_micro = c("A", "A", "B", "B"))$bhd_micro,
    expected = c(1, 15, 5, 3)
  )
})

# Curtin & Klein (1995), as above, with the data of Table A as females and
# twice the deaths as males at macro level. The micro unit is entered only
# for females, so only the female rows are returned (no empty rows for males)
# with the expected deaths of Table IV
testthat::test_that("results correct |downscale_bhd|micro_unit_one_sex|", {

  testthat::expect_equal(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = rep(c(0, 35, 65), times = 2),
        sex_pop_macro = rep(c("female", "male"), each = 3),
        population_macro = rep(c(10000, 30000, 60000), times = 2),
        age_group_bhd_macro = rep(c(0, 35, 65), times = 2),
        sex_bhd_macro = rep(c("female", "male"), each = 3),
        bhd_macro = c(200, 1200, 3600, 400, 2400, 7200),
        age_group_micro = c(0, 35, 65),
        sex_micro = "female",
        population_micro = c(6000, 3000, 1000)) |>
      dplyr::select(sex, bhd_micro),
    expected =
      tibble::tibble(
        sex = c("female", "female", "female"),
        bhd_micro = c(120, 120, 60))
  )
})

# Several health outcomes at once have to give the same results as one call
# per health outcome. Hospital admissions are only available for c(0, 65), but
# the deaths have to keep their finer age groups c(0, 15, 65), because the
# common age groups are determined for each health outcome separately
testthat::test_that("results the same |downscale_bhd|health_outcome_bhd_macro|", {

  downscale_one <- function(age_group_bhd_macro, bhd_macro, health_outcome_bhd_macro){
    healthiar::downscale_bhd(
      age_group_pop_macro = c(0, 15, 65),
      population_macro = c(200000, 600000, 150000),
      age_group_bhd_macro = age_group_bhd_macro,
      bhd_macro = bhd_macro,
      health_outcome_bhd_macro = health_outcome_bhd_macro,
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
        health_outcome_bhd_macro = c("deaths", "deaths", "deaths",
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

# Curtin & Klein (1995), as above, but bhd_macro is entered only from age 35,
# while the population starts at 0. The population below 35 is not used,
# so the expected deaths are those of Table IV from age 35: 120 and 60
testthat::test_that("results correct |downscale_bhd|bhd_starts_later|", {

  testthat::expect_equal(
    object =
      suppressWarnings(
        healthiar::downscale_bhd(
          age_group_pop_macro = c(0, 35, 65),
          population_macro = c(10000, 30000, 60000),
          age_group_bhd_macro = c(35, 65), # starts at 35
          bhd_macro = c(1200, 3600),
          age_group_micro = c(0, 35, 65),
          population_micro = c(6000, 3000, 1000))) |>
      dplyr::select(age_group_range, bhd_micro),
    expected =
      tibble::tibble(
        age_group_range = c("35-64", "65+"),
        bhd_micro = c(120, 60))
  )
})

# Curtin & Klein (1995), as above, with two health outcomes: the same deaths
# entered from age 0 and from age 35. The age range is determined for each
# health outcome separately, so the first keeps the age group 0-34 and the
# second does not use the population below 35. Expected deaths of Table IV:
# 120, 120 and 60 (from age 0) and 120 and 60 (from age 35)
testthat::test_that("results correct |downscale_bhd|health_outcome_starts_later|", {

  testthat::expect_equal(
    object =
      suppressWarnings(
        healthiar::downscale_bhd(
          age_group_pop_macro = c(0, 35, 65),
          population_macro = c(10000, 30000, 60000),
          age_group_bhd_macro = c(0, 35, 65, 35, 65),
          bhd_macro = c(200, 1200, 3600, 1200, 3600),
          health_outcome_bhd_macro = c("from_0", "from_0", "from_0",
                                       "from_35", "from_35"),
          age_group_micro = c(0, 35, 65),
          population_micro = c(6000, 3000, 1000)))$bhd_micro,
    expected = c(120, 120, 60, 120, 60)
  )
})

# Curtin & Klein (1995), as above, for two years entered as info: 2020 with
# the data of Table A and 2021 with twice the deaths at macro level.
# The population of community B is entered for two micro units (a and b),
# so the micro data have more rows (12) than the macro data (6) and both
# micro units share the macro rows of the same year.
# Each year has to be downscaled with its own rates, so the expected deaths
# of Table IV for 2020 (120, 120 and 60) and twice them for 2021, in each
# micro unit
testthat::test_that("results correct |downscale_bhd|info|", {

  testthat::expect_equal(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = rep(c(0, 35, 65), times = 2),
        population_macro = rep(c(10000, 30000, 60000), times = 2),
        info_pop_macro = rep(c(2020, 2021), each = 3),
        age_group_bhd_macro = rep(c(0, 35, 65), times = 2),
        bhd_macro = c(200, 1200, 3600, 400, 2400, 7200),
        info_bhd_macro = rep(c(2020, 2021), each = 3),
        age_group_micro = rep(c(0, 35, 65), times = 4),
        population_micro = rep(c(6000, 3000, 1000), times = 4),
        geo_id_micro = rep(c("a", "b"), each = 3, times = 2),
        info_micro = rep(c(2020, 2021), each = 6))$bhd_micro,
    expected = c(120, 120, 60, 120, 120, 60, # 2020: a, b
                 240, 240, 120, 240, 240, 120) # 2021: a, b
  )
})

# sex, geo_id_micro and health_outcome_bhd_macro entered as factors with a
# level that does not occur in the data have to give the same result as
# entered as text, and the unused level of geo_id_micro must not appear in the
# output
testthat::test_that("results the same |downscale_bhd|factor|", {

  downscale_with <- function(sex, geo_id_micro, health_outcome_bhd_macro){
    healthiar::downscale_bhd(
      age_group_pop_macro = c(0, 65, 0, 65),
      sex_pop_macro = sex,
      population_macro = c(400000, 100000, 380000, 80000),
      age_group_bhd_macro = c(0, 65, 0, 65),
      sex_bhd_macro = sex,
      bhd_macro = c(200, 3000, 250, 2800),
      health_outcome_bhd_macro = health_outcome_bhd_macro,
      age_group_micro = rep(c(0, 65), times = 4),
      sex_micro = rep(sex, times = 2),
      population_micro = c(4000, 1000, 3800, 800, 2000, 500, 1900, 400),
      geo_id_micro = geo_id_micro)
  }

  sex_as_text <- c("female", "female", "male", "male")
  geo_id_as_text <- rep(c("a", "b"), each = 4)
  health_outcome_as_text <- "deaths"

  output_factor <-
    downscale_with(
      sex = factor(sex_as_text, levels = c("female", "male", "other")),
      geo_id_micro = factor(geo_id_as_text, levels = c("a", "b", "c")),
      health_outcome_bhd_macro = factor(health_outcome_as_text,
                                        levels = c("deaths", "hospital_admissions")))

  testthat::expect_equal(
    object =
      dplyr::mutate(output_factor, geo_id_micro = as.character(geo_id_micro)),
    expected =
      downscale_with(sex_as_text, geo_id_as_text, health_outcome_as_text)
  )

  testthat::expect_equal(
    object = levels(output_factor$geo_id_micro),
    expected = c("a", "b")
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
testthat::test_that("results the same |downscale_bhd|real_data|", {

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
    regexp = "population_macro must have the same length as age_group_pop_macro."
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
        health_outcome_bhd_macro = c("deaths", "deaths"), # neither 1 nor 3 values
        age_group_micro = c(0, 15, 65),
        population_micro = c(2000, 6000, 3000)),
    regexp = "health_outcome_bhd_macro must have length 1 or the length of age_group_bhd_macro."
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
        sex_micro = "other", # not in sex_pop_macro
        population_micro = 100),
    regexp = "sex_micro must only contain categories of sex_pop_macro"
  )
})

testthat::test_that("error if sex is not entered in all data sets|downscale_bhd", {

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
        population_micro = 100), # sex_micro missing
    regexp = "sex_pop_macro, sex_bhd_macro and sex_micro must be either all entered or none"
  )
})

testthat::test_that("error if info columns do not match|downscale_bhd", {

  testthat::expect_error(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = 0,
        population_macro = 1000,
        info_pop_macro = data.frame(year = 2020),
        age_group_bhd_macro = 0,
        bhd_macro = 10,
        info_bhd_macro = data.frame(year = 2020),
        age_group_micro = 0,
        population_micro = 100,
        info_micro = data.frame(region = "a")), # region instead of year
    regexp = "info_pop_macro, info_bhd_macro and info_micro must have the same columns."
  )
})

testthat::test_that("error if info values of micro not in macro|downscale_bhd", {

  testthat::expect_error(
    object =
      healthiar::downscale_bhd(
        age_group_pop_macro = 0,
        population_macro = 1000,
        info_pop_macro = data.frame(year = 2020),
        age_group_bhd_macro = 0,
        bhd_macro = 10,
        info_bhd_macro = data.frame(year = 2020),
        age_group_micro = 0,
        population_micro = 100,
        info_micro = data.frame(year = 2021)), # 2021 not in macro
    regexp = "The values of info_micro must also be in info_pop_macro and info_bhd_macro"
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
    regexp = "population_macro and population_micro must start at the same age (in all sexes and micro units).",
    fixed = TRUE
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
    regexp = "bhd_macro must start at the same age in all sexes.",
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
    regexp = "bhd_macro must not start at a younger age than the population."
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
    regexp = "The youngest age of bhd_macro must be the start of an age group of the population."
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
    regexp = "The population younger than bhd_macro was not used."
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
