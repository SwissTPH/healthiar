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
