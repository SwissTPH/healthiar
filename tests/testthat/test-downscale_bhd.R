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
