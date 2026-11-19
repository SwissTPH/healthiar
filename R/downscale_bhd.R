downscale_bhd <- function(age_group_pop_macro, sex_pop_macro, population_macro,
                          age_group_bhd_macro, sex_bhd_macro, bhd_macro,
                          age_group_micro, sex_micro, population_micro){

  # Create function to condense
  # i.e. sum population (and bhd if applicable) in a data set (longer_df)
  # across age groups of a second data set (shorter_df)
  # and then join dfs
  condense_and_join <- function(df_1, df_2){

    # Only if df_1 and df_2 have different lengths
    if(!nrow(df_1) == nrow(df_2)){

      # First identify which df is longer
      if(nrow(df_1) > nrow(df_2)){
        longer_df <- df_1
        shorter_df <- df_2

      } else if (nrow(df_1) < nrow(df_2)) {

        longer_df <- df_2
        shorter_df <- df_1

      }
      # Ensure that the df are sorted in the same way
      longer_df <- longer_df |>
        dplyr::arrange(sex, age_group)
      shorter_df <- shorter_df |>
        dplyr::arrange(sex, age_group)

      longer_df_condensed <- longer_df |>
        # Add age group to aggregate
        dplyr::mutate(
          aggregated_age_group =
            shorter_df$age_group[findInterval(age_group,
                                              unique(shorter_df$age_group))]) |>
        dplyr::select(-age_group) |>
        # Sum across age groups
        # If macro_input is longer (to be condensated)
        dplyr::summarize(
          .by = c(sex, aggregated_age_group),
          dplyr::across(dplyr::everything(),  \(x) sum(x, na.rm = TRUE))) |>
        # Keep back the standard name of column age_group
        dplyr::rename(age_group = "aggregated_age_group")

    } else {
      # If df_1 and df_2 have the same length
      # then assign values randomly
      # e.g. let's assume that df_1 is longer and already condensed
      longer_df_condensed <- df_1
      shorter_df <- df_2
    }

    # Join data
    joined_df <-
      dplyr::left_join(
        longer_df_condensed,
        shorter_df,
        by = c("sex", "age_group"))

    return(joined_df)
  }

  # Compile input data in two different tables

  macro_input_pop <- tibble::tibble(
    sex = sex_pop_macro,
    age_group = age_group_pop_macro,
    population_macro = population_macro
  )

  macro_input_bhd <- tibble::tibble(
    sex = sex_bhd_macro,
    age_group = age_group_bhd_macro,
    bhd_macro = bhd_macro
  )


  macro_input  <- condense_and_join(macro_input_pop, macro_input_bhd)


  # Now micro level
  micro_input <- tibble::tibble(
    sex = sex_micro,
    age_group = age_group_micro,
    population_micro = population_micro)

  # Join micro_input and macro_input

  downscaled_bhd <-
    condense_and_join(micro_input, macro_input) |>
    # And get ratio and downscaled bhd
    dplyr::mutate(
      pop_ratio = population_micro / population_macro,
      bhd_micro = bhd_macro * pop_ratio) |>
    # Add age_group_last and age_group_range
    # Group by sex to ensure that the last age group age is NA
    # .drop = FALSE ensures that NA is used as groping element in case of no sex provided
    dplyr::group_by(sex, .drop = FALSE) %>%
    dplyr::mutate(
      age_group_first = as.integer(age_group),
      age_group_last = as.integer(dplyr::lead(age_group, n = 1, default = NA)-1),
      age_group_range = ifelse(
        # If age_group_last is NA --> age+
        is.na(age_group_last), paste0(age_group_first, "+"),
        # Otherwise, age_1-age_2
        paste0(age_group_first, "-", age_group_last))
    ) |>
    # The grouping was only needed for lead() above,
    # so the output is returned ungrouped
    dplyr::ungroup()


  return(downscaled_bhd)


}
