downscale_bhd <- function(macro_pop_sex, macro_pop_age_group, macro_pop_value,
                      macro_bhd_sex, macro_bhd_age_group, macro_bhd_value,
                      micro_pop_sex, micro_pop_age_group, micro_pop_value){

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
    sex = macro_pop_sex,
    age_group = macro_pop_age_group,
    macro_pop = macro_pop_value
  )

  macro_input_bhd <- tibble::tibble(
    sex = macro_bhd_sex,
    age_group = macro_bhd_age_group,
    macro_bhd = macro_bhd_value
  )


  macro_input  <- condense_and_join(macro_input_pop, macro_input_bhd)


  # Now micro level
  micro_input <- tibble::tibble(
    sex = micro_pop_sex,
    age_group = micro_pop_age_group,
    micro_pop = micro_pop_value)

  # Join micro_input and macro_input

  downscaled_bhd <-
    condense_and_join(micro_input, macro_input) |>
    # And get ratio and downscaled bhd
    dplyr::mutate(
      pop_ratio = micro_pop / macro_pop,
      micro_bhd_downscaled = macro_bhd * pop_ratio) |>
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
