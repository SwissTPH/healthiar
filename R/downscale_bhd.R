#' Downscale baseline health data from a macro to a micro level

# DESCRIPTION ##################################################################
#' @description
#' This function estimates the baseline health data (e.g. deaths) of a small
#' geographic unit (micro level, e.g. a municipality) based on the baseline
#' health data and the population of a larger geographic unit (macro level,
#' e.g. region or country) and the population of the micro unit.

# ARGUMENTS ####################################################################
#' @param age_group_pop_macro,age_group_bhd_macro,age_group_micro
#' \code{Numeric vector} referring to the first years of the age groups of
#' \code{population_macro}, \code{bhd_macro} and \code{population_micro},
#' respectively. E.g. c(0, 20, 40, 60) means [0, 20), [20, 40), [40, 60), [60, ).
#' @param sex_pop_macro,sex_bhd_macro,sex_micro
#' \code{Character vector} referring to the sex of
#' \code{population_macro}, \code{bhd_macro} and \code{population_micro},
#' respectively. E.g. c("female", "female", "male", "male").
#' @param population_macro \code{Numeric vector} referring to the population
#' at macro level by age group and sex.
#' @param bhd_macro \code{Numeric vector} referring to the baseline health data
#' (e.g. deaths) at macro level by age group and sex.
#' @param population_micro \code{Numeric vector} referring to the population
#' of the micro unit by age group and sex.

# DETAILS ######################################################################
#' @details
#'
#' \strong{Methodology}
#'
#' The baseline health data of the micro unit are obtained by applying the
#' age- and sex-specific rates of the macro level to the population of the
#' micro unit, i.e. for each age group and sex:
#'
#' \deqn{bhd_{micro} = bhd_{macro} \times \frac{population_{micro}}{population_{macro}}}
#'
#' This approach is used when baseline health data are not available at the
#' level of the assessment, e.g. to apply city-level age-specific mortality
#' rates to the population of grid cells \insertCite{Iungman2023_tl}{healthiar}.
#'
#' \strong{Assumption}
#'
#' The approach assumes that the age- and sex-specific rates are the same
#' in the micro unit as in the macro unit. Differences between the micro
#' and the macro unit only come from the age and sex structure of their
#' population. Local differences in the rates (e.g. due to socio-economic
#' factors) are not reflected. This can lead to an over- or underestimation
#' of the baseline health data (and consequently of the attributable health
#' impacts) in the micro unit.

# VALUE ########################################################################
#' @returns This function returns a \code{tibble} containing the columns:
#' \itemize{
#'  \item \code{bhd_micro} (\code{numeric}) containing the downscaled
#'  baseline health data of the micro unit by age group and sex
#'  \item \code{pop_ratio} (\code{numeric}) containing the ratio
#'  \code{population_micro / population_macro}
#'  \item and more columns containing input data or results, e.g.
#'  \code{age_group_range}
#' }

# EXAMPLES #####################################################################
#' @examples
#' # Goal: Downscale deaths from a region to a municipality
#' results <- downscale_bhd(
#'   age_group_pop_macro = c(0, 65, 0, 65),
#'   sex_pop_macro = c("female", "female", "male", "male"),
#'   population_macro = c(400000, 150000, 400000, 100000),
#'   age_group_bhd_macro = c(0, 65, 0, 65),
#'   sex_bhd_macro = c("female", "female", "male", "male"),
#'   bhd_macro = c(1000, 6000, 2000, 5000),
#'   age_group_micro = c(0, 65, 0, 65),
#'   sex_micro = c("female", "female", "male", "male"),
#'   population_micro = c(4000, 1500, 4000, 1000)
#' )
#' results$bhd_micro
#'
#'
#' @seealso
#' \itemize{
#'   \item Downstream: \code{\link{attribute_health}}
#' }
#'
#'
#' @references
#'
#' \insertAllCited{}
#'
#' @author Gianni Ardielli

#' @export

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
    dplyr::group_by(sex, .drop = FALSE) |>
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
