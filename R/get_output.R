#' Obtain and store output

# DESCRIPTION ##################################################################
#' @description
#' This function distributes and store outputs by level of detail by aggregating or filtering impacts.

# ARGUMENTS ####################################################################
#' @param input_args \code{List} containingall arguments and values entered in attribute().
#' @param input_table \code{Tibble} containing the input_table data compiled and packed in a data frame.
#' @param intermediate_calculations \code{Tibble} containing intermediate calculations (e.g. from life table pathway).
#' @param results_raw \code{Tibble} containing all the calculation of health impacts.

# VALUE ########################################################################
#' @returns
#' TBD. E.g. This function returns a \code{data.frame} with one row for each value of the
#' concentration-response function (i.e. central, lower and upper bound confidence interval.
#' Moreover, the data frame includes columns such as:
#' \itemize{
#'  \item Attributable fraction
#'  \item Health impact
#'  \item Outcome metric
#'  \item And many more.
#' }

#' @author Alberto Castro & Axel Luyten

#' @keywords internal


get_output <-
  function(input_args = NULL,
           input_table = NULL,
           intermediate_calculations = NULL,
           results_raw) {

    # Store set of columns ###################################
    # Variables to be used below

    # Store column names of results_raw
    # because it is to be used often below
    colnames_results_raw <- names(results_raw)

    # Columns added by add_info(), i.e. "info" if the user entered a vector and
    # info_<name of the column entered by the user> if the user entered a
    # data frame.
    # They are id columns like sex or age_group: they can define subgroups and
    # they are summed over by default (see the exclusions below)
    info_cols <- grep("^info", colnames_results_raw, value = TRUE)

    # Dimensions whose impacts must never be added together,
    # e.g. different exposure-outcome pairs.
    # The user enters the column names of info without prefix, while
    # add_info() adds it, so they are resolved here.
    # NULL$value is NULL, so this also works when get_output() is called
    # without input_args (e.g. from multiexpose()).
    # compare() passes the input_args of both scenarios instead. Without
    # taking main_results_by from them, the comparison summed up the
    # dimensions kept apart in the scenarios (e.g. exposure-outcome pairs).
    # main_results_by is identical in both scenarios (checked in compare())
    if (!is.null(input_args$input_args_scen_1)) {
      input_args_value <- input_args$input_args_scen_1$value
    } else {
      input_args_value <- input_args$value
    }

    main_results_by <- input_args_value$main_results_by
    info_names <- names(input_args_value$info)

    if (!is.null(main_results_by) && !is.null(info_names)) {
      main_results_by <-
        purrr::map_chr(
          main_results_by,
          ~ if (.x %in% info_names) {paste0("info_", .x)} else {.x})
    }

    # Columns with the uncertainty (central, lower and upper)
    ci_cols <- c("erf_ci","exp_ci", "bhd_ci", "cutoff_ci", "dw_ci", "duration_ci")

    # ID columns
    # sim_id is only available in the simulations of summarize_uncertainty().
    # As an id column, the impacts of different simulations are never summed up
    id_cols <- c("geo_id_macro", "geo_id_micro",
                 "exp_name",
                 ci_cols,
                 "year", "exp_category", "sex", "age_group",
                 info_cols,
                 "sim_id")

    # Store those id_columns that are present in results_raw
    id_cols_available <-
      intersect(id_cols, colnames_results_raw)

    # Identify the ci columns that are present in the assessment
    # (they have to be filtered below to keep only the central estimates).
    # intersect() and not grep("_ci") because the info columns can also
    # contain "_ci" (e.g. info_city_name), and then health_main only kept
    # the rows whose info value contains "central", i.e. usually none
    ci_cols_available <- intersect(ci_cols, id_cols_available)

    ci_cols_available_except_erf <- setdiff(ci_cols_available, "erf_ci")


    # Keep the larger geo_id available
    # Since intersect() keep the order, taking the first element [1] ensures
    # that it is geo_id_macro if available and otherwise geo_id_micro
    geo_id_available <-
      intersect(c("geo_id_macro", "geo_id_micro"),
                      id_cols_available)

    # NA if the user did not enter any geo_id (one single geographic unit)
    larger_geo_id_available <- geo_id_available[1]


    ## Columns to be summed
    impact_cols <-
      grep("impact", colnames_results_raw, value = TRUE)

    nest_cols <-
      grep("_by_", colnames_results_raw, value = TRUE)

    cols_to_be_summed <-
      setdiff(
        # Columns including these strings
        grep("impact|absolute_risk_as_percent|population", colnames_results_raw, value = TRUE),
        # but not including these
        c(grep("_by_|_rounded|_per_100k_inhab", colnames_results_raw, value = TRUE)))

    # Only columns to be summed that include the string "impact"
    # This is used for per_100k_inhab
    # Use grep() because there are many possible column names, no only impact
    # e.g. "monetized_impact"
    impact_cols_to_be_summed <-
      grep("impact", cols_to_be_summed, value = TRUE)

    # Pre-identify columns to be collapsed
    # First remove columns that are not to be collapsed
    cols_without_results_and_nest  <- setdiff(
      colnames_results_raw,
      # Columns to be excluded of the collapse
      # because they are results
      c(cols_to_be_summed, impact_cols, nest_cols))

    # Among those columns that could be collapsed,
    # identify the columns with multiple values.
    # This is a subset of columns to be scaned if they have multipble values
    # when grouping by the sum variables
    cols_with_multiple_values <- results_raw |>
      dplyr::select(dplyr::all_of(cols_without_results_and_nest)) |>
      # No groups, i.e. for the whole data set
      #find_cols_with_multiple_values(df = _, group = NULL)
      find_multi_value_col_names(
        df = _,
        group_col_names = NULL)

    ## Define variable for results_by_ and
    # the columns that have to be excluded in the group columns
    results_by_vars_and_excluded_cols <- list(
      exp_name = c("year", "exp_category", "sex", "age_group"),
      year = c("exp_name", "exp_category", "age_group", "sex"),
      exp_category = c("exp_name", "year", "age_group", "sex"),
      sex = c("exp_name", "year", "exp_category", "age_group"),
      age_group = c("exp_name", "year", "exp_category", "sex"),
      geo_id_micro = c("exp_name", "year", "exp_category", "sex", "age_group", "geo_id_macro"),
      geo_id_macro = c("exp_name", "year", "exp_category", "sex", "age_group", "geo_id_micro")) |>
      # Info columns are summed over by default, exactly like sex and age_group.
      # Adding them to every exclusion vector here (instead of by hand above)
      # means that a new info column can never be forgotten.
      # main_results_by removes them again further below
      purrr::map(~ c(.x, info_cols))

    results_by_vars <- names(results_by_vars_and_excluded_cols)

    # Identify the vars to be used for results_by
    results_by_vars_to_be_used <-
      # Only take the vars that present in results_raw
      # This avoid the steps below for not relevant vars (because not available)
      intersect(results_by_vars, colnames_results_raw) |>
      # Only take vars that have more than one unique value
      # Summing impacts across one category does not bring anything and
      # and makes the code slower
      intersect(cols_with_multiple_values) |>
      # Add the geo_ids entered by the user, also if they have one single value,
      # so that the results by geographic unit are always available if entered
      union(geo_id_available)
    
    # Name of the results in the detailed output
    # e.g. results_by_geo_id_micro
    results_by_names <-
      paste0("results_by_", results_by_vars_to_be_used)

    # Build list with the result_by_vars and the correponding grouping_cols.
    # The columns listed in main_results_by are removed from the exclusions, so they
    # stay in the grouping key of every results_by table and their impacts are
    # never added up. If main_results_by is NULL, setdiff() returns the exclusions
    # unchanged, i.e. the results are identical to those without the argument
    grouping_cols_for_results_by <-
      results_by_vars_and_excluded_cols[results_by_vars_to_be_used] |>
      purrr::map(
        ~ setdiff(id_cols_available,
                        setdiff(.x, main_results_by))
      )

    # The _ci columns will never be collapsed
    # This step avoid unneded data processing below
    cols_eligible_for_collapse <-
      setdiff(cols_with_multiple_values,
                    ci_cols_available)

    # The rounded and the relative impacts are re-calculated after summing,
    # so they are removed before aggregating
    results_raw_to_aggregate <- results_raw |>
      dplyr::select(-dplyr::matches("_rounded|_per_100k_inhab"))


    # Get main results from detailed results ###################################
    # Put all health detailed tables together in a list
    health_detailed  <-
      list(input_args = input_args,
                 input_table = input_table,
                 intermediate_calculations = intermediate_calculations,
                 results_raw = results_raw) |>
      # Remove list elemnts that are NULL
      # e.g. usually the case of intermediate_calculations
      purrr::compact()

    output <-
      list(health_main = results_raw,
                 health_detailed = health_detailed)


    # Create function to aggregate impacts
    # To be used multiple times below

    sum_round_and_relative_impact <- function(group_col_names){

      # Collapse the columns with multiple values within a group and
      # sum the impacts, obtaining one row per group.
      # The rounded and relative impacts are not aggregated
      # because they are re-calculated below (after summing)
      # The population is not summed here but below,
      # because it must not be summed across exposure categories
      impact_agg <-
        collapse_df_by_group(
          df = results_raw_to_aggregate,
          group_col_names = group_col_names,
          sum_col_names = setdiff(cols_to_be_summed, "population"),
          # This last argument could be obtained within the function,
          # but it is entered because it is the same for all results_by vars
          # and in this way the process is not repeated (faster)
          multi_value_col_names = cols_eligible_for_collapse) |>
        # Calculate rounded impacts
        dplyr::mutate(
          dplyr::across(
            .cols = dplyr::all_of(impact_cols_to_be_summed),
            .fns = ~ round(.x),
            .names = "{.col}_rounded"
          )
        )


      # If population is available, recompute with population and normalized metrics
      if ("population" %in% colnames_results_raw) {

        # Sum the population of the group.
        # The exposure categories are parts of the same population, so its
        # value is repeated in all of them (e.g. in the absolute risk pathway,
        # where the rows of the exposure categories are kept).
        # The same applies to the exposures of multiexpose() (exp_name),
        # e.g. pm2.5 and no2, which refer to the same people.
        # Therefore, the population is taken only once per row without
        # exposure category and exposure name before summing it.
        # In results_by_exp_category and results_by_exp_name, each exposure
        # category and exposure shows the population of the whole group,
        # which is the population that its impacts refer to
        population_shared_by <- c("exp_category", "exp_name")

        grouping_cols_for_population <-
          setdiff(group_col_names, population_shared_by)

        population_agg <- results_raw_to_aggregate |>
          dplyr::distinct(
            dplyr::across(
              dplyr::all_of(c(setdiff(id_cols_available, population_shared_by),
                              "population")))) |>
          dplyr::summarise(
            .by = dplyr::all_of(grouping_cols_for_population),
            population = sum(population, na.rm = TRUE))

        impact_agg <- impact_agg |>
          dplyr::select(-population) |>
          dplyr::left_join(population_agg,
                           by = grouping_cols_for_population)

        # Relative impact dividing by population in the subgroup (100k)
        # i.e. x impacts in the subgroup / population in the subgroup

        impact_agg <- impact_agg |>
          dplyr::mutate(
            dplyr::across(
              .cols = dplyr::all_of(impact_cols_to_be_summed),
              # If the population of the group is not available, the relative
              # impact cannot be calculated. This is the case for the
              # projection years of the life table, where the population is
              # only kept in the year of analysis to avoid summing it up
              # across years (see get_impact_with_lifetable())
              .fns = list(
                per_100k_inhab = ~ dplyr::if_else(population > 0,
                                                  (.x / population) * 1e5,
                                                  NA_real_)),
              .names = "{.col}_{.fn}"))

      }


      return(impact_agg)

    }



    # There are no results_by tables if no geo_id was entered
    # and no other dimension has multiple values
    if (length(results_by_vars_to_be_used) > 0) {
      output$health_detailed[results_by_names] <-
        purrr::map(.x = grouping_cols_for_results_by,
                   .f = sum_round_and_relative_impact)
    }


    # Results with all uncertainty combinations ###########
    # Summed across all dimensions except the larger geo_id and the dimensions
    # entered in main_results_by, i.e. the main results before keeping
    # only the central estimates (see below).
    # If a geo_id was entered, they are the results by the larger geo_id,
    # which are already available.
    # If no geo_id was entered (one single geographic unit),
    # they are summed with the same grouping as the results by geo_id_micro
    if (!is.na(larger_geo_id_available)) {
      results_all_ci <-
        output$health_detailed[[paste0("results_by_", larger_geo_id_available)]]
    } else {
      results_all_ci <-
        sum_round_and_relative_impact(
          group_col_names =
            setdiff(id_cols_available,
                    setdiff(results_by_vars_and_excluded_cols[["geo_id_micro"]],
                            main_results_by)))
    }

    output$health_detailed[["results_all_ci"]] <- results_all_ci


    # Keep only the ci central in main output ###########

    # Store the last output in health main before starting the loop
    output[["health_main"]] <-
      results_all_ci |>
      # Keep only central estimates
      # grepl instead of %in% because it needs
      # to be flexible to also accept the central_*id_ass* in the
      # summarize_uncertainty
      dplyr::filter(
        dplyr::if_all(.cols = dplyr::all_of(ci_cols_available_except_erf),
                      .fns = ~ grepl("central", .x)))


    # Order columns ############################################################
    # putting first (on the left) those that determine different results across rows

    # Choose columns to be put first
    first_cols <- c(id_cols, impact_cols,
                    "population") # population close to impact_per_100_inhab

    # Create the functions
    put_first_cols <-
      function(x, cols){
        # Each column followed by its _collapsed column (if any),
        # so that both stay next to each other (see collapse_df_by_group())
        cols_with_collapsed <-
          purrr::map(cols, ~ c(.x, paste0(.x, "_collapsed"))) |>
          unlist()

        dplyr::select(x,
                      dplyr::any_of(cols_with_collapsed),
                      dplyr::everything())
      }

    put_first_cols_recursive <-
      function(x, cols){

        # If x is a data.frame
        if(is.data.frame(x)){
          put_first_cols(x, cols)

        # If x is list and all list elements are data frames (and not lists)
        }else if (is.list(x) & all(purrr::map_lgl(x, is.data.frame))){
          purrr::map(
            .x = x,
            .f = ~ put_first_cols(.x, cols))

        }else{x}

      }

    # Use the functions above to put first the columns
    output <-
      purrr::map(
        .x = output,
        .f = ~ put_first_cols_recursive(x = .x,
                                        cols = first_cols))


    return(output)
  }
