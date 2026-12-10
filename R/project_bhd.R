#' Project baseline health data to future years

# DESCRIPTION ##################################################################
#' @description
#' This function projects baseline health data, e.g. mortality or incidence,
#' from observed years to later years by fitting a trend, e.g. to bridge the gap 
#' between the last year with available data and the year of the assessment.

# ARGUMENTS ####################################################################
#' @param bhd_observed \code{Numeric vector} referring to the observed baseline
#' health data as number of cases (e.g. deaths) by year (and age group, sex and
#' health outcome).
#' To be entered together with \code{population_observed}, as an alternative to
#' \code{bhd_rate_observed} and \code{bhd_rate_metric_observed}.
#' @param population_observed \code{Numeric vector} referring to the population
#' of the observed years (one value per element of \code{bhd_observed}).
#' @param bhd_rate_observed \code{Numeric vector} referring to the observed
#' baseline health data expressed as rates by year (and age group, sex and
#' health outcome).
#' To be entered together with \code{bhd_rate_metric_observed}, as an
#' alternative to \code{bhd_observed} and \code{population_observed}.
#' @param bhd_rate_metric_observed \code{String} or \code{string vector}
#' specifying the metric of \code{bhd_rate_observed}, e.g.
#' "cases_per_100k_inhab".
#' @param year_observed \code{Numeric vector} referring to the year of each
#' observation.
#' @param age_group_observed,sex_observed,health_outcome_observed \code{String vector}
#' (optional) specifying the age group, sex and health outcome of each
#' observation, respectively. A separate trend is fitted for each combination
#' of them. Default: "unspecified", i.e. no stratification.
#' @param year_projected \code{Numeric vector} specifying the years to be
#' projected. If \code{population_projected} is entered, the year of each of
#' its values (i.e. the years are repeated, e.g. for each age group).
#' @param population_projected \code{Numeric vector} (optional) referring to
#' the population of the projected years (e.g. from official projections), to
#' convert the projected rates to cases. The same population is used for all
#' health outcomes. Only together with \code{bhd_observed} and
#' \code{population_observed}.
#' @param age_group_projected,sex_projected \code{String vector} (optional)
#' specifying the age group and sex of each value of
#' \code{population_projected}, respectively. They must contain all age groups
#' and sexes of the observed data. Only together with
#' \code{population_projected}. Default: "unspecified", i.e. no stratification.
#' @param years_excluded \code{Numeric vector} (optional) specifying observed
#' years that are not used to fit the trend, e.g. years affected by the
#' COVID-19 pandemic.
#' @param trend_model \code{String} (optional) specifying the model of the time
#' trend. Options: "linear" (default; same absolute change per year),
#' "log_linear" (same relative change per year; only for rates above 0),
#' "quasi_poisson" (same relative change per year, fitted on the cases; for
#' few cases and zeros; only with \code{bhd_observed} and
#' \code{population_observed}).
#' @param is_anchored \code{Boolean} (optional) (TRUE vs. FALSE) specifying
#' whether the projection is anchored to the last observed year (TRUE, default)
#' or follows the fitted trend (FALSE).

# DETAILS ######################################################################
#' @details
#' \strong{Function arguments}
#'
#' Arguments ending in \code{_observed} refer to the observed data, arguments
#' ending in \code{_projected} to the projected years.
#'
#' \strong{Methodology}
#'
#' For each combination of age group, sex and health outcome, a time trend is
#' fitted to the rates of the observed years and continued into the projected
#' years, either on the rates or, assuming a Poisson distribution, on the cases
#' \insertCite{Dyba2000_sm}{healthiar}.
#'
#' \strong{Assumption}
#'
#' The trend of the observed years continues in the projected years. The
#' further the projected years lie from the observed years, the more uncertain
#' the projection is \insertCite{Moller2003_sm}{healthiar}.
#'
#' Detailed information about the methodology (including equations)
#' is available in the package vignette.
#' More specifically, see chapter:
#' \itemize{
#'  \item \href{https://swisstph.github.io/healthiar/articles/intro_to_healthiar.html#projection-of-baseline-health-data}{Projection of baseline health data}}

# VALUE ########################################################################
#' @returns
#' This function returns a \code{list} containing:
#'
#' 1) \code{bhd_main} (\code{tibble}) containing the observed and the projected
#' rates (column \code{type}) by health_outcome, sex, age group and year, with the
#' columns \code{bhd_rate}, \code{bhd_rate_lower}, \code{bhd_rate_upper}
#' (95\% confidence interval of the projected rates), \code{bhd_rate_metric}
#' and \code{is_year_included_in_model}. If \code{bhd_observed} and
#' \code{population_observed} are entered, also with the columns
#' \code{population}, \code{bhd}, \code{bhd_lower} and \code{bhd_upper}
#' (cases; in the projected years only if \code{population_projected} is
#' entered).
#'
#' 2) \code{bhd_detailed} (\code{tibble}) containing the fitted models and the
#' interim results of the projection.

# EXAMPLES #####################################################################
#' @examples
#' # Goal: Project deaths from 2015-2022 to the years 2023-2025
#' results <- project_bhd(
#'   bhd_observed = c(820, 815, 830, 825, 840, 760, 870, 860),
#'   population_observed = c(100000, 100500, 101000, 101500, 102000, 102500, 103000, 103500),
#'   year_observed = 2015:2022,
#'   year_projected = 2023:2025,
#'   years_excluded = 2020, # e.g. year affected by the COVID-19 pandemic
#'   # Population of the projected years, to obtain the cases
#'   population_projected = c(104000, 104500, 105000)
#' )
#' results$bhd_main
#'
#'
#' # Goal: Project mortality rates (per 100 000) from 2015-2022 to 2023-2025
#' # assuming the same relative change per year
#' results_rate <- project_bhd(
#'   bhd_rate_observed = c(820, 811, 822, 813, 824, 741, 845, 831),
#'   bhd_rate_metric_observed = "cases_per_100k_inhab",
#'   year_observed = 2015:2022,
#'   year_projected = 2023:2025,
#'   years_excluded = 2020, # e.g. year affected by the COVID-19 pandemic
#'   trend_model = "log_linear"
#' )
#' results_rate$bhd_main
#'
#'
#' @seealso
#' \itemize{
#'   \item Downstream: \code{\link{attribute_health}},
#'     \code{\link{attribute_lifetable}}
#' }
#'
#'
#' @references
#'
#' \insertAllCited{}
#'
#' @author Adrian Aebi & Alberto Castro

#' @export

project_bhd <-
  function(
    # OBSERVED DATA:
    # bhd_observed + population_observed OR bhd_rate_observed + bhd_rate_metric_observed
    bhd_observed = NULL, population_observed = NULL,
    bhd_rate_observed = NULL, bhd_rate_metric_observed = NULL,
    year_observed,
    # Stratification (optional)
    age_group_observed = "unspecified", sex_observed = "unspecified",
    health_outcome_observed = "unspecified",
    # PROJECTED DATA
    year_projected,
    # Population (optional): to obtain the cases
    population_projected = NULL,
    age_group_projected = "unspecified", sex_projected = "unspecified",
    # TREND MODEL (OPTIONAL)
    years_excluded = NULL,
    trend_model = "linear",
    is_anchored = TRUE){

    # VALIDATION OF ARGUMENTS ####

    # error_if_missing
    # year_observed and year_projected have no default
    is_year_missing <- missing(year_observed) || missing(year_projected)

    if (is_year_missing) {
      stop(
        "year_observed and year_projected must be entered.",
        call. = FALSE)
    }

    input_args_value <-
      get_input_args(environment = environment(),
                     call = match.call())$value

    available_vars <-
      names(purrr::discard(input_args_value, ~ is.null(.x)))

    # The checks below use validate_args(), which skips the arguments that
    # were not entered (NULL).
    # all(..., na.rm = TRUE), i.e. NA values pass the checks

    ## error_if_not_numeric
    # Before the checks below, because they cannot handle text
    validate_args(
      args = input_args_value,
      arg_names = c("bhd_observed", "bhd_rate_observed", "population_observed",
                    "population_projected",
                    "year_observed", "year_projected", "years_excluded"),
      is_valid = is.numeric,
      message = "{arg} must contain numeric value(s).")

    ## error_if_na
    # year_observed and year_projected identify the observations and the
    # projected years, so they cannot be missing. population_projected is
    # needed for the cases of each projected year
    validate_args(
      args = input_args_value,
      arg_names = c("year_observed", "year_projected", "population_projected"),
      is_valid = function(x){!anyNA(x)},
      message = "The following arguments must not contain NA: {arg}.",
      report = "all")

    ## error_if_not_whole_number
    validate_args(
      args = input_args_value,
      arg_names = c("year_observed", "year_projected", "years_excluded"),
      is_valid = function(x){all(x == floor(x), na.rm = TRUE)},
      message = "{arg} must contain whole numeric value(s).")

    ## error_if_lower_than_0
    # The cases can be zero, the population cannot (see below)
    validate_args(
      args = input_args_value,
      arg_names = c("bhd_observed", "bhd_rate_observed"),
      is_valid = function(x){all(x >= 0, na.rm = TRUE)},
      message = "The value(s) of {arg} must be 0 or higher.")

    ## error_if_not_higher_than_0
    # The population is the denominator of the rate and enters log() as offset
    validate_args(
      args = input_args_value,
      arg_names = c("population_observed", "population_projected"),
      is_valid = function(x){all(x > 0, na.rm = TRUE)},
      message = "The value(s) of {arg} must be higher than 0.")

    # trend_model has to be one of the implemented options
    model_options <- c("linear", "log_linear", "quasi_poisson")

    is_valid_trend_model <-
      length(trend_model) == 1 && trend_model %in% model_options

    if (!is_valid_trend_model) {
      stop(
        paste0(
          "trend_model must be one of: ",
          paste0(model_options, collapse = ", "), "."),
        call. = FALSE)
    }

    ## error_if_not_true_or_false
    validate_args(
      args = input_args_value,
      arg_names = c("is_anchored"),
      is_valid = function(x){is.logical(x) && length(x) == 1 && !is.na(x)},
      message = "{arg} must be TRUE or FALSE.")

    # Either cases or rates. Not both. Not none.
    has_cases <- all(c("bhd_observed", "population_observed") %in% available_vars)
    has_rates <- all(c("bhd_rate_observed", "bhd_rate_metric_observed") %in% available_vars)

    # Optional: to obtain the projected cases
    has_population_projected <- "population_projected" %in% available_vars

    # Already one argument of each pair is too much, because it would
    # otherwise be ignored
    # (e.g. bhd_rate_metric_observed with bhd_observed and population_observed)
    is_any_case_arg <-
      any(c("bhd_observed", "population_observed") %in% available_vars)
    is_any_rate_arg <-
      any(c("bhd_rate_observed", "bhd_rate_metric_observed") %in% available_vars)

    if (is_any_case_arg && is_any_rate_arg) {
      stop(
        paste0(
          "Either bhd_observed and population_observed or bhd_rate_observed and ",
          "bhd_rate_metric_observed must be entered, not both."),
        call. = FALSE)
    }

    if (!has_cases && !has_rates) {
      stop(
        paste0(
          "Either bhd_observed and population_observed or bhd_rate_observed and ",
          "bhd_rate_metric_observed must be entered. Both arguments of a pair ",
          "are needed, not only one of them."),
        call. = FALSE)
    }

    ## error_if_population_projected_without_cases
    # The cases are obtained from the projected rates per 100 000 inhabitants,
    # whereas bhd_rate_observed can be entered in any metric
    if (has_population_projected && !has_cases) {
      stop(
        paste0(
          "population_projected can only be entered together with bhd_observed ",
          "and population_observed, not with bhd_rate_observed."),
        call. = FALSE)
    }

    ## error_if_projected_labels_without_population_projected
    # Otherwise they would be ignored.
    # missing() because age_group_projected and sex_projected have a default
    is_any_projected_label_arg <-
      !missing(age_group_projected) || !missing(sex_projected)

    if (!has_population_projected && is_any_projected_label_arg) {
      stop(
        paste0(
          "age_group_projected and sex_projected can only be entered together ",
          "with population_projected."),
        call. = FALSE)
    }

    ## error_if_projected_wrong_length
    # Only with population_projected: then year_projected contains the year of
    # each of its values. The same as for the observed data below:
    # age_group_projected and sex_projected can also have one single value
    if (has_population_projected) {

      projected_vars <-
        c("population_projected", "year_projected",
          "age_group_projected", "sex_projected")

      # Named vector, e.g. c(population_projected = 6, year_projected = 6, ...)
      lengths_projected <-
        purrr::map_int(input_args_value[projected_vars], length)

      is_valid_length_projected <-
        lengths_projected == length(population_projected) |
        (projected_vars %in% c("age_group_projected", "sex_projected") &
           lengths_projected == 1)

      if (!all(is_valid_length_projected)) {
        stop(
          paste0(
            "The vectors describing the projected data must have the ",
            "same length. Lengths entered: ",
            paste0(projected_vars, " = ", lengths_projected,
                   collapse = ", "),
            ". age_group_projected and sex_projected can also have ",
            "one single value."),
          call. = FALSE)
      }
    }

    # Compiled row-wise in one tibble below.
    # bhd_rate_metric_observed excluded: usually one value for all observations
    observation_vars <-
      intersect(
        c("year_observed", "age_group_observed", "sex_observed",
          "health_outcome_observed",
          "bhd_observed", "population_observed", "bhd_rate_observed"),
        available_vars)

    # The optional arguments can also have one single value, which then
    # applies to all observations (e.g. the default age_group_observed = "unspecified")
    observation_vars_optional <-
      c("age_group_observed", "sex_observed", "health_outcome_observed")

    # year_observed and bhd_observed and population_observed (or bhd_rate_observed)
    observation_vars_required <-
      setdiff(observation_vars, observation_vars_optional)

    # Named vector, e.g. c(year_observed = 8, bhd_observed = 8, age_group_observed = 1)
    lengths_observation <-
      purrr::map_int(input_args_value[observation_vars], length)

    # Number of observations. Only the required arguments define it, because
    # the optional ones can also have one single value
    # (e.g. age_group_observed = "unspecified")
    n_observation <-
      max(lengths_observation[observation_vars_required])

    is_valid_length <-
      lengths_observation == n_observation |
      (observation_vars %in% observation_vars_optional & lengths_observation == 1)

    if (!all(is_valid_length)) {
      stop(
        paste0(
          "The vectors describing the observed data must have the same ",
          "length. Lengths entered: ",
          paste0(
            observation_vars, " = ", lengths_observation,
            collapse = ", "),
          ". ",
          "The optional arguments (",
          paste0(observation_vars_optional, collapse = ", "),
          ") can also have one single value."),
        call. = FALSE)
    }

    # 0: not entered (cases entered instead)
    is_valid_length_metric <-
      length(bhd_rate_metric_observed) %in% c(0, 1, n_observation)

    if (!is_valid_length_metric) {
      stop(
        paste0(
          "bhd_rate_metric_observed must have a single value or the same length ",
          "as the other vectors describing the observed data (", n_observation, ")."),
        call. = FALSE)
    }

    ## error_if_year_projected_not_after_year_observed
    # Otherwise an observed year would also appear as projected, or the trend
    # would be projected backwards from the anchor year
    # year_observed and year_projected cannot contain NA (checked above)
    last_observed_year <- max(year_observed)
    year_projected_too_early <-
      unique(year_projected[year_projected <= last_observed_year])

    if (length(year_projected_too_early) > 0) {
      stop(
        paste0(
          "year_projected must be after the last observed year (",
          last_observed_year, "), but contains: ",
          toString(year_projected_too_early), "."),
        call. = FALSE)
    }

    ## warning_if_years_excluded_not_observed
    # A year that is not observed cannot be excluded from the fit, so it has
    # no effect. Most likely a typo (e.g. 2002 instead of 2020), which would
    # leave the intended year in the fit. Warning and not error, because e.g.
    # a fixed list of COVID-19 years can be reused for data that start later
    years_excluded_not_observed <-
      unique(years_excluded[!is.na(years_excluded) &
                              !years_excluded %in% year_observed])

    if (length(years_excluded_not_observed) > 0) {
      warning(
        paste0(
          "years_excluded contains years that are not observed: ",
          toString(years_excluded_not_observed), ". They are ignored."),
        call. = FALSE)
    }

    # Fitted on cases with a population offset
    if (trend_model == "quasi_poisson" && !has_cases) {
      stop(
        paste0(
          "trend_model = \"quasi_poisson\" can only be used together with ",
          "bhd_observed and population_observed, not with bhd_rate_observed."),
        call. = FALSE)
    }

    # COMPILE DATA ####

    bhd_projection <- tibble::tibble(year = unique(year_projected))

    # all observed data
    observed <- tibble::tibble(
      # Compile some of the input data in one tibble
      # tibble and not data frame to remove columns where the value is NULL
      # (age_group, sex and health_outcome are always present, "unspecified" if not entered)
      year = year_observed,
      age_group = age_group_observed,
      sex = sex_observed,
      health_outcome = health_outcome_observed,
      bhd = bhd_observed,
      population = population_observed,
      bhd_rate = bhd_rate_observed,
      bhd_rate_metric = bhd_rate_metric_observed) |>
    dplyr::mutate(
      # Rates per 100 000 inhabitants from the cases, if the cases were entered
      # (if ... else and not ifelse(), because it applies to all rows)
      bhd_rate =
        if (has_rates) bhd_rate else bhd / population * 1E5,
      bhd_rate_metric =
        if (has_rates) bhd_rate_metric else "cases_per_100k_inhab",
      type = "observed",
      is_year_included_in_model = !year %in% years_excluded)

    # training subset (excludes years_excluded, e.g. years affected by COVID-19)
    training_data <- observed |>
      dplyr::filter(is_year_included_in_model)

    # Define the grouping_variables
    # This variable will be used often below
    # Using intersect() to ignore variables that are not present
    grouping_variables <- intersect(
      c("health_outcome", "sex", "age_group"),
      colnames(observed)
      )

    if (has_population_projected) {

      # Projected data as entered, one row per value of population_projected
      projected <- tibble::tibble(
        age_group = age_group_projected,
        sex = sex_projected,
        year = year_projected,
        population = population_projected)

      # Combinations for which a projected population is needed: the age
      # groups and sexes of the observed data x the projected years.
      # The population does not depend on the health_outcome
      projected_needed <-
        observed |>
        dplyr::distinct(age_group, sex) |>
        dplyr::cross_join(tibble::tibble(year = unique(year_projected)))
    }

    # VALIDATION OF COMPILED DATA ####
    # Checks by group (health_outcome, sex and age_group)

    # Labels of the groups (e.g.
    # "health_outcome = unspecified, sex = unspecified, age_group = 0-64")
    # to name them in the messages below.
    # One label per row: the messages below join them with collapse = "; ",
    # some after adding information to each label (e.g. the years)
    label_groups <- function(df){
      paste0("health_outcome = ", df$health_outcome, ", sex = ", df$sex,
             ", age_group = ", df$age_group)
    }

    # Labels of the combinations of age group, sex and year of the projected
    # population (e.g. "age_group = 65+, sex = female, year = 2025")
    # to name them in the messages below. One label per row, as above
    label_projected <- function(df){
      paste0("age_group = ", df$age_group, ", sex = ", df$sex,
             ", year = ", df$year)
    }

    ## error_if_projected_duplicated
    # Otherwise the population of a projected year would be ambiguous
    if (has_population_projected) {

      projected_duplicated <-
        projected |>
        # Number of values of population_projected per age group, sex and year
        dplyr::count(age_group, sex, year, name = "n_values") |>
        dplyr::filter(n_values > 1)

      if (nrow(projected_duplicated) > 0) {
        stop(
          paste0(
            "population_projected must contain only one value for each age ",
            "group, sex and year. Duplicated for: ",
            paste0(label_projected(projected_duplicated), collapse = "; "), "."),
          call. = FALSE)
      }
    }

    ## error_if_projected_missing
    # Otherwise the cases of these projected years could not be obtained.
    # Additional age groups and sexes are not needed and are ignored
    if (has_population_projected) {

      projected_missing <-
        dplyr::anti_join(
          projected_needed, projected,
          by = c("age_group", "sex", "year"))

      if (nrow(projected_missing) > 0) {
        stop(
          paste0(
            "population_projected is missing for: ",
            paste0(label_projected(projected_missing), collapse = "; "), "."),
          call. = FALSE)
      }
    }

    ## error_if_several_metrics_in_one_group
    # One trend is fitted per group, which is only meaningful if all rates of
    # the group have the same metric (e.g. not per 1 000 and per 100 000 mixed)
    n_metrics_by_group <-
      observed |>
      dplyr::summarize(
        .by = dplyr::all_of(grouping_variables),
        n_metrics = dplyr::n_distinct(bhd_rate_metric))

    is_any_group_with_several_metrics <- any(n_metrics_by_group$n_metrics > 1)

    if (is_any_group_with_several_metrics) {
      stop(
        paste0("bhd_rate_metric_observed must be the same for all years of the same ",
               "health outcome, sex and age group."),
        call. = FALSE)
    }

    ## error_if_duplicated_year
    # A year entered twice (e.g. after joining two data sets) would be counted
    # twice in the fit and make the anchoring ambiguous
    duplicated_years <-
      observed |>
      dplyr::filter(
        .by = dplyr::all_of(c(grouping_variables, "year")),
        dplyr::n() > 1) |>
      dplyr::summarize(
        .by = dplyr::all_of(grouping_variables),
        years = toString(sort(unique(year))))

    if (nrow(duplicated_years) > 0) {
      stop(
        paste0("Each year must appear only once for each health outcome, sex and ",
               "age group. Duplicated years for: ",
               paste0(label_groups(duplicated_years), " (",
                      duplicated_years$years, ")", collapse = "; "),
               "."),
        call. = FALSE)
    }

    ## error_if_too_few_years
    # At least 2 years are needed for a trend and at least 3 to estimate its
    # uncertainty (confidence interval). Only the years used for the fit count
    # (not years_excluded, not NA)
    n_years_by_group <-
      observed |>
      dplyr::summarize(
        .by = dplyr::all_of(grouping_variables),
        n_years = sum(is_year_included_in_model & !is.na(bhd_rate)))

    groups_with_too_few_years <- n_years_by_group[n_years_by_group$n_years < 3, ]

    if (nrow(groups_with_too_few_years) > 0) {
      stop(
        paste0("At least 3 years with a value are needed to fit the trend ",
               "(excluding years_excluded and NA). Years available for: ",
               paste0(label_groups(groups_with_too_few_years), " (",
                      groups_with_too_few_years$n_years, ")", collapse = "; "),
               "."),
        call. = FALSE)
    }

    ## warning_if_last_year_without_value
    anchor_by_group <-
      training_data |>
      dplyr::summarize(
        .by = dplyr::all_of(grouping_variables),
        last_year = max(year),
        anchor_year = max(year[!is.na(bhd_rate)]))

    is_anchor_before_last_year <-
      anchor_by_group$anchor_year < anchor_by_group$last_year

    # Only relevant if the projection is anchored
    if (is_anchored && any(is_anchor_before_last_year)) {

      groups_anchored_earlier <- anchor_by_group[is_anchor_before_last_year, ]

      warning(
        paste0("The last observed year has no value for: ",
               paste0(label_groups(groups_anchored_earlier),
                      " (", groups_anchored_earlier$last_year,
                      ", anchored to ", groups_anchored_earlier$anchor_year, ")",
                      collapse = "; "), ". ",
               "The projection of these groups is anchored to the last year ",
               "with a value."),
        call. = FALSE)
    }

    ## error_if_rate_0_with_log_linear
    # log(0) is not defined, so "log_linear" cannot be fitted on rates of 0.
    # Only the years used for the fit are checked (not years_excluded, not NA)
    if (trend_model == "log_linear") {

      groups_with_rate_0 <-
        training_data |>
        dplyr::filter(bhd_rate == 0) |>
        dplyr::distinct(dplyr::across(dplyr::all_of(grouping_variables)))

      if (nrow(groups_with_rate_0) > 0) {
        stop(
          paste0("trend_model = \"log_linear\" requires rates above 0, ",
                 "but there are rates of 0 for: ",
                 paste0(label_groups(groups_with_rate_0), collapse = "; "), ". ",
                 "Consider trend_model = \"quasi_poisson\", which can handle zeros."),
          call. = FALSE)
      }
    }

    # FIT TRENDS ####

    # Fit of the trend model to the data of one group
    fit_trend <- function(training_data_of_group){
      if (trend_model == "linear") {
        stats::lm(bhd_rate ~ year, data = training_data_of_group)
      } else if (trend_model == "log_linear") {
        stats::lm(log(bhd_rate) ~ year, data = training_data_of_group)
      } else if (trend_model == "quasi_poisson") {
        # Quasi-Poisson and not negative binomial regression, because
        # the latter requires the package MASS and its dispersion
        # parameter cannot be estimated (warnings) if the cases are
        # not overdispersed
        stats::glm(
          bhd ~ year + offset(log(population)),
          family = stats::quasipoisson,
          data = training_data_of_group)
      }
    }

    # One model per combination of health_outcome, sex and age group
    models <- training_data |>
      # Create nested tibble
      tidyr::nest(
        .by = dplyr::all_of(grouping_variables)) |>
      dplyr::mutate(
        model = purrr::map(data, fit_trend),

        # Smearing factor (Duan 1983) to correct back-transformation bias for log-linear;
        # set to 1 (no-op) for linear so the same downstream formula works for both
        smear = purrr::map_dbl(model, ~ {
          if (trend_model == "log_linear") mean(exp(stats::residuals(.x))) else 1
        })
      )

    # PROJECT ####

    # NA values are not used to fit the trend. The projection is anchored to
    # the last year with a value, which is not the last observed year if that
    # year has no value
    last_year_with_value <- function(d){
      max(d$year[!is.na(d$bhd_rate)])
    }

    # Create projections (predictions)
    if (trend_model == "quasi_poisson") {

      # The population of the projected years is not needed: the projected
      # rate (cases / population) does not depend on it, because the
      # population enters the model only as offset. Predicting with a
      # population of 1E5 gives the cases per 100 000 inhabitants, i.e. the rate
      future_data <- tibble::tibble(
        year = unique(year_projected),
        population = 1E5
      )

      # Projections anchored to the last observed value, as for "linear" and
      # "log_linear": the projected rates are multiplied by the ratio of the
      # observed to the fitted rate of the last observed year (multiplicative,
      # because the trend is a straight line on the log scale)
      projections <- models |>
        dplyr::mutate(
          .by = dplyr::all_of(grouping_variables),
          # anchor point: last observed (year, rate) with a value per stratum.
          # Calculated for all groups, but only used if is_anchored = TRUE;
          # otherwise the factor is 1 (see anchor_factor below)
          anchor_year =
            purrr::map_int(
              .x = data,
              last_year_with_value),
          anchor_rate =
            purrr::map_dbl(
              .x = data,
              ~ .x$bhd_rate[.x$year == anchor_year]),
          # Fitted rate of the anchor year, i.e. fitted cases (with the
          # population of that year as offset) divided by that population
          fit_anchor =
            purrr::map2_dbl(
              .x = model,
              .y = data,
              \(mod, d) {
                anchor <- d[d$year == anchor_year, ]
                stats::predict(mod, newdata = anchor, type = "response") /
                  anchor$population * 1E5
              }),
          # A rate of 0 cannot be reached by a constant relative change,
          # so these groups are not anchored (factor 1, see warning below).
          # Without anchoring, the factor is 1 for all groups
          anchor_factor =
            dplyr::if_else(!is_anchored | anchor_rate == 0,
                           1, anchor_rate / fit_anchor),
          pred =
            purrr::map(
              .x = model,
              ~ {

                prediction <- stats::predict(
                  .x,
                  newdata = future_data,
                  type = "link",
                  se.fit = TRUE
                )
                # as.vector() removes the names that predict() gives to the
                # predictions ("1", "2", ...), which would otherwise end up
                # in the output columns
                prediction$fit <- as.vector(prediction$fit)
                prediction$se.fit <- as.vector(prediction$se.fit)
                # t distribution, because the dispersion is estimated from
                # the data (as for "linear" and "log_linear" via
                # predict(interval = "confidence"))
                t_value <- stats::qt(0.975, df = stats::df.residual(.x))
                # Logarithm of the rate per 100 000 (link scale)
                tibble::tibble(
                  year = future_data$year,
                  .fitted = prediction$fit,
                  .lower = prediction$fit - t_value * prediction$se.fit,
                  .upper = prediction$fit + t_value * prediction$se.fit
                )
              }
            )
        ) |>
        tidyr::unnest(pred) |>
        dplyr::mutate(
          # exp(): back from the log scale (link of the quasi-Poisson model)
          # to the rate per 100 000. The confidence interval is calculated on
          # the log scale and back-transformed, so it stays above 0.
          # No smearing correction as for "log_linear": the quasi-Poisson model
          # fits the expected cases directly, not the mean of log(rate)
          bhd_rate = exp(.fitted) * anchor_factor,
          bhd_rate_lower = exp(.lower) * anchor_factor,
          bhd_rate_upper = exp(.upper) * anchor_factor,
          bhd_rate_metric = "cases_per_100k_inhab",
          type = "projected",
          year = as.integer(year),
          is_year_included_in_model = FALSE
        )

      ## warning_if_anchor_rate_0
      groups_not_anchored <-
        projections |>
        dplyr::filter(anchor_rate == 0) |>
        dplyr::distinct(dplyr::across(dplyr::all_of(grouping_variables)))

      if (is_anchored && nrow(groups_not_anchored) > 0) {
        warning(
          paste0("The rate of the anchor year is 0 for: ",
                 paste0(label_groups(groups_not_anchored), collapse = "; "), ". ",
                 "A trend with a constant relative change cannot pass through 0, ",
                 "so the projection of these groups is not anchored."),
          call. = FALSE)
      }
    } else {
      # Create projections (predictions) anchored to the last observed value
      projections <- models |>
        dplyr::mutate(
          .by = dplyr::all_of(grouping_variables),
          # The rates are projected in the metric in which they were entered
          # (cases_per_100k_inhab if bhd_observed and population_observed were entered).
          # Unique within the group (see error_if_several_metrics_in_one_group)
          bhd_rate_metric =
            purrr::map_chr(
              .x = data,
              ~ unique(.x$bhd_rate_metric)),
          # anchor point: last observed (year, rate) with a value per stratum.
          # Calculated for all groups, but only used if is_anchored = TRUE;
          # otherwise the offset is 0 and the factor 1 (see below)
          anchor_year =
            purrr::map_int(
              .x = data,
              last_year_with_value),
          anchor_rate =
            purrr::map_dbl(
              .x = data,
              ~ .x$bhd_rate[.x$year == anchor_year])) |>
        dplyr::mutate(
          fit_anchor = purrr::pmap_dbl(
            list(model, anchor_year, smear),
            function(mod, anchor_year,smear) {
              pred <- stats::predict(mod, newdata = data.frame(year = anchor_year))
              if (trend_model == "log_linear") exp(pred) *smear else pred
            }),
          # Anchoring on the scale on which the trend is a straight line:
          # additive for "linear", multiplicative for "log_linear".
          # NULL: the column of the other model is not created.
          # Without anchoring, the offset is 0 and the factor 1
          offset =
            if (trend_model == "linear") {
              if (is_anchored) anchor_rate - fit_anchor else 0
            } else NULL,
          anchor_factor =
            if (trend_model == "log_linear") {
              if (is_anchored) anchor_rate / fit_anchor else 1
            } else NULL,
          pred =
            purrr::map(
              .x = model,
              ~ {
                # Prediction with 95% confidence interval
                prediction <-
                  stats::predict(.x, newdata = bhd_projection, interval = "confidence")
                # as.vector() removes the names that predict() gives to the
                # predictions ("1", "2", ...), which would otherwise end up
                # in the output columns
                tibble::tibble(
                  year = bhd_projection$year,
                  .fitted = as.vector(prediction[, "fit"]),
                  .lower = as.vector(prediction[, "lwr"]),
                  .upper = as.vector(prediction[, "upr"]))
              })) |>
        tidyr::unnest(pred) |>
        dplyr::mutate(
          bhd_rate =
            if (trend_model == "log_linear") exp(.fitted) * smear * anchor_factor else .fitted + offset,
          bhd_rate_lower =
            if (trend_model == "log_linear") exp(.lower) * smear * anchor_factor else .lower + offset,
          bhd_rate_upper =
            if (trend_model == "log_linear") exp(.upper) * smear * anchor_factor else .upper + offset,
          type = "projected",
          year = as.integer(year),
          is_year_included_in_model = FALSE)
    }

    ## warning_if_negative_rates
    # A straight line has no lower limit, so small and falling rates can be
    # projected below 0 with "linear" ("log_linear" and "quasi_poisson" stay
    # above 0). This is not a calculation error but a sign that the shape of
    # the trend does not fit the data.
    # The rates are not set to 0, because that would hide the problem
    is_negative_rate <- projections$bhd_rate < 0

    if (any(is_negative_rate)) {

      negative_groups <-
        projections[is_negative_rate, grouping_variables] |>
        dplyr::distinct()

      warning(
        paste0("Projected rates below 0 for: ",
               paste0(label_groups(negative_groups), collapse = "; "), ". ",
               "Consider trend_model = \"log_linear\" or \"quasi_poisson\", which assume a relative change per year."),
        call. = FALSE)
    }

    # Cases of the projected years: projected rate (per 100 000 inhabitants)
    # multiplied by the projected population. The same population is used for
    # all health outcomes ("many-to-one"). The uncertainty of the population
    # projection is not included in the confidence interval
    if (has_population_projected) {
      projections <-
        projections |>
        dplyr::left_join(
          projected,
          by = c("age_group", "sex", "year"),
          relationship = "many-to-one") |>
        dplyr::mutate(
          bhd = bhd_rate * population / 1E5,
          bhd_lower = bhd_rate_lower * population / 1E5,
          bhd_upper = bhd_rate_upper * population / 1E5)
    }


    # OUTPUT ####

    # combined
    # includes observed and projected (predicted) rates
    combined <-
      dplyr::bind_rows(
        observed,
        projections)

    # With bhd_observed and population_observed, all columns of the cases are present,
    # also if population_projected is not entered (then NA in projected years).
    # Only then bhd_lower and bhd_upper are missing: the observed data have no
    # confidence interval and the projected data only with population_projected
    if (has_cases && !has_population_projected) {
      combined <-
        combined |>
        dplyr::mutate(bhd_lower = NA_real_, bhd_upper = NA_real_)
    }

    combined <-
      combined |>
      dplyr::select(
        dplyr::all_of(grouping_variables),
        year,
        type,
        bhd_rate, bhd_rate_lower, bhd_rate_upper,
        bhd_rate_metric,
        # Only if bhd_observed and population_observed were entered
        dplyr::any_of(c("population", "bhd", "bhd_lower", "bhd_upper")),
        is_year_included_in_model) |>
      # Age groups in the order of the input, because text such as "5-14"
      # would otherwise be sorted after "15-64". The type of age_group is kept
      dplyr::arrange(
        health_outcome, sex,
        match(age_group, unique(observed$age_group)),
        year)


    # Compile final output in a list
    output <- list(
      bhd_main = combined,
      bhd_detailed = projections
    )

    return(output)

  }
