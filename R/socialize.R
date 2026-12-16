#' Consider socio-economic aspects in the attributable health impacts

# DESCRIPTION ##################################################################
#' @description
#' This function analyzes differences in attributable health impacts across study areas
#' looking at the value of a socio-economic indicator (e.g. multiple deprivation index).
#' If nothing is entered in the argument \code{output_attribute},
#' it is assumed that all data come from a table and the argument refer to the columns of that table.

# ARGUMENTS ####################################################################
#' @param output_attribute
#' \code{List} containing the output of \strong{one single} \code{healthiar::attribute_...()} call in which the age groups of interest were entered in the argument \code{age_group}, i.e. one assessment stratified by age group and \strong{not} a list of age group-specific assessments.
#' @param age_group
#' \code{String vector} with the age groups included in the age standardization. The vector refers to age-dependent data in this function and to \code{output_attribute} (if provided).
#' @param social_indicator
#' \code{Numeric vector} showing the social indicator used for the analysis, e.g. a deprivation score (indicator of economic wealth) for each geographic unit. The length and the values must correspond with \code{geo_id_micro}. If \code{geo_id_micro} is not entered when using argument \code{output_attribute}, \code{social_indicator} must correspond to the column \code{geo_id_micro} in \code{results_by_age_group} of \code{output_attribute}. \code{NA} is allowed (see Details).
#' @param increasing_deprivation
#' \code{Boolean} variable (\code{TRUE}/\code{FALSE}) specifying whether an increase in \code{social_indicator} corresponds to an increase (\code{TRUE}) or decrease \code{FALSE} in deprivation. Default: \code{TRUE}.
#' @param n_quantile
#' \code{Integer value} specifying the number of quantiles in the analysis.
#' @param social_quantile
#' \code{Integer vector} showing the values from 1 to the number of quantiles assigned to each geographic unit. Either enter \code{social_indicator} and \code{n_quantile} or \code{social_quantile}
#' @param geo_id_micro,
#' \code{Numeric vector} or \code{string vector} specifying the unique ID codes of each geographic area considered in the assessment (\code{geo_id_micro}).
#' @param population
#' \code{Numeric vector} specifying the population by age group and geographic unit.
#' @param ref_prop_pop
#' \code{Numeric vector} specifying with the reference proportion of population for each age group. If this argument is empty, the proportion of \code{population} by age group in the provided data will be used.
#' @param impact
#' \emph{(only if \code{output_attribute} not specified)} \code{Numeric vector} containing the attributable health impacts by both age group and geo id.
#' @param bhd
#' \emph{(only if \code{output_attribute} not specified)} \code{Numeric vector} specifying the baseline health data of the health outcome of interest per age group.
#' @param exp
#'\emph{(only if \code{output_attribute} not specified)} \code{Numeric vector} specifying the exposure level(s) to the environmental stressor.
#' @param pop_fraction
#' \emph{(only if \code{output_attribute} not specified)} \code{Numeric vector} specifying the population attributable fraction by age group and geographic unit.

# DETAILS ######################################################################
#' @details
#'
#' \strong{Methodology}
#'
#' This function estimates the absolute and relative differences in attributable health impacts
#' comparing study areas with different values for a socio-economic indicator
#' \insertCite{Renard2019_bmc}{healthiar}.
#'
#' \strong{Missing values in the social indicator}
#'
#' Geographic units without value in \code{social_indicator} (\code{NA})
#' are not assigned to any quantile, but they are still included in the overall values.
#' A warning is shown.
#'
#' Detailed information about the methodology (including equations)
#' is available in the package vignette.
#' More specifically, see chapters:
#' \itemize{
#'  \item \href{https://swisstph.github.io/healthiar/articles/intro_to_healthiar.html#health-impact-attributable-to-social-indicator}{Health impact attributable to social indicator}}
#'
# VALUE ########################################################################
#' @returns
#' This function returns a \code{list} containing the impact (absolute and relative) theoretically attributable to the difference in the social indicator (e.g. degree of deprivation) between the quantiles:
#' @returns
#' 1) \code{social_main} (\code{tibble}) containing the main results;
#' \itemize{
#'  \item \code{difference_value} (\code{numeric} column) attributable health burden/impact due to differences in deprivation levels
#'  \item And more
#' }
#' @returns
#' 2) \code{social_detailed} (\code{list}) containing detailed (and interim) results.
#' \itemize{
#'  \item \code{input_data_with_quantile} (\code{tibble}) containing input data and information about the social quantile
#'  \item \code{results_all_parameters} (\code{tibble}) containing deprivation-related results
#'  \item \code{parameters_overall} (\code{tibble}) containing overall results for different input variables
#'  \item \code{parameters_per_quantile} (\code{tibble}) containing quantile-specific results for different input variables
#' }
#' If the argument \code{output_attribute} was specified, then the two lists are added next to the existing attribute output.

# EXAMPLES #####################################################################
#' @examples
#' # Goal: determine fraction of attributable health impact that can
#' # be attributed to differences in deprivation between the geographic
#' # units under analysis
#'
#' ## Use the first 1000 geographic units of the example data
#' ## to keep the example short
#' exdat_socialize_subset <- exdat_socialize |>
#'   dplyr::filter(geo_unit %in% unique(geo_unit)[1:1000])
#'
#' ## Create assessments for multiple geographic units for the age group
#' ## 40 years and younger
#' results_age_groups <-
#'    healthiar::attribute_health(
#'      age_group = exdat_socialize_subset$age_group,
#'      exp_central = exdat_socialize_subset$pm25_mean,
#'      cutoff_central = 0,
#'      rr_central = exdat_socialize_subset$rr,
#'      erf_shape = "log_linear",
#'      rr_increment = 10,
#'      bhd_central = exdat_socialize_subset$mortality,
#'      population = exdat_socialize_subset$population,
#'      geo_id_micro = exdat_socialize_subset$geo_unit)
#'
#' ## Difference in attributable impacts between geographic units
#' ## that is attributable to differences in deprivation
#' results <- socialize(
#'   output_attribute = results_age_groups,
#'   age_group = exdat_socialize_subset$age_group, # The same as in attribute_health()
#'   ref_prop_pop = exdat_socialize_subset$ref_prop_pop,
#'   geo_id_micro = exdat_socialize_subset$geo_unit,
#'   social_indicator = exdat_socialize_subset$score,
#'   n_quantile = 10,
#'   increasing_deprivation = TRUE)
#'
#'
#' results$social_main |>
#'   dplyr::filter(difference_type == "relative") |>
#'   dplyr::filter(difference_compared_with == "overall") |>
#'   dplyr::select(first, last, difference_type, difference_value, comment)
#'
#'
#' @seealso
#' \itemize{
#'   \item Upstream:
#'     \code{\link{attribute_health}}, \code{\link{attribute_lifetable}},
#'      \code{\link{prepare_mdi}},
#' }
#'
#' @references
#'
#' \insertAllCited{}
#'
#'
#' @author Alberto Castro & Axel Luyten
#'
#' @export

socialize <- function(output_attribute = NULL,
                      age_group,
                      geo_id_micro,
                      social_indicator = NULL,
                      increasing_deprivation = TRUE,
                      n_quantile = NULL, ## by default: decile
                      social_quantile = NULL,
                      population = NULL,
                      ref_prop_pop = NULL,
                      impact = NULL,
                      exp = NULL,
                      bhd = NULL,
                      pop_fraction = NULL
                      ) {

  # Input data and useful variables ######################

  input_args_value <-
    get_input_args(environment = environment(),
                   call = match.call())$value

  # All variables by type
  # The validate_args() calls below skip the variables that are NULL
  # (i.e. not entered by the user), so no filtering is needed here
  numeric_vars <- c("social_indicator", "pop_fraction", "ref_prop_pop", "exp", "impact")
  integer_vars <- c("social_quantile", "n_quantile")
  boolean_vars <- c("increasing_deprivation")
  fraction_vars <- c("ref_prop_pop", "pop_fraction")
  ## social_indicator and impact might be lower than 0, therefore excluded here
  positive_vars <-
    setdiff(c(numeric_vars, integer_vars), c("social_indicator", "impact"))

  # Variables for ifs #####################

  ## Create readable variables for if statements below

  ## output from healthiar or impact directly entered by user (without healthiar)
  has_output_attribute <- is.null(impact) & !is.null(output_attribute)
  has_impact <- !is.null(impact) & is.null(output_attribute)

  ## already social quantile (e.g. 1-10) or
  ## social indicator (e.g. 1-986) which has to be transformed into quantile
  has_social_quantile <-
    is.null(social_indicator) && is.null(n_quantile) && !is.null(social_quantile)
  has_social_indicator <-
    !is.null(social_indicator) && !is.null(n_quantile) && is.null(social_quantile)

  ## Available ref_prop_pop
  has_ref_prop_pop <- !is.null(ref_prop_pop)

  ## Decreasing order in social_indicator or quantile
  decreasing_deprivation <- !increasing_deprivation



  # Data validation ######################
  ## error_if_not_numeric #####
  # Must come first: the checks below assume numeric values
  validate_args(
    args = input_args_value,
    arg_names = c(numeric_vars, integer_vars),
    is_valid = is.numeric,
    message = "{arg} must contain numeric value(s).")

  ## error_if_not_whole_number #####
  validate_args(
    args = input_args_value,
    arg_names = integer_vars,
    is_valid = function(x){x == floor(x)},
    message = "{arg} must contain whole numeric value(s).")

  ## error_if_not_fraction #####
  validate_args(
    args = input_args_value,
    arg_names = fraction_vars,
    is_valid = function(x){x >= 0 & x <= 1},
    message = "{arg} must have values between 0 and 1.")

  ## error_if_lower_than_0 #####
  validate_args(
    args = input_args_value,
    arg_names = positive_vars,
    is_valid = function(x){x >= 0},
    message = "The value(s) of {arg} cannot be lower than 0.")

  ## error_if_not_boolean #####
  validate_args(
    args = input_args_value,
    arg_names = boolean_vars,
    is_valid = is.logical,
    message = "{arg} must be TRUE or FALSE.")

  ## error_if_no_match #####
  if(! is.null(output_attribute)){
    validate_args(
      args = input_args_value,
      arg_names = "age_group",
      is_valid = function(x){
        identical(
          unique(x),
          unique(output_attribute$health_detailed$results_raw$age_group))},
      message = "{arg} must be identical to the values in the column {arg} in output_attribute.")
  }



  

  # * If available output_attribute ########
  if ( has_output_attribute ) {

    # The impacts are grouped below only by geographic unit, age group and
    # social quantile. Subgroups kept apart with the argument main_results_by of
    # attribute_health() (e.g. one exposure-outcome pair each) would therefore
    # be pooled into one single social gradient. They cannot be entered in the
    # arguments of this function either (there is no info argument here), so
    # one subgroup at a time is the only meaningful input
    results_by_age_group <-
      output_attribute$health_detailed$results_by_age_group

    info_cols <-
      names(results_by_age_group)[
        grepl("^info", names(results_by_age_group))]

    if (any(purrr::map_lgl(
      info_cols,
      ~ dplyr::n_distinct(results_by_age_group[[.x]]) > 1))) {

      stop(
        paste0(
          "socialize() can only be applied to one subgroup at a time, but ",
          "the results keep several of them apart (see the argument ",
          "main_results_by of attribute_health()).\n",
          "Please, call attribute_health() once per subgroup ",
          "(e.g. once per exposure-outcome pair) and then ",
          "socialize() on each of the results."),
        call. = FALSE)
    }

    ## Compile input data
    ## without social component
    results_by_age_group <-
      output_attribute$health_detailed$results_by_age_group

    # Columns with several values merged in one row (e.g. the bhd of females
    # and males) are NA there and have their values in <name>_collapsed.
    # They are left out, because the NA would be ignored below
    # (na.rm = TRUE) and the sums and means by quantile would only include
    # part of the rows
    collapsed_col_names <-
      sub("_collapsed$", "",
          grep("_collapsed$", names(results_by_age_group), value = TRUE))

    input_data <-
      results_by_age_group |>
      # Keep only the central estimates (as in health_main).
      # Otherwise, if the assessment has uncertainty (e.g. rr_lower and
      # rr_upper), the impacts and populations of the central, lower and
      # upper estimates would be summed up below
      dplyr::filter(dplyr::if_all(.cols = dplyr::ends_with("_ci"),
                                  .fns = ~ .x == "central")) |>
      dplyr::select(
        dplyr::any_of(
          setdiff(c("geo_id_micro", "age_group", "population",
                    "impact", "exp", "bhd", "pop_fraction"),
                  collapsed_col_names)))

    ## Compile social component
    ## Here use unique() because the user will enter a vector with unique values
    ## and not a vector that fits with a table
    ## (the user entered the output from healthiar)

    social_component_before_quantile <-
      tibble::tibble(
        geo_id_micro = geo_id_micro,
        social_indicator = social_indicator) |>
      dplyr::distinct()

    # * * If available ref_prop_pop ################

    ## If ref_prop_pop is entered by the user, use it
    if(has_ref_prop_pop){
      ref_prop_pop_table <-
        tibble::tibble(
          age_group = age_group,
          ref_prop_pop = ref_prop_pop) |>
        unique()

      # * * If NOT available ref_prop_pop ################
      ## Calculate it using populations
      } else if (is.null(ref_prop_pop)){

        ref_prop_pop_table <-
          get_ref_prop_pop(df = input_data)
      }



    } else if ( has_impact ) {

      # * If NOT available output_attribute, i.e. if argument impact #########

      ## Compile input data
      ## without social component
      input_data <-
        tibble::tibble(
          geo_id_micro = geo_id_micro,
          age_group = age_group,
          population = population,
          impact = impact,
          exp = exp,
          bhd = bhd,
          pop_fraction = pop_fraction)

      ## Here no unique() in the variables is needed because the users enter the data from a table
      ## If they enter the output_attribute, they do not have a table with the social indicator
      social_component_before_quantile <-
        tibble::tibble(
          geo_id_micro = geo_id_micro,
          social_indicator = social_indicator) |>
        ## Use unique after putting both variables together
        ## because social_indicator has the same length of geo_id and the table where
        ## the users read their data.
        ## Doing unique(social_indicator) has the risk that several geo_ids have
        ## the same value for the social_indicator
        unique()

        # * *  If available ref_prop_pop ################

        if(has_ref_prop_pop){
          ## Here without unique() because the ref_prop_pop comes probably from another table
          ## so age_group and ref_prop_pop have the same length (including likely repetitions)
          ## because of geo_ids
          ref_prop_pop_table <-
            tibble::tibble(
              age_group = input_data$age_group,
              ref_prop_pop = ref_prop_pop) |>
            unique()

          # * * If NOT available ref_prop_pop ################
        } else if(is.null(ref_prop_pop)) {
          ref_prop_pop_table <-
            get_ref_prop_pop(df = input_data)
          }
    }


  # Compile social data ##########

  ## Create quantiles and add rank based on social indicator

  # * If available social_quantile #########
  if(has_social_quantile){
    social_component <-
      tibble::tibble(geo_id_micro = geo_id_micro,
                     social_quantile = social_quantile) |>
      unique()


    # * If NOT available social_decile, then social_indicator and n_quantile #########
    } else if (has_social_indicator){

      ## Warn about the geographic units without social indicator.
      ## They cannot be assigned to a quantile of deprivation, so they are
      ## excluded from the comparison between quantiles below. Silently
      ## dropping them made it hard to notice that they were reported as the
      ## least deprived group
      n_geo_id_micro_without_social_indicator <-
        social_component_before_quantile |>
        dplyr::filter( is.na(social_indicator) ) |>
        dplyr::pull(geo_id_micro) |>
        dplyr::n_distinct()

      if ( n_geo_id_micro_without_social_indicator > 0 ) {
        warning(
          paste0(
            n_geo_id_micro_without_social_indicator,
            " geographic unit(s) have no value in social_indicator. ",
            "They get no social_quantile and are therefore not included in ",
            "the comparison between the quantiles (first and last), ",
            "but they are still part of the overall values."),
          call. = FALSE)
      }

      social_component_before_quantile <-
        social_component_before_quantile |>
        ## Remove rows with NA in social_indicator
        dplyr::filter( !is.na(social_indicator) )

      # The ranking is reversed in one of the two cases so that rank 1 always
      # goes to the most deprived geographic unit, whichever direction the
      # social indicator runs in. Only then does the first quantile mean the
      # same thing in both cases, which is what the comparison between the
      # first and the last quantile below relies on

      # * * If increasing_deprivation #########
      if (increasing_deprivation) {

        social_component <- social_component_before_quantile |>
          dplyr::mutate(
            social_ranking = rank(-social_indicator, na.last = "keep", ties.method = "min"))


      } else if(decreasing_deprivation) {
        # * * If NOT increasing_deprivation, i.e. decreasing #########
        social_component <- social_component_before_quantile |>
          dplyr::mutate(
            social_ranking = rank(social_indicator, na.last = "keep", ties.method = "min"))
      }

      # Add quantile which is common for both case increasing and decreasing deprivation
      # The cut is applied to the ranking and not to the social indicator
      # itself, so that every quantile holds about the same number of
      # geographic units even if the indicator is skewed
      social_component <- social_component|>
        dplyr::mutate(
          social_quantile = cut(
            social_ranking,
            breaks = 
              stats::quantile(
                social_ranking, 
                probs = seq(0, 1, length.out = n_quantile + 1)),
            labels = FALSE, include.lowest = TRUE
          ))

    }

  # Put all data together ####################
  input_data_with_quantile <-
    ## Add social_quantile (removing the other columns in social_component)
    dplyr::left_join(
      input_data,
      unique(social_component[, c("geo_id_micro", "social_quantile")]),
      by = "geo_id_micro") |>
    ## Add age_order
    dplyr::left_join(
      tibble::tibble(
        age_group = unique(input_data$age_group),
        age_order = 1 : length(age_group)),
      by = "age_group") |>
    ## Add ref_prop_pop
    dplyr::left_join(
      ref_prop_pop_table,
      by = "age_group"
    )

  # Calculate statistics summed/averaged #################

  # * _by_quantile ############

  # * * impact_rates #################
  ## Two steps:
  ## 1) by quantile and age to calculte impact rates
  impact_rates_by_quantile_and_age <-
    input_data_with_quantile |>
    ## Group by geo_id and age group to obtain impact rates at that level
    dplyr::summarize(
      .by = c(social_quantile, age_group, age_order, ref_prop_pop),
      population_sum = sum(population, na.rm = TRUE),
      impact_sum = sum(impact, na.rm = TRUE)) |>
    dplyr::mutate(
      impact_rate = impact_sum / population_sum * 1e5,
      impact_rate_std = impact_rate * ref_prop_pop)

  ## 2) by quantile (as other parameters)
  impact_rates_by_quantile <-
    impact_rates_by_quantile_and_age |>
    # Group only by social_quantile to get population and impact by quantile (higher level)
    # and impact_rate_std (but not impact_rate)
    dplyr::summarize(
      .by = social_quantile,
      population_sum = sum(population_sum, na.rm = TRUE),
      impact_sum = sum(impact_sum, na.rm = TRUE),
      impact_rate_std = sum(impact_rate_std, na.rm = TRUE))|>
    # Order rows by social quantile
    dplyr::arrange(social_quantile)|>
    # Calculate impact rate based on population and impact
    # Not summing!
    dplyr::mutate(impact_rate = impact_sum / population_sum * 1e5, .before = impact_rate_std)



  # * * other parameters (beyond impact rates) #################

  ## These parameters do not need to aggregate in two steps
  ## Only one step by quantile

  ## Define first the variables for if statements
  has_bhd <- "bhd" %in% names(input_data_with_quantile)
  has_population <- "population" %in% names(input_data_with_quantile)
  has_exp <- "exp" %in% names(input_data_with_quantile)
  has_pop_fraction <- "pop_fraction" %in% names(input_data_with_quantile)


  ## Define function to get_other_parameters()
  get_other_parameters <- function(df){

    other_parameters <- df |>

      dplyr::summarize(
        impact_mean = mean(impact, na.rm = TRUE),
        bhd_sum = if (has_bhd) sum(bhd, na.rm = TRUE) else NULL,
        population_sum = if (has_population) sum(population, na.rm = TRUE) else NULL,
        bhd_mean = if (has_bhd) mean(bhd, na.rm = TRUE) else NULL,
        exp_mean = if (has_exp) mean(exp, na.rm = TRUE) else NULL,
        exp_sd = if (has_exp) stats::sd(exp, na.rm = TRUE) else NULL,
        pop_fraction_mean = if (has_pop_fraction) mean(pop_fraction, na.rm = TRUE) else NULL,
        .groups = "drop") |>
        dplyr::mutate(
          bhd_rate = if (has_bhd && has_population) bhd_sum * 1e5 / population_sum else NULL
        )
    return(other_parameters)
  }


  other_parameters_by_quantile <-
    input_data_with_quantile |>
    ## Group by social_quantile
    dplyr::group_by(social_quantile) |>
    get_other_parameters()

  ## All parameters together
  ## Put together input rates and other parameters
  parameters_by_quantile <-
    dplyr::left_join(impact_rates_by_quantile,
                     # population_sum is dropped and not used as a joining
                     # column: it is a computed double and the two tables add
                     # up the population in a different order (here the
                     # subtotals by age group, there the population directly),
                     # so the two values can differ in the last bits and the
                     # join then silently returned NA in all the columns of
                     # other_parameters. 
                     other_parameters_by_quantile |>
                       dplyr::select(-dplyr::any_of("population_sum")),
                     by = "social_quantile")

  # * _overall ############

  # * * impact_rates #################

  impact_rates_overall <-
    ## Two steps but for the overall level impact_rates_by_quantile_and_age can be reused
    impact_rates_by_quantile_and_age |>
    # group_by() instead of .by= to keep groups in summarize() and mutate() below
    dplyr::group_by(age_group, age_order, ref_prop_pop) |>
    ## Without grouping because it is overall
    dplyr::summarize(
      impact_sum = sum(impact_sum, na.rm = TRUE),
      population_sum = sum(population_sum, na.rm = TRUE)) |>
    dplyr::mutate(
      impact_rate = impact_sum / population_sum * 1E5,
      impact_rate_std = impact_rate * ref_prop_pop) |>
    dplyr::ungroup() |>
    # Now total
    dplyr::summarize(
      impact_sum = sum(impact_sum, na.rm = TRUE),
      population_sum = sum(population_sum, na.rm = TRUE),
      impact_rate_std = sum(impact_rate_std, na.rm = TRUE)) |>
    dplyr::mutate(
      impact_rate = impact_sum / population_sum * 1E5)



  # * * other parameters (beyond impact rates) #################
  other_parameters_overall <-
    input_data_with_quantile |>
    ## Without grouping because it is overall
    get_other_parameters()

  ## All parameters together
  ## Both tables have exactly one row (the overall level), so they are simply
  ## put next to each other. Joining them by the computed population_sum was
  ## not needed and had the same problem as the join by quantile above
  parameters_overall <-
    dplyr::bind_cols(impact_rates_overall,
                     other_parameters_overall |>
                       dplyr::select(-dplyr::any_of("population_sum")))

  ## Prepared to be joined below
  parameters_overall_prepared <-
    parameters_overall |>
    tidyr::pivot_longer(
      cols = dplyr::everything(),
      names_to = "parameter",
      values_to = "overall")


  # Find differences between quantiles ##################

  social_calculation <-
    parameters_by_quantile |>
    ## The geographic units without social_indicator get no social_quantile
    ## (see above). They are part of the population, so they are kept in the
    ## results by quantile and in the overall values, but they must not be
    ## taken as the most or the least deprived group: arrange() puts NA last,
    ## so last() reported them as the least deprived quantile
    dplyr::filter(!is.na(social_quantile)) |>
    ## Order by quantile so that first() and last() below really refer to the
    ## most and the least deprived quantile and do not depend on the order in
    ## which the rows happen to arrive
    dplyr::arrange(social_quantile) |>
    ## Pivot longer to prepare the data and have a column for parameter
    tidyr::pivot_longer(cols = -social_quantile,
                        names_to = "parameter",
                        values_to = "value") |>
    ## Put column parameter first
    dplyr::select(parameter, dplyr::everything()) |>
    ## Order columns by parameter
    dplyr::arrange(parameter) |>
    ## Obtain the first (most deprived) and last (least deprived) values
    ## for each parameter
    dplyr::summarize(
      .by = parameter,
      first = dplyr::first(value),
      last = dplyr::last(value)) |>
    ## Add the overall (not by quantile) sums and means
    dplyr::left_join(
      parameters_overall_prepared,
      by = "parameter") |>
    ## Calculate absolute and relative differences
    dplyr::mutate(
      absolute_quantile = first - last,
      relative_quantile = absolute_quantile / last,
      absolute_overall = overall - last,
      relative_overall = absolute_overall / overall)

  # Obtain main results ##############################################

  social_results <-
    social_calculation |>
    ## Filter for relevant rows
    dplyr::filter(
      parameter %in% c("exp_mean",
                       "bhd_rate",
                       "pop_fraction_mean",
                       "impact_rate",
                       "impact_rate_std")) |>
    ## Long instead of wide layout
    tidyr::pivot_longer(
      cols = dplyr::contains("_"),
      names_to = c("difference_type", "difference_compared_with"),
      values_to = "difference_value",
      names_sep = "_") |>
    dplyr::mutate(
      ## Write the readable names fo the parameters
      parameter_string =
        dplyr::case_when(
          grepl("exp_", parameter) ~ "exposure",
          grepl("bhd_", parameter) ~ "baseline health data",
          grepl("pop_fraction_", parameter) ~ "population attributable fraction",
          grepl("impact_", parameter) ~ "impact"),
      ## Replace "quantile" with "last_quantile"
      difference_compared_with =
        gsub("quantile", "last_quantile", difference_compared_with),
      ## Flag attributable fraction
      is_paf_from_deprivation =
        difference_type == "relative" & difference_compared_with == "overall",
      is_attributable_from_deprivation =
        difference_type == "absolute" & difference_compared_with == "overall",
      ## Add comment to clarify
      comment =
        dplyr::case_when(
          is_paf_from_deprivation ~
            paste0("It can be interpreted as fraction attributable to deprivation"),
          is_attributable_from_deprivation ~
            paste0("It can be interpreted as ", parameter_string, " attributable to deprivation"))) |>
    ## Remove columns that are not needed anymore
    dplyr::select(-is_paf_from_deprivation,
                  -is_attributable_from_deprivation,
                  -parameter_string)


  # List output ##############################################


  ## * If available output_attribute ######
  if ( has_output_attribute ) {
    output_social <-
      list(health_main = output_attribute[["health_main"]],
                 health_detailed = output_attribute[["health_detailed"]])

    ## * If NOT available output_attribute, i.e. if argument impact #######

  } else if (has_impact ){

    output_social <-
      list()
  }

  output_social[["social_main"]] <-
    social_results |>
    ## Keep only impact_rate_std as parameter
    ## This is the most relevant result.
    dplyr::filter(parameter == "impact_rate_std")

  ## The other parameters can be stored in detailed
  ## (just in case some users have interest on this)
  output_social[["social_detailed"]][["results_all_parameters"]] <- social_results
  output_social[["social_detailed"]][["parameters_per_quantile"]] <- parameters_by_quantile
  output_social[["social_detailed"]][["parameters_overall"]] <- parameters_overall
  output_social[["social_detailed"]][["input_data_with_quantile"]] <- input_data_with_quantile


  return(output_social)

}
