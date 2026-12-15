#' Monetize health impacts

# DESCRIPTION ##################################################################
#' @description
#' This function monetizes health impacts

# ARGUMENTS ####################################################################
#' @param output_attribute \code{List} produced by \code{healthiar::attribute_health()}, \code{healthiar::attribute_lifetable()}, \code{healthiar::compare()} or \code{healthiar::daly()} as results.
#' The YLL and YLD in the output of \code{healthiar::daly()} are monetized separately and then summed. Thus, YLL from the life table are discounted year by year, while \code{n_years} is used for the YLD.
#' @param impact \code{Numeric value} referring to the health impacts to be monetized (without attribute function). If a \code{Numeric vector} is entered multiple assessments (by year) will be carried out. Be aware that the value for year 0 (current) must be entered, while n_years does not include the year 0. Thus, length of impact = n_years + 1.
#' @param valuation \code{Numeric value} referring to unit value of a health impact.
#' If \code{output_attribute} is entered, a \code{numeric vector} parallel to the arguments of the attribute function can be entered instead
#' (e.g. one valuation per exposure-outcome pair) to monetize all of them in one single call.
#' The values must be the same within each geographic unit and dimension entered in \code{main_results_by}.
#' @param discount_rate \code{Numeric value} showing the discount rate for future years.
#' If \code{output_attribute} is entered, a \code{numeric vector} parallel to the arguments of the attribute function can be entered instead
#' (e.g. one discount rate per exposure-outcome pair).
#' @param discount_shape \code{String} referring to the assumed equation for the discount factor. By default: \code{"exponential"}. Otherwise: \code{"hyperbolic_harvey_1986"} or \code{"hyperbolic_mazur_1987"}.
#' If \code{output_attribute} is entered, a \code{character vector} parallel to the arguments of the attribute function can be entered instead
#' (e.g. one discount shape per exposure-outcome pair).
#' @param n_years \code{Numeric value} referring to number of years in the future to be considered in the discounting and/or inflation. Be aware that the year 0 (without discounting/inflation, i.e. the present) is not be counted here. If a vector is entered in the argument impact, n_years does not need to be entered (length of impact = n_years + 1).
#' @param inflation_rate \code{Numeric value} between 0 and 1 referring to the annual inflation (increase of prices).
#' This value is used to adjust monetization for inflation (converting nominal into real values by appyling a deflator).
#' Alternatively, a \code{numeric vector} of year-specific rates can be entered
#' (at least as many values as years to be considered,
#' the first value referring to the first year after the present),
#' assuming then that inflation varies over time instead of being constant.
#' If this adjustment for inflation is not needed leave this argument empty
#' (default value = NULL).
#' @param real_growth_rate \code{Numeric value} between 0 and 1 referring
#' to the annual real-term appreciation in the societal value of health
#' (e.g., income elasticity).
#' This adjusts the valuation upward to reflect rising wealth,
#' independent of general price inflation.
#' If \code{output_attribute} contains more than one assessment
#' (several geographic units or dimensions entered in \code{main_results_by}),
#' a \code{numeric vector} parallel to the arguments of the attribute function can be entered instead
#' (e.g. one rate per country), constant over the years.
#' Otherwise, as in \code{inflation_rate}, a \code{numeric vector} of year-specific rates
#' can be entered instead of one single value.
#' @param info \code{String}, \code{data frame} or \code{tibble} providing \strong{information about the assessment}. Only attached if \code{impact} is entered by the users. If \code{output_attribute} is entered, use \code{info} in that function or add the column manually. \emph{Optional argument.}

# DETAILS ######################################################################
#' @details
#'
#' \strong{Methodology}
#'
#' This function monetize health impacts valuating them and
#' applying discounting \insertCite{Frederick2002_jel}{healthiar}
#' and considering inflation \insertCite{Brealey2023_book}{healthiar}.
#'
#' If the monetized values require adjustment for inflation,
#' a deflator based on \code{inflation_rate} can be applied
#' \insertCite{HMTreasury2022_greenbook}{healthiar}.
#'
#' If the monetized values require adjustment for base valuation upward,
#' a factor based \code{valuation growth} can be applied
#' \insertCite{OECD2012_book}{healthiar}.
#'
#' One of the following three discount shapes can be selected:
#' \itemize{
#'  \item Exponential \insertCite{Frederick2002_jel}{healthiar}
#'  \item Hyperbolic as \insertCite{Harvey1986_ms;textual}{healthiar}
#'  \item Hyperbolic as \insertCite{Mazur1987_book;textual}{healthiar}}
#'
#' \strong{Single values and vectors}
#'
#' Arguments describing the value of the health impact
#' (\code{valuation}, \code{discount_rate}, \code{discount_shape})
#' accept one value or, if \code{output_attribute} is entered,
#' a vector parallel to the arguments of the attribute function
#' (e.g. one value per exposure-outcome pair).
#' \code{inflation_rate} accepts one value or a vector with one value per year,
#' so that all valuations share one price base.
#' \code{real_growth_rate} reflects income growth, which differs by country and region.
#' Therefore, if \code{output_attribute} contains more than one assessment,
#' it accepts one value or a vector parallel to the arguments of the attribute function
#' (one rate per row, constant over the years).
#' For one single assessment, it accepts one value or a vector with one value per year.
#'
#' Detailed information about the methodology (including equations)
#' is available in the package vignette.
#' More specifically, see chapters:
#' \itemize{
#'  \item \href{https://swisstph.github.io/healthiar/articles/intro_to_healthiar.html#monetization}{Monetization}}
#'
# VALUE ########################################################################
#' @returns
#' This function returns a \code{list} containing:
#'
#' 1) \code{monetization_main} (\code{tibble}) containing the main monetized results;
#' \itemize{
#'  \item \code{monetized_impact} (\code{numeric} column)
#'  \item \code{discount_factor} (\code{numeric} column) calculated based on the entered \code{discount_rate}
#'  \item And many more
#' }
#'
#' 2) \code{monetization_detailed} (\code{list}) containing detailed (and interim) results.
#' \itemize{
#'  \item \code{results_by_year} (\code{tibble})
#'  \item \code{health_raw} (\code{tibble}) containing the monetized results for each for each combination of input uncertainty that were provided to the initial \code{attribute_health()} call
#' }
#'
#' If the argument \code{output_attribute} was specified, then the two results elements are added to the existing output.
#' If \code{output_attribute} comes from \code{healthiar::daly()}, \code{monetization_main} contains the monetized YLL and YLD (suffixes \code{_yll} and \code{_yld}) and their sum,
#' while \code{monetization_detailed} contains the monetization of YLL and YLD (\code{monetization_yll} and \code{monetization_yld}).
#'
# EXAMPLES #####################################################################
#' @examples
#' # Goal: monetize the attributable impacts of an existing healthiar
#' # assessment
#' output_attribute <- attribute_health(
#' erf_shape = "log_linear",
#' rr_central = exdat_pm$relative_risk,
#' rr_increment = 10,
#' exp_central = exdat_pm$mean_concentration,
#' cutoff_central = exdat_pm$cut_off_value,
#' bhd_central = exdat_pm$incidence
#' )
#'
#' results <- monetize(
#'   output_attribute = output_attribute,
#'   discount_shape = "exponential",
#'   discount_rate = 0.03,
#'   n_years = 5,
#'   valuation = 50000 # E.g. EURO
#' )
#'
#' # Attributable COPD cases its monetized impact
#' results$monetization_main |>
#'   dplyr::select(impact, monetized_impact)
#'
#'
#' @seealso
#' \itemize{
#'   \item Upstream: \code{\link{attribute_health}}, \code{\link{attribute_lifetable}}, \code{\link{compare}}, \code{\link{daly}}
#'   \item Alternative: \code{\link{get_inflation_factor}},
#'     \code{\link{get_discount_factor}}, \code{\link{cba}}
#' }
#'
#'
#' @references
#'
#' \insertAllCited{}
#'
#'
#' @author Alberto Castro & Axel Luyten
#'
#' @export



monetize <- function(output_attribute = NULL,
                     impact = NULL,
                     valuation,
                     discount_rate = NULL,
                     discount_shape = "exponential",
                     n_years = NULL,
                     inflation_rate = NULL,
                     real_growth_rate = NULL,
                     info = NULL) {


  # Store input_args
  input_args <-
    get_input_args(environment = environment(),
                   call = match.call())

  # If output of daly() ####
  # The DALY cannot be monetized as one impact because the YLL from the
  # life table have to be discounted year by year.
  # daly() stores the outputs of YLL and YLD in its input_args,
  # so they are monetized separately and then summed
  output_attribute_yll <-
    output_attribute$health_detailed$input_args$value$output_attribute_yll
  output_attribute_yld <-
    output_attribute$health_detailed$input_args$value$output_attribute_yld

  is_daly <-
    !is.null(output_attribute_yll) && !is.null(output_attribute_yld) && is.null(impact)

  if(is_daly){

    # n_years is not entered for YLL if life table
    # because then the years are taken from the life table
    # (and monetize() would warn that n_years is ignored)
    is_lifetable_yll <-
      !is.null(output_attribute_yll$health_detailed$results_by_year)

    output_monetization_yll <-
      monetize(output_attribute = output_attribute_yll,
               valuation = valuation,
               discount_rate = discount_rate,
               discount_shape = discount_shape,
               n_years = if(is_lifetable_yll) NULL else n_years,
               inflation_rate = inflation_rate,
               real_growth_rate = real_growth_rate)

    output_monetization_yld <-
      monetize(output_attribute = output_attribute_yld,
               valuation = valuation,
               discount_rate = discount_rate,
               discount_shape = discount_shape,
               n_years = n_years,
               inflation_rate = inflation_rate,
               real_growth_rate = real_growth_rate)

    monetization_main_yll <- output_monetization_yll[["monetization_main"]]
    monetization_main_yld <- output_monetization_yld[["monetization_main"]]

    # Join by the columns that identify the rows (as in daly())
    # and by the input values that are the same in YLL and YLD.
    # Not n_years because it differs (life table vs. entered)
    cols_for_join <-
      intersect(names(monetization_main_yll), names(monetization_main_yld))
    cols_for_join <-
      cols_for_join[!grepl("impact|n_years", cols_for_join)]

    monetization_main <-
      dplyr::full_join(
        monetization_main_yll,
        monetization_main_yld,
        by = cols_for_join,
        suffix = c("_yll", "_yld")) |>
      dplyr::mutate(
        impact = impact_yll + impact_yld,
        monetized_impact = monetized_impact_yll + monetized_impact_yld,
        monetized_impact_unadjusted =
          monetized_impact_unadjusted_yll + monetized_impact_unadjusted_yld,
        monetized_impact_rounded = round(monetized_impact)) |>
      # The rounded values of YLL and YLD are not needed anymore
      dplyr::select(-dplyr::any_of(c("monetized_impact_rounded_yll",
                                     "monetized_impact_rounded_yld"))) |>
      # The columns that identify the rows first (also the ones only in YLD)
      dplyr::relocate(dplyr::contains("_ci"), dplyr::contains("info"))

    # Add the monetization to the DALY output
    # The monetization of YLL and YLD is kept in the detailed results
    output_monetization <-
      c(output_attribute,
        list(
          monetization_main = monetization_main,
          monetization_detailed = list(
            monetization_yll = output_monetization_yll[c("monetization_main",
                                                         "monetization_detailed")],
            monetization_yld = output_monetization_yld[c("monetization_main",
                                                         "monetization_detailed")])))

    return(output_monetization)
  }

  # Define variables ####
  # Store variables to increase readability of conditions
  #from healthiar
  using_impact_from_healthiar <-
    !is.null(output_attribute) & is.null(impact)



  # Using compare() before monetize()
  is_compare <-
    "input_args_scen_1" %in% names(output_attribute$health_detailed$input_args)

  if(is_compare){

    approach_comparison <-
      unique(output_attribute$health_detailed$input_args$approach_comparison)

  } else {
    approach_comparison <- "no_comparison"
  }


  # is_lifetable only can exist if output_attribute is provided
  # and then it has to be checked of is_lifetable is TRUE or FALSE

  if (!is.null(output_attribute)) {

    input_table <- output_attribute[["health_detailed"]][["input_table"]]

    # If after attribute_x(), then input table is a tibble
    if (!is_compare) {
      is_lifetable <- unique(input_table$is_lifetable)

    # If after compare(), input table is a list
    } else if (approach_comparison %in% c("delta", "pif")) {

        # When comparing, two input tables (one per scenario)

        is_lifetable <- unique(input_table[["input_table_scen_1"]]$is_lifetable)

      } else { # If no_comparison

        is_lifetable <- unique(input_table$is_lifetable)
      }

  } else {
    is_lifetable <- FALSE
    }


  is_not_lifetable <- ! is_lifetable


  # With and without lifetable
  using_impact_from_healthiar_with_lifetable <-
    using_impact_from_healthiar & is_lifetable
  using_impact_from_healthiar_without_lifetable <-
    using_impact_from_healthiar & is_not_lifetable


  # Impact from user input
  using_impact_from_user <- !using_impact_from_healthiar
  # Pay attention: one is vector (multiple values) and the other value (single value)
  using_impact_vector_from_user <- using_impact_from_user & length(impact)>1
  using_impact_value_from_user <- using_impact_from_user & !using_impact_vector_from_user


  # Definition of calculation pathways
  # In the case of no life table and single value, only the monetized value of the last year is taken
  taking_last_discounted_year <-
    using_impact_from_healthiar_without_lifetable | using_impact_value_from_user
  # In the case of life table or multiple impact values entered, results must be summed
  summing_across_years <-
    using_impact_vector_from_user | using_impact_from_healthiar_with_lifetable



  # If a vector is entered in impact
  # The discount years are already defined by the length of the vector
  # Users do not need to enter it.
  if(using_impact_vector_from_user){
    n_years <- length(impact)-1
  }

  # Validate input data ####

  ## Error if value lower than 0 ####
  # The local values are used (and not input_args$value)
  # because n_years may have been overwritten above
  validate_args(
    args = list(valuation = valuation,
                      n_years = n_years),
    arg_names = c("valuation", "n_years"),
    is_valid = function(x){x >= 0},
    message = "{arg} must be higher than 0.")

  ## Error if value higher than 1 and lower than 0 ####
  validate_args(
    args = list(discount_rate = discount_rate,
                      inflation_rate = inflation_rate),
    arg_names = c("discount_rate", "inflation_rate"),
    is_valid = function(x){x >= 0 & x <= 1},
    message = "{arg} must be higher than 0 and lower than 1.")



  ## Error if values for both impact and output_attribute are passed ####

  if(!is.null(impact) && !is.null(output_attribute)){
    stop(paste0("Enter a value for impact or for output_attribute but not both."),
         call. = FALSE)
  }

  ## Error if vector in valuation, discount_rate or discount_shape with impact ####
  # Vectors are parallel to the arguments of the attribute function,
  # so they need output_attribute.
  # With impact, a vector would be silently applied per year instead
  validate_args(
    args = list(valuation = valuation,
                discount_rate = discount_rate,
                discount_shape = discount_shape),
    arg_names = c("valuation", "discount_rate", "discount_shape"),
    is_valid = function(x){is.null(impact) || length(x) == 1},
    message = paste0("{arg} must be one single value if impact is entered. ",
                     "Vectors are only possible with output_attribute."))

  ## Error if no right category is passed passed ####
  # Here input_args$value (and not the local value) is enough
  # because discount_shape is not overwritten above
  validate_args(
    args = input_args$value,
    arg_names = "discount_shape",
    is_valid = function(x){
      x %in% c("exponential", "hyperbolic_harvey_1986", "hyperbolic_mazur_1987")},
    message =
      paste0("Please, check spelling. {arg} must have one of this values: ",
                   "exponential, hyperbolic_harvey_1986, hyperbolic_mazur_1987."))

  ## Error if different year of analysis in life table approach ####

  # if different year of analysis in scen_1 and scen_2


  if(is_compare){

    # Store values of scenarios
    arg_values_scen_1 <- output_attribute$health_detailed$input_args$input_args_scen_1$value
    arg_values_scen_2 <- output_attribute$health_detailed$input_args$input_args_scen_2$value


    error_if_different_baseline <- function(var){
      # If year of analysis are different
      # var and not v: the body read the loop variable of the calling loops
      # from the enclosing environment instead of its own argument
      if(!identical(arg_values_scen_1[var], arg_values_scen_2[var])){

        # Error because monetize() aims to monetize health impacts from interventions
        # and health impacts from different years cannot be attributed to the intervention

        stop(
          paste0("Please, enter the same ", var ,
                       " in both scenarios of the healthiar function compare. ",
                       "Otherwise, the monetization cannot be attributed to an intervention."),
          call. = FALSE)
      }
    }

    for(v in c("bhd_central", "bhd_lower", "bhd_upper")){

      error_if_different_baseline(var = v)

    }

    if(is_lifetable){

      for(v in c("year_of_analysis")){

        error_if_different_baseline(var = v)

      }
    }
  }



  #### error_if_info_with_incompatible_length ####

  if(! is.null(info) &&
     ! is.null(impact)){

    if(is.data.frame(info)){
      length_info <- nrow(info)
    } else if (is.vector(info)){
      length_info <- length(info)
    }

    if( !length_info == length(impact) && !length_info == 1){
      stop(
        paste0("The info vector or data frame columns must have a length of 1 or the same length as impact."),
        call. = FALSE
      )
    }
  }




  ## Warning if user pass n_years with impact ####

  # Then the value will be ignored and the length of impact will be used as n_years

  if( ! is.null(input_args$value$n_years)  &&
     length(impact) > 1 &&
     !is.null(impact)){
    warning(
      paste0("n_years is aimed for output_attribute (excluding life table)",
      " and for impact (excluding vector form).",
      " Therefore n_years is ignored here and the length of the vector impact is used instead."),
      call. = FALSE)
  }

  ## Warning if user pass n_years with impact ####

  # Then the value will be ignored and the length of impact will be used as n_years



  if( ! is.null(input_args$value$n_years) &&
     is_lifetable){
    warning(
      paste0("n_years is aimed for any output_attribute",
                   " and for impact with single value (no vector).",
                   " Therefore n_years is ignored here and the length life table is used instead."),
      call. = FALSE)
  }




  ## Warning if no value for n_years, but discount_rate####

  # Then discount values are ignored because no discount is happening (by default `n_years = 0`)
  # discount_shape has a default value, so it is never NULL
  if(is.null(n_years) &&
     any(!is.null(discount_rate))&&
     # Exclude life table because the n_years are calculated based on life table
     !is_lifetable){
    warning(
      paste0("You entered some value in discount_rate,",
                   " but n_years is 0 (default value).",
                   " Therefore no discount is applied."),
      call. = FALSE)
  }






  # Values by row ####
  # valuation, discount_rate and discount_shape can be entered as vectors
  # parallel to the arguments of the attribute function (e.g. one valuation per
  # exposure-outcome pair). Then all pairs and geographic units are
  # monetized in one single call.
  # They are attached to the results by the dimensions that identify the rows
  # of the main results, i.e. the larger geographic unit and main_results_by.
  # Since monetization is linear in the impact, this gives the same as
  # monetizing each row separately.
  # real_growth_rate can also be entered as a vector by row
  # (growth comes from income growth, which differs by country and region),
  # but a vector in real_growth_rate can also contain year-specific rates.
  # The vector refers to rows if the attribute function contains
  # more than one assessment (geographic unit or dimension entered in main_results_by)
  # and to years if it contains one single assessment
  if(!is.null(output_attribute)){
    if(is_compare){
      input_args_attribute <- arg_values_scen_1
    } else {
      input_args_attribute <- output_attribute$health_detailed$input_args$value
    }
  }

  # Outputs of e.g. multiexpose() or daly() store the outputs they combine
  # and not the arguments of the attribute function
  # (exp_central is always entered in the attribute functions)
  has_args_attribute <-
    !is.null(output_attribute) &&
    !is.null(input_args_attribute$exp_central)

  # NULL if there are no arguments of the attribute function
  # (main_results_by is also used to select the columns of monetization_main)
  main_results_by <- NULL

  if(has_args_attribute){

    # The user enters the column names of info without prefix,
    # while add_info() adds it (same as in get_output())
    main_results_by <- input_args_attribute$main_results_by
    info_names <- names(input_args_attribute$info)

    if(!is.null(main_results_by) && !is.null(info_names)){
      main_results_by <-
        purrr::map_chr(
          main_results_by,
          ~ if (.x %in% info_names) {paste0("info_", .x)} else {.x})
    }

    if(!is.null(input_args_attribute$geo_id_macro)){
      larger_geo_id <- "geo_id_macro"
    } else {
      larger_geo_id <- "geo_id_micro"
    }

    value_by_row_keys <- unique(c(larger_geo_id, main_results_by))

    # Rows of the attribute function (without values) to count the assessments
    rows_attribute <-
      tibble::tibble(
        geo_id_micro = input_args_attribute$geo_id_micro,
        geo_id_macro = input_args_attribute$geo_id_macro,
        sex = input_args_attribute$sex,
        age_group = input_args_attribute$age_group) |>
      add_info(info = input_args_attribute$info)

    # Columns that are not entered (e.g. exp_category) cannot be keys
    value_by_row_keys <- intersect(value_by_row_keys, names(rows_attribute))

    # Without keys (no geo_id and no main_results_by entered)
    # the attribute function contains one single assessment
    if (length(value_by_row_keys) == 0) {
      n_assessments <- 1
    } else {
      n_assessments <-
        rows_attribute |>
        dplyr::distinct(dplyr::across(dplyr::all_of(value_by_row_keys))) |>
        nrow()
    }

    # If one single assessment, a vector by row contains the same value in all rows.
    # It is reduced to this single value. Otherwise it would be read
    # as year-specific rates and shown as text in the results.
    # This is also correct if the user meant constant year-specific rates
    if(n_assessments == 1 &&
       length(real_growth_rate) > 1 &&
       length(unique(real_growth_rate)) == 1){
      real_growth_rate <- unique(real_growth_rate)
    }
  }

  is_real_growth_rate_by_row <-
    has_args_attribute &&
    length(real_growth_rate) > 1 &&
    n_assessments > 1

  is_value_by_row <-
    !is.null(output_attribute) &&
    (length(valuation) > 1 ||
       length(discount_rate) > 1 ||
       length(discount_shape) > 1 ||
       is_real_growth_rate_by_row)

  if(is_value_by_row){

    ## Error if no arguments of the attribute function ####
    # Without them, the values cannot be attached to the right rows
    if(!has_args_attribute){
      stop(
        paste0("valuation, discount_rate and discount_shape can only be entered ",
               "as vectors if output_attribute comes from attribute_health(), ",
               "attribute_lifetable() or compare(). ",
               "Otherwise, enter one single value."),
        call. = FALSE)
    }

    # Year-specific rates are not by row (see above)
    real_growth_rate_by_row <-
      if(is_real_growth_rate_by_row) real_growth_rate else NULL

    ## Error if incompatible length ####
    # The values must be parallel to the arguments of the attribute function,
    # i.e. all lengths must be 1 or one common length.
    # Otherwise tibble() below stops with a message that does not refer to
    # the arguments of monetize().
    # A common mistake is to enter one value per pair instead of
    # one value per row of the attribute function
    value_lengths <-
      lengths(list(valuation = valuation,
                   discount_rate = discount_rate,
                   discount_shape = discount_shape,
                   real_growth_rate = real_growth_rate_by_row))

    id_lengths <-
      c(lengths(list(input_args_attribute$geo_id_micro,
                     input_args_attribute$geo_id_macro,
                     input_args_attribute$sex,
                     input_args_attribute$age_group)),
        # NROW() because info can be a vector or a data frame
        NROW(input_args_attribute$info))

    all_lengths <- c(value_lengths, id_lengths)

    has_incompatible_length <-
      length(unique(all_lengths[all_lengths > 1])) > 1

    if(has_incompatible_length){
      stop(
        paste0("valuation, discount_rate, discount_shape and real_growth_rate ",
               "must have a length of 1 ",
               "or the same length as the arguments of the attribute function."),
        call. = FALSE)
    }

    value_by_row <-
      tibble::tibble(
        geo_id_micro = input_args_attribute$geo_id_micro,
        geo_id_macro = input_args_attribute$geo_id_macro,
        sex = input_args_attribute$sex,
        age_group = input_args_attribute$age_group,
        valuation = valuation,
        discount_rate = discount_rate,
        discount_shape = discount_shape,
        real_growth_rate = real_growth_rate_by_row) |>
      add_info(info = input_args_attribute$info) |>
      dplyr::select(dplyr::all_of(value_by_row_keys),
                    dplyr::any_of(c("valuation", "discount_rate",
                                    "discount_shape", "real_growth_rate"))) |>
      # The ids are character in the results (e.g. geo_id_micro = 1 becomes "1")
      # while the info columns keep the type entered by the user (e.g. integer year)
      dplyr::mutate(
        dplyr::across(
          dplyr::any_of(c("geo_id_micro", "geo_id_macro", "sex", "age_group")),
          as.character)) |>
      dplyr::distinct()

    ## Error if more than one value per row of the main results ####
    # Without keys (one single assessment), value_by_row must have one single row
    if (length(value_by_row_keys) == 0) {
      has_multiple_values_by_row <- nrow(value_by_row) > 1
    } else {
      has_multiple_values_by_row <- anyDuplicated(value_by_row[value_by_row_keys]) > 0
    }

    if(has_multiple_values_by_row){
      stop(
        paste0("valuation, discount_rate, discount_shape and real_growth_rate ",
               "must have one single value ",
               "per geographic unit and dimension entered in main_results_by."),
        call. = FALSE)
    }
  }


  # Monetize ####

  ## Create function add_monetized_impact() ###############
  # To be used below

  add_monetized_impact  <-
    function(df,
             valuation,
             discount_rate,
             n_years,
             discount_shape,
             inflation_rate,
             real_growth_rate,
             info = NULL) {

      # Define discount years
      if(is.null(n_years)){
        n_years_vector <- 0
      } else {
        n_years_vector <- 0:n_years}

      # Year-specific rates are entered as vector,
      # but the table stores one single value per row and assessment.
      # Therefore the year-specific rates are collapsed into one string
      collapse_if_year_specific <-
        function(rate){
          if(length(rate) > 1) toString(rate) else rate
        }

      # Values by row are joined to the rows they belong to
      # Otherwise one single value for all rows
      if(is_value_by_row){
        # Without keys (one single assessment), value_by_row has one single row
        # (see error above) that applies to all rows of the results
        if (length(value_by_row_keys) == 0) {
          df_with_input <- dplyr::cross_join(df, value_by_row)
        } else {
          df_with_input <-
            dplyr::left_join(
              df,
              value_by_row,
              by = value_by_row_keys)
        }

        ## Error if rows without value ####
        # A row of the results without match in value_by_row would get NA
        # in valuation and therefore in monetized_impact without any warning
        # (e.g. if the results were modified after the attribute function).
        # valuation and not discount_rate or discount_shape
        # because valuation is always entered
        rows_without_value <-
          df_with_input |>
          dplyr::filter(is.na(valuation)) |>
          dplyr::distinct(dplyr::across(dplyr::all_of(value_by_row_keys)))

        if(nrow(rows_without_value) > 0){
          stop(
            paste0("valuation, discount_rate, discount_shape and real_growth_rate could not be ",
                   "assigned to these rows of the results (",
                   toString(value_by_row_keys), "): ",
                   toString(purrr::pmap_chr(rows_without_value, paste)), ". ",
                   "Please enter output_attribute as obtained from ",
                   "the attribute function."),
            call. = FALSE)
        }
      } else {
        df_with_input <- 
          dplyr::mutate(df,
            valuation = valuation,
            discount_rate = discount_rate,
            discount_shape = discount_shape)
      }

      df_with_input <-
        df_with_input |>
        # Add columns for input data in the table
        dplyr::mutate(n_years = n_years,
                      inflation_rate =
                        collapse_if_year_specific(inflation_rate)) |>
        # Add info
        add_info(info = info)

      # real_growth_rate by row is already joined above
      if(!is_real_growth_rate_by_row){
        df_with_input <-
          dplyr::mutate(df_with_input,
            real_growth_rate = collapse_if_year_specific(real_growth_rate))
      }


      # Add year
      if(summing_across_years){
        # If lifetable or
        # if impact is inserted as vector to refer to different monetized impacts by year
        # (case of real costs, not applicable for nominal)

        df_by_year <-  df_with_input
        df_by_year$year <-
          rep(n_years_vector, len = nrow(df_with_input))

      } else if(taking_last_discounted_year){
        df_by_year <-
          # Split by year
          dplyr::cross_join(x = tibble::tibble(year = n_years_vector),
                            y = df_with_input)
      }


      # Adjust for inflation (deflate): Convert nominal values back to real
      # We only apply the deflator if the user wants a "Real" present value
      # i.e. if the user entered a value in inflation_rate
      # (get_inflation_factor() returns 1 if inflation_rate is NULL)
      #
      # Adjust for real_growth
      # These two factors are calculated here and not in dplyr::mutate() below
      # because the table contains columns with the same names as the arguments
      # (inflation_rate and real_growth_rate) but with the collapsed values,
      # which would mask the arguments inside dplyr::mutate()
      deflator_factor <-
        get_inflation_factor(n_years = df_by_year$year,
                             inflation_rate = inflation_rate,
                             is_deflation = TRUE)

      if(is_real_growth_rate_by_row){
        # One rate per row (constant over the years), as for discount_rate.
        # Not get_inflation_factor() because it would read the column
        # as year-specific rates
        real_growth_factor <-
          (1 + df_by_year$real_growth_rate) ^ df_by_year$year
      } else {
        real_growth_factor <-
          get_inflation_factor(n_years = df_by_year$year,
                               inflation_rate = real_growth_rate,
                               is_deflation = FALSE)
      }


      df_by_year <-
        df_by_year |>
        dplyr::mutate(
          # Discount: Apply time preference
          discount_factor = get_discount_factor(
            discount_rate = if(is.null(discount_rate)) 0 else discount_rate,
            n_years = year,
            discount_shape = discount_shape
          ),

          deflator_factor = deflator_factor,

          real_growth_factor = real_growth_factor,

          # 4. Final Calculation
          monetized_impact = impact * valuation * discount_factor * deflator_factor * real_growth_factor,

          monetized_impact_unadjusted = impact * valuation,
          .after = impact
        )



      # If taking last discounted year ####
      if(taking_last_discounted_year){
        df_relevant <-
          df_by_year|>
          # Keep only the last year
          dplyr::filter(year == max(year)) |>
          # Remove the variable discount year because it is not anymore relevant
          # (not by-year results)
          dplyr::select(-year)

        # If summing across discounted years ####
      }else if(summing_across_years){

        grouping_variables <-
          df_by_year |>
          dplyr::select(-dplyr::any_of(c("year")),
                        -dplyr::contains("_factor"),
                        -dplyr::contains("impact")) |>
          names()

        df_relevant <-
          df_by_year |>
          dplyr::summarize(
            .by = dplyr::any_of(grouping_variables),
            dplyr::across(dplyr::contains("impact"), sum)
          )
      }

      monetization_main <-
        df_relevant |>
        # Round monetized impacts
        dplyr::mutate(
          monetized_impact_rounded = round(monetized_impact),
          .after = monetized_impact)

      ##### Output ####
      monetization <-
        list(
          monetization_main = monetization_main,
          monetization_detailed = list(results_by_year = df_by_year)
        )

      return(monetization)

    }


  #* IF OUTPUT of attribute ####

  if(using_impact_from_healthiar){

    ##** IF LIFE TABLE method for the health assessment #######

    # If life table.
    if(is_lifetable){

      health_outcome <-
        output_attribute[["health_detailed"]][["input_args"]][["value"]]$health_outcome

      # Store the original data (they refer to health)
      output_health <- output_attribute

      # Obtain n_years
      # Ignore user defined n_years
      # Here the difference between year of analysis and
      # last year of mortality data is to be used
      impact_detailed <- output_health[["health_detailed"]][["results_by_year"]] |>
        dplyr::mutate(
        # Convert year to numeric
        year = as.numeric(year))

      # Extract year of analysis
      # If monetizing after compare(), then take year_of_analysis_scen_1
      # year_of_analysis must be the same in scen_1 and scen_2 to be able to monetize
      # See validation above

      if(approach_comparison == "delta"){

          year_of_analysis <- unique(impact_detailed$year_of_analysis_scen_1)

        #If monetizing after attribute, then just take the value
      } else { #If pif or no_comparison
        year_of_analysis <- unique(impact_detailed$year_of_analysis)
      }


      n_years <- max(impact_detailed$year) - year_of_analysis


      impact_detailed  <-
        add_monetized_impact(
          df = impact_detailed,
          discount_rate = discount_rate,
          n_years = n_years,
          discount_shape = discount_shape,
          inflation_rate = inflation_rate,
          valuation = valuation,
          real_growth_rate = real_growth_rate)[["monetization_main"]]


      impact_detailed <- impact_detailed |>
        # Round results
        dplyr::mutate(
          # Round impacts and monetized impacts
          impact_rounded = round(impact),
          monetized_impact_rounded = round(monetized_impact))


      # Calculate impact per 100K inhab.

      if("population" %in% colnames(impact_detailed)){
        impact_detailed <-
          impact_detailed |>
          dplyr::mutate(
            impact_per_100k_inhab = (impact / population) *1E5
          )
      }

      # Get the main and detailed output by aggregating and/or filtering cases (rows)
      # input_args are passed so that get_output() keeps main_results_by
      # (e.g. exposure-outcome pairs) apart instead of adding them up
      output_monetization <-
        get_output(input_args = output_health[["health_detailed"]][["input_args"]],
                   results_raw = impact_detailed) |>
        # Rename the list elements (not anymore health but health including monetization)
        stats::setNames(c("monetization_main", "monetization_detailed"))

      # Keep only the main detailed data frame (raw) for monetization
      output_monetization[["monetization_detailed"]] <-
        output_monetization[["monetization_detailed"]][["results_raw"]]

      # Add the list elements health_main and health_detailed
      output_monetization <-
        c(output_health,
          output_monetization)

    }else if (is_not_lifetable){

      ##** IF WITHOUT LIFE TABLE #######

      # Monetize impacts using health main
      output_monetization_health_main <-
        add_monetized_impact(df = output_attribute[["health_main"]],
                             valuation = valuation,
                             discount_rate = discount_rate,
                             n_years = n_years,
                             discount_shape = discount_shape,
                             inflation_rate = inflation_rate,
                             real_growth_rate = real_growth_rate)

      # Put together health and monetization output
      output_monetization <-
        c(output_attribute, output_monetization_health_main)


      #Detailed results showing all the details of the health results
      output_monetization[["monetization_detailed"]][["health_raw"]]<-
        add_monetized_impact(df = output_attribute[["health_detailed"]][["results_raw"]],
                             valuation = valuation,
                             discount_rate = discount_rate,
                             n_years = n_years,
                             discount_shape = discount_shape,
                             inflation_rate = inflation_rate,
                             real_growth_rate = real_growth_rate)[["monetization_main"]]
    }


    # For both with and without life table
    # Identify the relevant columns for monetization that are in the output
    relevant_columns <-
      c("info", "geo_id_micro", "geo_id_macro",
        # The dimensions entered in main_results_by (e.g. sex or age_group)
        # define the rows too
        main_results_by,
        "impact",
        "discount_rate", "discount_shape", "inflation_rate", "n_years",
        "real_growth_rate",
        "valuation",
        paste0("monetized_impact", c("", "_unadjusted", "_rounded")))

    # Keep only relevant columns for monetization
    output_monetization[["monetization_main"]] <-
      output_monetization[["monetization_main"]] |>
      dplyr::select(
        # The columns containing "_ci" are the uncertainties that define the rows
        dplyr::contains("_ci"),
        # The columns containing "info" can identify subgroups or
        # exposure-outcome pairs, so they also define the rows.
        # contains("info") and not any_of("info") because add_info() calls them
        # info_<name entered by the user> if the user entered a data frame
        dplyr::contains("info"),
        # Use any_of() instead of all_of() because depending on the calculation pathway
        # there might not be any of the relevant_columns
        dplyr::any_of(relevant_columns))


    #* IF USER INPUT ####

    # If the user only provide a number of the impact (not based on output of attribute)
    # No life table approach when user is entering the health impacts
    # because we cannot access the life table calculation to discount by year
    }else if(using_impact_from_user){

      output_monetization <-
        add_monetized_impact(
          df = tibble::tibble(impact = impact),
          valuation = valuation,
          discount_rate = discount_rate,
          n_years = n_years,
          discount_shape = discount_shape,
          inflation_rate = inflation_rate,
          real_growth_rate = real_growth_rate,
          info = info)

  }


  return(output_monetization)

}
