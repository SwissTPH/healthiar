#' Attributabe health impact to an environmental stressor

# DESCRIPTION ##################################################################
#' @description
#' This INTERNAL function calculates the health impacts, mortality or morbidity, of an environmental stressor using a single value for baseline heath data, i.e. without life table.

# ARGUMENTS ####################################################################
# RR & AR
#' @param approach_risk
#' \code{String value} specifying the \strong{risk method}. Options: \code{"relative_risk"} (default) or \code{"absolute_risk"}.

#' @param exp_central,exp_lower,exp_upper
#' \code{Numeric value} or \code{numeric vector} specifying the \strong{exposure level(s)} to the environmental stressor and (optionally) the corresponding lower and upper bound of the 95\% confidence interval. See Details for more info.

#' @param cutoff_central,cutoff_lower,cutoff_upper
#' \code{Numeric value} specifying the \strong{exposure cut-off value}, i.e. the exposure level below which no health impacts are quantified, and (optionally) the corresponding lower and upper 95\% confidence interval bounds. Default: 0, or same value as \code{threshold}, if it is entered. If \code{cutoff} is higher than \code{threshold}, the exposure-response function is truncated at the cut-off value. Expressed in the same unit as the exposure. See the vignette chapter \emph{Cut-off vs. threshold}.

#' @param threshold
#' \code{Numeric value} specifying the \strong{effect threshold}, i.e. the exposure level from which the exposure-response function starts to show an effect. It is the anchor of the curve and is therefore subtracted from the exposure. Default: same value as the cut-off. Expressed in the same unit as the exposure. See the vignette chapter \emph{Cut-off vs. threshold}.

#' @param pop_exp
#' \code{Numeric vector} specifying the absolute size of the \strong{population(s) exposed} to each exposure category. See Details for more info. \emph{Only applicable in AR pathways; always required.}

#' @param erf_eq_central,erf_eq_lower,erf_eq_upper
#' \code{String} or \code{function} specifying the \strong{exposure-response function} and (optionally) the corresponding lower and upper 95\% confidence interval functions. See Details for more info. \emph{Required in AR pathways; in RR pathways required only if \code{rr_...} argument(s) not specified.}

# RR only
#' @param rr_central,rr_lower,rr_upper
#' \code{Numeric value} specifying the \strong{central relative risk} estimate and (optionally) the corresponding lower and upper 95\% confidence interval bounds. \emph{Only applicable in RR pathways; not required if \code{erf_eq_...} argument(s) already specified.}

#' @param rr_increment
#' \code{Numeric value} specifying the \strong{exposure increment} for which the provided relative risk is valid. See Details for more info. \emph{Only applicable in RR pathways; not required if \code{erf_eq_...} argument(s) already specified.}

#' @param erf_shape
#' \code{String value} specifying the \strong{exposure-response function shape} to be assumed. Options (no default): \code{"linear"}, \code{log_linear}", \code{"linear_log"}, \code{"log_log"}. Input exposure values must be expressed in same unit as the increment of the relative risk. The re-scale of the relative risk is unbounded above and users are responsible for the plausible range. \emph{Only applicable in RR pathways; not required if \code{erf_eq_...} argument(s) already specified.}

#' @param bhd_central,bhd_lower,bhd_upper
#' \code{Numeric value} or \code{numeric vector} providing the \strong{baseline health data} of the health outcome of interest in the study population and (optionally) the corresponding lower bound and the upper 95\% confidence interval bounds. See Details for more info. \emph{Only applicable in RR pathways; always required.}

#' @param prop_pop_exp
#' \code{Numeric value} or \code{numeric vector} specifying the \strong{population fraction(s) exposed} for each exposure (category), i.e. the proportion of the \strong{total} population that falls in each exposure category. Default: 1. The fractions do not have to add up to 1: the part of the population that they do not cover is treated as unexposed, i.e. it gets the relative risk of the reference level. E.g, in air pollution assessments everybody is usually exposed and the fractions add up to 1, whereas in noise assessments they typically add up to less than 1, because exposure is only reported above a given level. Accordingly, \code{bhd_...} must always refer to the total population. See Details for more info. \emph{Only applicable in RR pathways.}

# ITERATION (OPTIONAL)
#' @param geo_id_micro,geo_id_macro
#' \code{Numeric vector} or \code{string vector} providing \strong{unique IDs of the geographic area} considered in the assessment (\code{geo_id_micro}) and (optionally) providing higher-level IDs (\code{geo_id_macro}) to aggregate the geographic areas at. See Details for more info. \emph{Only applicable in assessments with multiple geographic units.}

#' @param age_group
#' \code{Numeric vector} or \code{string vector} providing the \strong{age groups} considered in the assessment. In case of use in \code{attribute_lifetable)()}, it must be a \code{numeric} and contain single year age groups. See Details for more info. \emph{Optional argument for \code{attribute_health()}; needed for \code{attribute_lifetable()}.}

#' @param sex
#' \code{Numeric vector} or \code{string vector} specifying the \strong{sex} of the groups considered in the assessment.\emph{Optional argument.}

# META (OPTIONAL)
#' @param info
#' \code{String}, \code{data frame} or \code{tibble} providing \strong{information about the assessment}. This will be added to the results table as column(s) keeping the name(s) that you entered with the prefix \code{info_} (e.g. a column \code{education} becomes \code{info_education}) if a \code{data frame} is entered, or as one single column called \code{info} if a vector is entered. Different values define \strong{sub-groups} (e.g. education levels or exposure-outcome pairs), which are assessed separately and summed in the main results unless named in \code{main_results_by}. Values that only differ by age or sex (e.g. age bands) do not define additional sub-groups. \emph{Optional argument.}

#' @param main_results_by
#' \code{Character vector} naming the \strong{dimensions that the main results are reported by}, i.e. the dimensions whose impacts must never be added together, e.g. different exposure-outcome pairs. By default all dimensions except the geographic units and the uncertainty (\code{_ci}) columns are summed in the main results. Names entered here are kept as separate rows instead. Options: the columns of \code{info} (named as you named them, or \code{"info"} if you entered a vector instead of a data frame), \code{"sex"}, \code{"age_group"}, \code{"exp_category"}, \code{"geo_id_micro"}, \code{"geo_id_macro"} and, in \code{attribute_lifetable()}, \code{"year"}. Note that this argument does not create the \code{results_by_...} tables of the detailed output, which are available anyway: it determines which dimensions survive in \code{health_main} and in all of them. See the vignette chapter \emph{Multiple exposure-outcome pairs}. \emph{Optional argument.}

#' @param population
#' \code{Numeric vector} \strong{\code{For attribute_lifetable()}}, it is an \emph{obligatory argument} specifying the \strong{mid-year populations} per age (i.e. age group size = 1 year) for the (first) year of analysis.
#' \strong{\code{For attribute_health()}} it is an \emph{optional argument} which specifies the \strong{population used to calculate attributable impacts rate} per 100 000 population. See Details for more info.

# YLD (OPTIONAL)
#' @param dw_central,dw_lower,dw_upper
#' \code{Numeric value} or \code{numeric vector} providing the \strong{disability weight} associated with the morbidity health outcome of interest and (optionally) the corresponding lower bound and the upper 95\% confidence interval bounds. \emph{Only applicable in assessments of YLD (years lived with disability).}

#' @param duration_central,duration_lower,duration_upper
#' \code{Numeric value} or \code{numeric vector} providing the \strong{duration} associated with the morbidity health outcome of interest in years and (optionally) the corresponding lower and upper bounds of the 95\% confidence interval. Required if \code{dw_central} is entered. See Details for more info. \emph{Only applicable in assessments of YLD (years lived with disability).}

# Life table parameters
#' @param health_outcome
#' \code{String} specifying the desired result of the life table assessment. Options: \code{"deaths"} (premature deaths), \code{"yll"} (years of life lost).

#' @param min_age,max_age
#' \code{Numeric value} specifying the minimum and maximum age for which the exposure will affect the exposed population, respectively. See Details for more info.

#' @param approach_exposure
#' \code{String} specifying whether exposure is constant or only in one year. Options: \code{"single_year"} (default), \code{"constant"}.

#' @param approach_newborns
#' \code{String} specifying whether newborns are to be considered in the years after the year of analysis or not. Options: \code{"without_newborns"} (default), \code{"with_newborns"}. See Details for more info.

#' @param year_of_analysis
#' \code{Numeric value} providing the first with exposure to the environmental stressor.

#' @param time_horizon
#' \code{Numeric value} specifying the time horizon (number of years) for which the attributable YLL or premature deaths are to be considered. See Details for more info. \emph{Optional argument.}

#' @param is_lifetable
#' \code{Boolean} INTERNAL argument specifying if the life table approach is applied (TRUE) or not (FALSE)
#' 
#' @param fraction_lived \code{Numeric vector} Numeric vector or \code{single numeric scalar} referring to the average 
#' fraction of the age interval lived by individuals who die within that interval. Default is 0.5.

# VALUE ########################################################################
#' @returns
#' This function returns a \code{list} containing:
#' @returns
#' 1) \code{health_main} (\code{tibble}) containing the main results;
#' \itemize{
#'  \item \code{impact} (\code{numeric} column) attributable health burden/impact
#'  \item \code{pop_fraction} (\code{numeric} column) population attributable fraction; only applicable in relative risk assessments
#'  \item And many more
#' }
#' @returns
#' 2) \code{health_detailed} (\code{list}) containing detailed (and interim) results.
#' \itemize{
#'  \item \code{input_args} (\code{list}) containing all the argument inputs used in the background
#'  \item \code{input_table} (\code{tibble}) containing the inputs after preparation
#'  \item \code{results_raw} (\code{tibble}) containing results for all combinations of input (geo units, uncertainty, age and sex specific data...)
#'  \item \code{results_by_...} (\code{tibble}) containing results stratified by each geographic unit, age or sex.
#' }
#' @returns
#' Collapsed columns: if a row of the results merges several values of a column (e.g. the exposure categories of an exposure distribution or the age groups summed in \code{health_main}), the column is \code{NA} in that row and its values are pasted as text in a new column \code{<column name>_collapsed}, e.g. \code{exp = NA} and \code{exp_collapsed = "8, 9, 10"}. Here \code{NA} means "several values" and not "missing value". In this way each column keeps its type and the results of different assessments can be combined (e.g. with \code{dplyr::bind_rows()}).

#' @author Alberto Castro & Axel Luyten

#' @keywords internal



attribute_master <-
  function(
    # RR & AR
    approach_risk = NULL,
    exp_central, exp_lower = NULL, exp_upper = NULL,
    cutoff_central = NULL, cutoff_lower = NULL, cutoff_upper = NULL,
    threshold = NULL,
    pop_exp = NULL,
    erf_eq_central = NULL, erf_eq_lower = NULL, erf_eq_upper = NULL,
    # RR ONLY
    rr_central = NULL, rr_lower = NULL, rr_upper = NULL,
    rr_increment = NULL,
    erf_shape = NULL,
    bhd_central = NULL, bhd_lower = NULL, bhd_upper = NULL,
    prop_pop_exp = NULL,
    # ITERATION (OPTIONAL)
    geo_id_micro = NULL, geo_id_macro = NULL,
    age_group = NULL,
    sex = NULL,
    # META (OPTIONAL)
    population = NULL,
    info = NULL,
    main_results_by = NULL,
    # YLD
    dw_central = NULL, dw_lower = NULL, dw_upper = NULL,
    duration_central = NULL, duration_lower = NULL, duration_upper = NULL,
    # LIFE TABLE
    is_lifetable = NULL,
    health_outcome = NULL,
    min_age = NULL, max_age = NULL,
    approach_newborns = NULL,
    approach_exposure = NULL,
    year_of_analysis = NULL,
    time_horizon = NULL,
    fraction_lived = NULL,
    # INTERNAL ARGUMENTS
    input_args = NULL){



    # geo_id_micro is the unit that the impacts are calculated and summed by
    # (e.g. results_by_geo_id_micro, summarize_uncertainty(), monetize()),
    # so it is needed even if the user does not enter it (one single geo unit).
    # sex and age_group are not needed: if not entered, their columns are not created
    if (is.null(input_args$value$geo_id_micro)) {
      input_args$value$geo_id_micro <- "unspecified"
    }

    # Check input data
   validate_input_attribute(
     input_args = input_args,
     is_lifetable = is_lifetable)


    # Compile input data
    input_table <-
      compile_input(
        input_args = input_args,
        is_lifetable = is_lifetable)

    # Calculate the health impacts for each case (uncertainty, category, geo area...)
    results <-
      get_impact(
        input_table = input_table,
        pop_fraction_type = "paf")

    # Get the main and detailed output by aggregating and/or filtering cases (rows)
    output <-
      get_output(
        input_args = input_args,
        input_table = input_table,
        intermediate_calculations = results$intermediate_calculations,
        results_raw = results$results_raw)

    return(output)
  }
