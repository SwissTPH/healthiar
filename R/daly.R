#' Attributable disability-adjusted life years
#'
# DESCRIPTION ##################################################################
#' @description
#' This function quantifies the attributable disability-adjusted life years (DALY)
#' by summing the two DALY components:
#' years of life lost (YLL) and years lived with disability (YLD).
#'
# ARGUMENTS ####################################################################
#' @param output_attribute_yll,output_attribute_yld \code{variable} containing YLL or YLD results of a \code{attribute_...()} function call, respectively. Alternatively, the outputs of \code{compare()} with YLL and YLD, respectively, to obtain the difference in DALY between two scenarios.
#'
# DETAILS ######################################################################
#' @details
#'
#' \strong{Methodology}
#'
#' This function sums the years of life lost (YLL) and years lived with disability (YLD)
#' to obtain the disability-adjusted lost years (DALY) \insertCite{GBD2020_tl}{healthiar}.
#'
#' Detailed information about the methodology (including equations)
#' is available in the package vignette.
#' More specifically, see chapters:
#' \itemize{
#'  \item \href{https://swisstph.github.io/healthiar/articles/intro_to_healthiar.html#daly}{DALY}}
#'
# VALUE ########################################################################
#' @returns
#' This function returns a \code{list} containing:
#'
#' 1) \code{health_main} (\code{tibble}) containing the main results;
#' \itemize{
#'  \item \code{impact} (\code{numeric} column) attributable health burden/impact in DALY
#'  \item \code{impact_yld} (\code{numeric} column) attributable health burden/impact in YLD
#'  \item \code{impact_yll} (\code{numeric} column) attributable health burden/impact in YLL
#'  \item \code{dw} (\code{numeric} column) disability weight used for YLD calculation
#'  \item And many more
#'  }
#'
#' 2) \code{health_detailed} (\code{list}) containing detailed (and interim) results.
#' \itemize{
#'  \item \code{results_raw} (\code{tibble}) containing results for each combination of input uncertainty
#'  \item \code{results_by_geo_id_micro} (\code{tibble}) containing results for each geographic unit under analysis (specified in \code{geo_id_micro} argument). Only available if \code{geo_id_micro} was entered
#'  \item \code{results_all_ci} (\code{tibble}) containing the results summed as in \code{health_main} but with all combinations of central, lower and upper estimates
#'  \item \code{input_args} (\code{list}) containing all the argument inputs used in the background
#'  }

# EXAMPLES #####################################################################
#' @examples
#' # Goal: obtain DALY (disability-adjusted life years) from two existing \code{attribute_...} outputs
#' # Step 1: Create YLL (years of life lost) assessment
#' results_yll <- attribute_lifetable(
#'   health_outcome = "yll",
#'   approach_exposure = "single_year",
#'   approach_newborns = "without_newborns",
#'   exp_central = 8.85,
#'   prop_pop_exp = 1,
#'   cutoff_central = 5,
#'   rr_central =  1.118,
#'   rr_increment = 10,
#'   erf_shape = "log_linear",
#'   age_group = exdat_lifetable$age_group,
#'   sex = exdat_lifetable$sex,
#'   bhd_central = exdat_lifetable$deaths,
#'   population = exdat_lifetable$midyear_population,
#'   year_of_analysis = 2019,
#'   min_age = 20
#' )
#' # Step 2: Create YLD (years lived with disability) assessment
#' results_yld  <- attribute_health(
#'   exp_central = 8.85,
#'   prop_pop_exp = 1,
#'   cutoff_central = 5,
#'   bhd_central = 1000,
#'   rr_central = 1.1,
#'   rr_increment = 10,
#'   erf_shape = "log_linear",
#'   duration_central = 100,
#'   dw_central = 0.5,
#'   info = "pm2.5_yld"
#' )
#' # Step 3: obtain DALY
#' results <- daly(
#'   output_attribute_yll = results_yll,
#'   output_attribute_yld = results_yld
#' )
#' # Attributable impact in DALY
#' results$health_main |>
#'   dplyr::select(impact, impact_yll, impact_yld)
#'
#'
#' @seealso
#' \itemize{
#'   \item Upstream: \code{\link{attribute_health}}, \code{\link{attribute_lifetable}}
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

daly <-
  function(
    output_attribute_yll,
    output_attribute_yld){

    # Capture all arguments and values
    input_args <-
      get_input_args(
        environment = environment(),
        call = match.call())

    # Error if geo_id_micro was entered in only one of the two assessments.
    # Their results could not be joined, because one assessment is by
    # geographic unit and the other one refers to one single geographic unit
    has_geo_id_micro_yll <-
      !is.null(output_attribute_yll[["health_detailed"]][["results_by_geo_id_micro"]])
    has_geo_id_micro_yld <-
      !is.null(output_attribute_yld[["health_detailed"]][["results_by_geo_id_micro"]])

    if (has_geo_id_micro_yll != has_geo_id_micro_yld) {
      stop(
        paste0(
          "geo_id_micro must be entered in both assessments ",
          "(years of life lost and years lived with disability) or in none of them."),
        call. = FALSE)
    }

    # Store results_raw of yll and yld
    # Shorter and handy to code
    # The results by geo_id_micro if the user entered geo_id_micro.
    # Otherwise (one single geographic unit) the results with all
    # uncertainty combinations, which are summed across the same dimensions
    if (has_geo_id_micro_yll) {
      results_raw_yll <- output_attribute_yll[["health_detailed"]][["results_by_geo_id_micro"]]
      results_raw_yld <- output_attribute_yld[["health_detailed"]][["results_by_geo_id_micro"]]
    } else {
      results_raw_yll <- output_attribute_yll[["health_detailed"]][["results_all_ci"]]
      results_raw_yld <- output_attribute_yld[["health_detailed"]][["results_all_ci"]]
    }

    # sex and age_group are only kept if both assessments have values in them
    # (e.g. both assessments only for females).
    # They are removed (together with their collapsed values) if any of the
    # assessments does not have them (not entered) or has summed them up
    # (NA and e.g. sex_collapsed = "female, male"), e.g. the ages of the life table.
    # Otherwise they could not be used to join the years of life lost
    # and the years lived with disability
    for (col in c("sex", "age_group")) {

      is_col_in_both <-
        col %in% names(results_raw_yll) &&
        col %in% names(results_raw_yld) &&
        !anyNA(results_raw_yll[[col]]) &&
        !anyNA(results_raw_yld[[col]])

      if (!is_col_in_both) {
        results_raw_yll <- results_raw_yll |>
          dplyr::select(-dplyr::any_of(c(col, paste0(col, "_collapsed"))))
        results_raw_yld <- results_raw_yld |>
          dplyr::select(-dplyr::any_of(c(col, paste0(col, "_collapsed"))))
      }
    }

    # Capture all column names
    # They should be the same for yll and yld but just in case
    column_names_results_raw <-
      unique(c(names(results_raw_yll), names(results_raw_yld)))


    # Identify the columns names using keywords
    common_cols <-
      column_names_results_raw[grepl("exp|exposure|cutoff|geo|approach_risk|sex|age_group|bhd_ci",
                                     column_names_results_raw)]
    # Remove exceptions (columns with any of the keywords that should not be selected)
    common_cols <- common_cols[!grepl("approach_exposure|rr_at_exp", common_cols)]

    # The info columns can identify subgroups or exposure-outcome pairs, so the
    # years of life lost have to be joined to the years lived with disability
    # within the same subgroup. Otherwise every pair would be joined to every
    # other pair. intersect() because column_names_results_raw is the union of
    # both outputs, while a join column must be present in both of them
    info_cols_for_join <-
      intersect(
        grep("^info", names(results_raw_yll), value = TRUE),
        grep("^info", names(results_raw_yld), value = TRUE))

    cols_for_join <- c(common_cols, info_cols_for_join, "erf_ci")


    # Check that the two assessments refer to the same population and exposure.
    # The columns compared here are the ones used as joining columns below, so
    # a difference in any of them would silently drop rows in the join (or make
    # it fail if the column is missing on one side).

    identical_cols <-
      check_if_args_identical(
        args_1 = results_raw_yll,
        args_2 = results_raw_yld,
        names_to_check = common_cols)

    # [!identical_cols] and not [identical_cols]: the message has to name the
    # columns that differ and not the ones that agree
    if(!all(identical_cols)){
      stop(
        paste0(
          "The following must be identical in the assessment of years of life ",
          "lost and in the assessment of years lived with disability: ",
          toString(names(identical_cols)[!identical_cols]), "."),
        call. = FALSE)
    }


    # Obtain the new results_raw for DALY
    results_raw <-
      # Join results_raw tables from yll and yld
      # but giving a suffix _yll and _yld to free the name "impact" to YLD
      # We need to use "impact" as final result to be consistent with the other
      # healthiar functions
      dplyr::full_join(
        results_raw_yll,
        results_raw_yld,
        by = cols_for_join,
        suffix = c("_yll", "_yld")) |>
      dplyr::mutate(
        # Add metric
        outcome_metric = "daly",
        # Add impact as sum of yll and yld (including rounded impact)
        impact = impact_yll + impact_yld,
        impact_rounded = round(impact))

    # population is not one of the joining columns, so it carries the suffixes
    # _yll and _yld whenever both assessments provide it. It is the same
    # population in both (the years of life lost and the years lived with
    # disability of the same people), so it is restored here under its own name.
    # Without this, neither the rate below nor the one in get_output() is
    # calculated and the results tables have no impact rate at all
    if (all(c("population_yll", "population_yld") %in% names(results_raw))) {
      results_raw <- results_raw |>
        dplyr::mutate(population = dplyr::coalesce(population_yll, population_yld))
    }

    # Add impact per 100k inhabitants if population is available.
    # The name must be impact_per_100k_inhab as everywhere else in the package
    # (get_impact(), monetize(), standardize()): get_output() recognises the
    # rates by that suffix to keep them out of the sums and to re-calculate
    # them after aggregating. Named impact_per_100k, the column was added up
    # like an impact, i.e. the rates of different geo units were summed.
    # The assignment also overwrites the column of the same name that the join
    # carries over from the YLL branch, which holds the YLL and not the DALY rate
    if("population" %in% names(results_raw)){
      results_raw <-
        results_raw |>
        dplyr::mutate(
          impact_per_100k_inhab = (impact / population) * 1E5)
    }

    # Use args and impact to produce impact
    # input_table is not available (two branches: yll and yld) but not needed
    output <-
      get_output(
        input_args = input_args,
        results_raw = results_raw)

    return(output)

  }
