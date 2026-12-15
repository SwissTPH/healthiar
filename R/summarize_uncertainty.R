#' Get Monte Carlo confidence intervals

# DESCRIPTION ##################################################################
#' @description
#' This function obtains a summary of uncertainty
#' (based on central, lower and upper estimates of at least one input variable)
#' using a Monte Carlo simulation.
#' @description
#' Input variables that will be processed are:
#' \itemize{
#'   \item{relative_risk (\code{rr_...})}
#'   \item{exposure (\code{exp_...})}
#'   \item{cutoff (\code{cutoff_...})}
#'   \item{baseline health data (\code{bhd_...})}
#'   \item{disability weight (\code{dw_...})}
#'   \item{duration (\code{duration_...})}
#'   }

# ARGUMENTS ####################################################################
#' @param output_attribute \code{variable} in which the output of a \code{healthiar::attribute_...()} function call are stored.
#' @param n_sim \code{numeric value} indicating the number of simulations to be performed.
#' @param seed \code{numeric value} for fixing the randomization, so that the same call always returns the same results. If empty (default), the base seed is drawn from the random number generator currently in use, i.e. the results differ across calls unless the user calls \code{set.seed()} beforehand. The function preserves and restores the user's original random seed (if set prior to calling the function) upon function completion.

# DETAILS ######################################################################
#' @details
#'
#' \strong{Function arguments}
#' \code{seed}
#' The \code{parallel} package is used to generate independent L’Ecuyer random number streams.
#' One stream is allocated per variable (or per variable–geography combination, as needed),
#' ensuring reproducible and independent random draws across variables.
#' The streams are shared by both scenarios of a comparison (see \code{\link{compare}}),
#' so that the variables that are common to both scenarios (e.g. \code{rr_...})
#' take the same simulated value in each simulation of both scenarios.
#' This is the case whether or not \code{seed} is entered by the user.
#'
#'
#' \strong{Methodology}
#'
#' This function summarizes the uncertainty of the attributable health impacts
#' (i.e. a single confidence interval instead of many combinations).
#' For this purpose, it employs
#' a Monte Carlo simulation methodology \insertCite{Robert2004_book}{healthiar}
#' and framework application \insertCite{Rubinstein2016_book}{healthiar}.
#'
#' The variables that cannot be negative and are simulated with a normal
#' distribution (\code{exp_...}, \code{cutoff_...}, \code{bhd_...} and
#' \code{duration_...}) are drawn from that distribution truncated at zero.
#' As the normal distribution is symmetric, the simulated values reproduce the
#' entered confidence interval only if \code{..._lower} and \code{..._upper}
#' are symmetric around \code{..._central}. The more asymmetric the entered
#' confidence interval, the more the simulated values depart from it.
#'
#' If the assessment covers several geographic units, the uncertainty of the
#' aggregated unit (\code{geo_id_macro}) is obtained by first summing the
#' impacts of all \code{geo_id_micro} within each simulation and only then
#' taking the quantiles of those sums.
#'
#' Detailed information about the methodology (including equations)
#' is available in the package vignette.
#' More specifically, see chapters:
#' \itemize{
#'  \item \href{https://swisstph.github.io/healthiar/articles/intro_to_healthiar.html#monte-carlo-simulation}{Monte Carlo simulation}}
#'
#'
# VALUE ########################################################################
#' @returns
#' This function returns a \code{list} containing:
#'
#' 1) \code{uncertainty_main} (\code{tibble}) containing the \code{numeric}
#' summary uncertainty central estimate and corresponding lower and upper confidence intervals
#' for the attributable health impacts obtained through Monte Carlo simulation;
#'
#' 2) \code{uncertainty_detailed} (\code{list}) containing detailed (and interim) results.
#' \itemize{
#'  \item \code{impact_by_sim} (\code{tibble}) containing the results for each simulation
#'  \item \code{uncertainty_by_geo_id_micro} (\code{tibble}) containing results for each geographic unit under analysis (specified in \code{geo_id_micro} argument in the preceding \code{attribute_health} call). Only available if \code{geo_id_micro} was entered.
#'  }
#'  The two results elements are added to the existing output.

# EXAMPLES #####################################################################
#' @examples
#' # Goal: obtain summary uncertainty for an existing attribute_health() output
#' # First create an assessment
#' attribute_health_output <- attribute_health(
#'   erf_shape = "log_linear",
#'   rr_central = 1.369,
#'   rr_lower = 1.124,
#'   rr_upper = 1.664,
#'   rr_increment = 10,
#'   exp_central = 8.85,
#'   exp_lower = 8,
#'   exp_upper = 10,
#'   cutoff_central = 5,
#'   bhd_central = 30747,
#'   bhd_lower = 28000,
#'   bhd_upper = 32000
#' )
#' # Then run Monte Carlo simulation
#' results <- summarize_uncertainty(
#'   output_attribute = attribute_health_output,
#'   n_sim = 100
#' )
#' results$uncertainty_main$impact # Central, lower and upper estimates
#'
#'
#' @seealso
#' \itemize{
#'   \item Upstream:
#'     \code{\link{attribute_health}}, \code{\link{attribute_lifetable}},
#'     \code{\link{compare}}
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



summarize_uncertainty <- function(
    output_attribute,
    n_sim,
    seed = NULL) {

  # PREPARATION ################

  ## Decimals ######

  ## Set options
  user_options <- options()
  on.exit(options(user_options), add = TRUE) # restores the user's option at the end of script
  # Make sure that no rounding occurs
  options(digits = 15)


  ## Relevant variables ##########
  # Store the input data as entered in the arguments
  var_names <- c("rr", "exp", "cutoff", "bhd", "dw", "duration")
  # vars that are identical across geo_ids
  var_geo_identical <- c("rr", "cutoff", "dw", "duration")

  input_args <- output_attribute$health_detailed$input_args
  input_table <- output_attribute$health_detailed$input_table

  is_two_cases <- any(c("input_table_scen_1", "input_table_scen_2") %in% names(input_table))
  is_one_case <- !is_two_cases

  if(is_one_case){
    input_args_to_check <- output_attribute$health_detailed$input_args
    input_table_to_check <- output_attribute$health_detailed$input_table
  } else {
    input_args_to_check <- output_attribute$health_detailed$input_args$input_args_scen_1
    input_table_to_check <- output_attribute$health_detailed$input_table$input_table_scen_1
    #Same as input_args_scen_2 (data validation of compare())
  }

  input_arg_names_passed <- input_args_to_check$is_entered_by_user |>
    purrr::keep(~.x == TRUE) |>
    names()

  # No need to store is_lifetable here,
  # because get_impact() identifies the life table assessments itself
  exp_type <- unique(input_table_to_check$exp_type)

  # Determine number of geographic units (n_geo)
  # If the user did not enter geo_id_micro, there is one single geographic unit
  # (input_table_to_check: same for scen_1 and scen_2 in a comparison)
  is_geo_id_micro_entered <- "geo_id_micro" %in% names(input_table_to_check)

  if (is_geo_id_micro_entered) {
    n_geo <- length(unique(input_table_to_check$geo_id_micro))
  } else {
    n_geo <- 1
  }





  ## Seeds ########

  # RNG setup for reproducible, independent streams

  # If the user entered no seed, draw the base seed
  # from the random number generator (RNG) currently in use.
  # This draw is done before saving the RNG state below on purpose,
  # so that the state that is restored at the end of the function is the one
  # advanced by the draw. Thus, consecutive calls without seed return
  # different results (as before), while set.seed() before the call still makes
  # the whole sequence reproducible.
  if (is.null(seed)) {
    seed <- sample.int(n = .Machine$integer.max, size = 1)
  }

  # Save user's global random number generator (RNG) state if it exists
  old_seed_exists <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (old_seed_exists) {
    old_seed <- get(".Random.seed", envir = .GlobalEnv)
  } else {
    old_seed <- NULL
  }

  # Save the current RNG kind so we can restore it later
  old_RNGkind <- RNGkind()

  # Prepare L'Ecuyer stream seeds

  # Switch to L'Ecuyer-CMRG, set.seed(seed) once, and pre-generate full
  # independent L'Ecuyer streams (.Random.seed vectors) for each vectorized
  # simulate() call using parallel::nextRNGStream().
  # We then assign those full .Random.seed vectors
  # before each vectorized simulate() call to guarantee independence and avoid
  # integer-seed collisions.

  # The streams are prepared no matter whether the user entered a seed or not.
  # The reason is that the stream map is shared by both scenarios of a
  # comparison (see compare()). This is what keeps the simulated values of the
  # variables that are common to both scenarios (e.g. rr) identical in each
  # simulation. Simulating them independently in each scenario would add
  # variance to the comparison that does not exist in reality,
  # because it is the very same variable in both scenarios.

  RNGkind(kind = "L'Ecuyer-CMRG")
  set.seed(seed)

  # Ensure RNG state and kind are restored on exit
  on.exit({
    do.call(RNGkind, as.list(old_RNGkind))
    if (!is.null(old_seed)) {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)



  # DATA VALIDATION ##################
  # The values are simulated once per variable and geographic unit, assuming
  # that e.g. the relative risk is the same in all of them. Subgroups kept
  # apart with the argument main_results_by of attribute_health() (e.g. one
  # exposure-outcome pair each) have their own relative risk, so they would
  # share the same simulated values and be pooled into one single distribution
  results_raw <- output_attribute$health_detailed$results_raw

  info_cols <-
    names(results_raw)[grepl("^info", names(results_raw))]

  if (any(purrr::map_lgl(info_cols,
                               ~ dplyr::n_distinct(results_raw[[.x]]) > 1))) {
    stop(
      paste0(
        "summarize_uncertainty() can only be applied to one subgroup at a ",
        "time, but the results keep several of them apart (see the argument ",
        "main_results_by).\n",
        "Please, call attribute_health() once per subgroup ",
        "(e.g. once per exposure-outcome pair) and then ",
        "summarize_uncertainty() on each of the results."),
      call. = FALSE)
  }


  ## Error if uncertainty in erf_eq_... ####
  # Uncertainty in erf_eq is currently not supported
  # It would require a more complex modelling
  if((!is.null(input_args_to_check$value$erf_eq_lower) |
      !is.null(input_args_to_check$value$erf_eq_upper))){
    stop("Sorry, the summary of uncertainty for erf_eq_... is not currently supported.",
               call. = FALSE)
  }

  ## Error if exposure distribution and uncertainty in exp_...####
  if(# If exposure distribution
    exp_type == "exposure_distribution" &&
    # If uncertainty in exposure.
    # input_args_to_check and not input_args: in a comparison the latter is the
    # input_args of compare() itself, which only contains the input_args of
    # each scenario and has therefore no element "value". Both is.null() were
    # then always TRUE and the error could never be shown
    (!is.null(input_args_to_check$value$exp_lower) |
      !is.null(input_args_to_check$value$exp_upper))){
    stop("Sorry, the summary of uncertainty for exp_... in exposure distributions is not currently supported.",
               call. = FALSE)
  }

  ## Error if NA in _lower or _upper ####
  # Rows without confidence interval (NA) cannot be simulated
  bound_names_with_na <-
    grep("_lower$|_upper$", names(input_args_to_check$value), value = TRUE) |>
    purrr::keep(~ anyNA(input_args_to_check$value[[.x]]))

  if (length(bound_names_with_na) > 0) {
    stop(
      paste0(
        "summarize_uncertainty() needs lower and upper values in all rows, ",
        "but the following arguments contain NA: ",
        toString(bound_names_with_na), "."),
      call. = FALSE)
  }

  ## Error if no argument with uncertainty ####
  if(# No argument used has _lower or _upper)
    ! any(grepl("_upper|_lower", input_arg_names_passed))){
    stop("Please enter an assessment with uncertainty (..._lower and ..._upper) in any argument.",
               call. = FALSE)
  }



  # FUNCTION TO SUMMARIZE UNCERTAINTY ######
  # Create sub-functions to be used inside summarize_uncertainty_based_on_input (see below)
  # and in compare() out that function

  # Get uncertainty
  get_summary <- function(attribute){

    summary_table <-
      attribute |>
      dplyr::summarise(
        # The info columns identify subgroups (e.g. exposure-outcome pairs),
        # so they define the rows as much as the geo units do. Without them
        # summarise() would drop them and the subgroup could not be recognized
        .by = c(dplyr::any_of(c("geo_id_macro", "geo_id_micro")),
                dplyr::contains("info")),
        central_estimate = stats::quantile(x = impact, probs = c(0.5), na.rm = TRUE, names = FALSE),
        lower_estimate = stats::quantile(x = impact, probs = c(0.025), na.rm = TRUE, names = FALSE),
        upper_estimate = stats::quantile(x = impact, probs = c(0.975), na.rm = TRUE, names = FALSE)) |>
      # Change to same format as other output from healthiar
      tidyr::pivot_longer(
        # data = summary_table,
        # Only the three estimates are pivoted. The info columns identify the
        # rows like the geo units, so they must not become values
        cols = dplyr::ends_with("_estimate"),
        names_to = "impact_ci", values_to = "impact"
      ) |>
      dplyr::mutate(
        impact_rounded = round(impact, digits = 0)
      )

    return(summary_table)
  }

  # Get uncertainty of the aggregated (macro) geographic unit
  get_summary_by_geo_id_macro <- function(impact_by_sim){

    summary_by_geo_id_macro <-
      impact_by_sim |>
      # First sum the impacts of all geographic units within each simulation
      # and only then obtain the quantiles (in get_summary() below).
      # Summing instead the central, lower and upper estimates of each
      # geographic unit would assume that the uncertainty is perfectly
      # correlated across the geographic units and would therefore
      # overestimate the width of the confidence interval
      dplyr::summarise(
        impact = sum(impact),
        .by = dplyr::all_of(c("geo_id_macro", "sim_id"))) |>
      get_summary()

    return(summary_by_geo_id_macro)
  }


  ## Prepare streams ########
  # Important: Out of summarize_uncertainty_based_on_input(), see below.
  # Otherwise, different seed for each scenario in two cases
  # and results always different  (no reproducibility)
  # Current seed vector (after set.seed(seed)) is a valid L'Ecuyer stream
  current_stream <- get(".Random.seed", envir = .GlobalEnv)

  # Prepare structure to hold full .Random.seed vectors per var and geo
  stream_map <- stats::setNames(vector("list", length(var_names)),
                                var_names)



  # Iterate vars and allocate one stream per needed item:
  for (v in var_names) {
    if (v %in% var_geo_identical) {
      # only one stream per variable
      stream_map[[v]] <- list(current_stream)
      current_stream <- parallel::nextRNGStream(current_stream)
    } else {
      # one stream per geo_id for this variable
      stream_map[[v]] <- vector("list", n_geo)
      for (g in seq_len(n_geo)) {
        stream_map[[v]][[g]] <- current_stream
        current_stream <- parallel::nextRNGStream(current_stream)
      }
    }
  }


  # Create the function that make the whole job
  # It is important to create it because for two cases (comparison)
  # the function has to be run more than once (avoid copy-pasted code)
  summarize_uncertainty_based_on_input <- function(input_args, input_table, stream_map){


    ## Boolean variables ####

    # Is there a confidence interval? I.e. lower and upper estimate?

    ci_in <- list()

    for (v in var_names){
      ci_in[[v]] <-
        !is.null(input_args$value[[paste0(v, "_lower")]]) &&
        !is.null(input_args$value[[paste0(v, "_upper")]])
    }


  # Beta and gamma functions ############################

  # betaExpert()
  # Copied from source code of prevalence::betaExpert() here:
  # https://github.com/cran/prevalence/blob/master/R/betaExpert.R

  betaExpert <-
    function(best, lower, upper, p = 0.95, method = "mode"){

      ## functions to optimize ~ mode
      f_mode <-
        function(x, mode, p, target){
          return(
            sum(
              (stats::qbeta(p = p,
                     shape1 = x,
                     shape2 = (x * (1 - mode) + 2 * mode - 1) / mode) -
                 target) ^ 2
            ))
        }

      f_mode_zero <-
        function(x, p, target){
          return((stats::qbeta(p = p, shape1 = 1, shape2 = x) - target) ^ 2)
        }

      f_mode_one <-
        function(x, p, target){
          return((stats::qbeta(p = p, shape1 = x, shape2 = 1) - target) ^ 2)
        }

      ## functions to optimize ~ mean
      f_mean <-
        function(x, mean, p, target){
          return(
            sum(
              (stats::qbeta(p = p,
                     shape1 = x,
                     shape2 = (x * (1 - mean)) / mean) -
                 target) ^ 2
            ))
        }

      ## define 'target' and 'p'
      if (!missing(lower) & missing(upper)){
        target <- lower
        p <- 1 - p
      } else if (!missing(upper) & missing(lower)){
        target <- upper
      } else if (!missing(upper) & !missing(lower)){
        target <- c(lower, upper)
        p <- c(0, p) + (1 - p) / 2
      }

      ## derive alpha and beta (=shape1 and shape2)
      if (method == "mode"){
        if (best == 0){
          alpha <- 1
          beta <- stats::optimize(f_mode_zero, c(0, 1000), p = p, target = target)$minimum
        } else if (best == 1) {
          alpha <- stats::optimize(f_mode_one, c(0, 1000), p = p, target = target)$minimum
          beta <- 1
        } else {
          alpha <- stats::optimize(f_mode, c(0, 1000),
                        mode = best, p = p, target = target)$minimum
          beta <- (alpha * (1 - best) + 2 * best - 1) / best
        }
      } else if (method == "mean"){
        alpha <- stats::optimize(f_mean, c(0, 1000),
                      mean = best, p = p, target = target)$minimum
        beta <- (alpha * (1 - best)) / best
      }

      ## create 'output' dataframe
      output <- list(alpha = alpha, beta = beta)
      class(output) <- "betaExpert"

      ## return 'output'
      return(output)
    }

  # Define helper functions for fitting a gamma distribution with optimization
  # for the relative risk.
  # NOTE: the functions were adapted from those provided by Sciensano

  # Set gamma distribution specs
  # No need to set the shape parameter here,
  # because stats::optimize() below searches it in the interval provided
  probs <- c(0.025, 0.975)

  ## Fit gamma distribution
  # Distance to minimize: how far the 2.5% and 97.5% quantiles of a gamma with
  # shape par fall from the confidence interval entered by the user.
  # rate = par / central_estimate pins the mean of the gamma (shape / rate) to
  # the central estimate, so the shape is the only parameter left to search
  f_gamma <-
    function(par, probs, lower_estimate, central_estimate, upper_estimate) {

      qfit <- stats::qgamma(p = probs,
                            shape = par,
                            rate = par / central_estimate)
      return(sum((qfit - c(lower_estimate, upper_estimate))^2))
    }


  ## Optimize gamma distribution
  optim_gamma <-
    function(central_estimate, lower_estimate, upper_estimate) {

      f_optimized <-
        stats::optimize(f = f_gamma,
                        interval = c(0, 1e9),
                        probs = probs,
                        lower_estimate = lower_estimate,
                        central_estimate = central_estimate,
                        upper_estimate = upper_estimate)

      return(c(shape = f_optimized$minimum,
               rate = f_optimized$minimum / central_estimate))
    }

  ## Simulate values based on optimized gamma distribution
  sim_gamma <-
    function(n_sim, central_estimate, lower_estimate, upper_estimate) {
      fit <- optim_gamma(central_estimate, lower_estimate, upper_estimate)
      gamma <- stats::rgamma(n = n_sim, shape = fit["shape"], rate = fit["rate"])
      return(gamma)}


  # Simulate function #####################
  simulate <- function(central, lower, upper, distribution, n, seed = NULL){
    if (!is.null(seed)) {
      set.seed(seed)}

    if(distribution == "gamma"){

      simulation <-
        # No need to avoid negative values here,
        # because the gamma distribution is defined for positive values only
        sim_gamma(
          n_sim = n,
          central_estimate = central,
          lower_estimate = lower,
          upper_estimate = upper)

      return(simulation)

    } else if (distribution == "normal"){

      sd <- (upper - lower) / (2 * stats::qnorm(0.975))

      # Negative values have to be avoided, because the variables simulated
      # with a normal distribution (exp, cutoff, bhd and duration)
      # cannot be negative.
      # For this purpose, the distribution is truncated at zero, i.e. the
      # negative values are discarded and drawn again until they are positive
      # (rejection sampling).
      # Truncating replaces the abs() used before, which mirrored the negative
      # values onto the positive side. Mirroring does not remove the negative
      # part of the distribution but adds it again around the mirrored values,
      # which shifts the central estimate away from the value entered by the user.
      # Rejection sampling is used (instead of e.g. inverse transform sampling)
      # because it keeps stats::rnorm() as the only source of random numbers.
      # Thus, the simulated values remain exactly the same as before
      # for the (most common) case in which no value is negative at all.
      simulation <-
        stats::rnorm(
          n = n,
          mean = central,
          sd = sd)

      is_negative <- simulation < 0

      while (any(is_negative)) {

        simulation[is_negative] <-
          stats::rnorm(
            n = sum(is_negative),
            mean = central,
            sd = sd)

        is_negative <- simulation < 0
      }

      return(simulation)

    } else if (distribution == "beta") {

      simulation_betaExpert <-
        betaExpert(
          best = central,
          lower = lower,
          upper = upper,
          method = "mean")

      simulation <-
        stats::rbeta(
          n = n,
          shape1 = as.numeric(unname(simulation_betaExpert["alpha"])),
          shape2 = as.numeric(unname(simulation_betaExpert["beta"])))

      return(simulation)
    }

  }

  ##  Identify relevant var_names
  # Variable names with confidence interval #####
  var_names_with_ci <- names(ci_in)[unlist(ci_in)]
  var_names_with_ci_in_name <- gsub("rr", "erf", var_names_with_ci) |> paste0("_ci")
  # var_names_with_ci that have simulated values identical in all geo units
  var_names_with_ci_geo_identical <- intersect(var_names_with_ci,  var_geo_identical)
  # var_names_with_ci that have simulated values different in all geo units
  var_names_with_ci_geo_different <- setdiff(var_names_with_ci, var_geo_identical)



  ## Template and simulations #####
  # Rows of the input table with the central estimates only.
  # The lower and upper estimates are not used in the summary of uncertainty
  # but the simulated values (see below)
  input_table_central <- input_table |>
    dplyr::filter(dplyr::if_all(.cols = dplyr::all_of(var_names_with_ci_in_name),
                                .fns = ~ .x == "central"))

  # Number of the geo unit of each row, to select its stream in stream_map.
  # The geo units are numbered in order of appearance (.by keeps that order).
  # If the user did not enter geo_id_micro, all rows belong to geo unit 1
  geo_id_number_by_row <- input_table_central |>
    dplyr::mutate(
      .by = dplyr::any_of("geo_id_micro"),
      geo_id_number = dplyr::cur_group_id()) |>
    dplyr::pull(geo_id_number)


  # Define the mapping between variable names and their distributions
  sim_config <- list(
    rr = "gamma",
    exp = "normal",
    cutoff = "normal",
    bhd = "normal",
    dw = "beta",
    duration = "normal"
  )

  # Prepare the list to store the data in the for loop
  sim <- list()


  # Apply simulation for variables that have confidence interval
  for (var in var_names_with_ci) {

    # Store distribution
    dist <- sim_config[[var]]

    # Store central, lower and upper estimate of each row of input_table_central
    # for the simulation below.
    # Each row has its own estimates, e.g. bhd by age group or geo unit,
    # so the estimates have to be taken from input_table and not from input_args.
    # The rows with the lower and upper estimates are in the same order
    # as the rows with the central estimates, because compile_input() creates
    # them together with tidyr::pivot_longer()
    var_ci_col <- paste0(gsub("rr", "erf", var), "_ci")
    other_ci_cols <- setdiff(var_names_with_ci_in_name, var_ci_col)

    # Rows in which only this variable has lower and upper estimates
    input_table_var <- input_table |>
      dplyr::filter(dplyr::if_all(.cols = dplyr::all_of(other_ci_cols),
                                  .fns = ~ .x == "central"))

    var_ci <- input_table_var[[var_ci_col]]

    estimates_by_row <-
      tibble::tibble(
        geo_id_number = geo_id_number_by_row,
        central = input_table_central[[var]],
        lower = input_table_var[[var]][var_ci == "lower"],
        upper = input_table_var[[var]][var_ci == "upper"])

    # Each different estimate is simulated once, i.e. it is one variable.
    # E.g. a bhd that differs by age group is simulated once per age group,
    # while one single exp entered for all age groups is simulated only once,
    # so that all age groups take the same simulated value
    # The variables that are different for all geo units (exp and bhd)
    # are simulated once per geo unit.
    # The variables that are common for all geo units (rr, cutoff, dw and duration)
    # are simulated once for all geo units, so that the simulated value is
    # IDENTICAL in all of them
    estimate_cols <-
      if (var %in% var_names_with_ci_geo_different) {
        c("geo_id_number", "central", "lower", "upper")
      } else {
        c("central", "lower", "upper")
      }

    estimates <- estimates_by_row |>
      dplyr::distinct(dplyr::across(dplyr::all_of(estimate_cols)))

    # Simulate the values of each estimate,
    # one after the other using the stream assigned before
    simulate_estimates <- function(estimates){
      estimates |>
        dplyr::mutate(
          simulated =
            purrr::pmap(
              list(central, lower, upper),
              function(central, lower, upper) {
                simulate(
                  central = central,
                  lower = lower,
                  upper = upper,
                  distribution = dist,
                  n = n_sim,
                  # Keep the seed argument for now although it should be NULL.
                  # It’s useful for backward compatibility, unit tests, and standalone calls,
                  # but the function should ignore it
                  # when you drive reproducibility by assigning full L'Ecuyer .Random.seed streams externally.
                  seed = NULL)
              }))
    }

    # First those variable that are different for all geo units (exp and bhd)
    # Simulations must be DIFFERENT  in all geo units
    if(var %in% var_names_with_ci_geo_different){

      simulations <-
        purrr::map(
          seq_len(n_geo),
          function(geo_unit) {

            # assign full .Random.seed stream if available for this var & geo
            if (!is.null(stream_map)) {
              assign(".Random.seed", stream_map[[var]][[geo_unit]], envir = .GlobalEnv)
            }

            estimates |>
              dplyr::filter(geo_id_number == geo_unit) |>
              simulate_estimates()
          }) |>
        dplyr::bind_rows()

      # Second for those variable that are common for all geo units (rr, cutoff, dw and duration)
      # The simulated value must be IDENTICAL in all geo units
      # Not across geo_id but across sim_id
    } else if (var %in% var_names_with_ci_geo_identical ){

      # If reproducible streams were requested and stream_map[[var]] contains one stream vector,
      # assign it once, then call simulate(...) to create a vector of length n_sim for each estimate.
      if (!is.null(stream_map)) {
        assign(".Random.seed", stream_map[[var]][[1]], envir = .GlobalEnv)
      }

      simulations <- simulate_estimates(estimates)
    }

    # Assign the simulated values to each row of input_table_central
    sim[[var]] <- estimates_by_row |>
      dplyr::left_join(simulations, by = estimate_cols) |>
      dplyr::pull(simulated)

  }

  # Identify the variables that have to be deleted in input_args
  # (to be used below)
  args_to_be_replaced_by_sim <-
    paste0(
      rep(var_names_with_ci, each = 3),
      c("_central", "_lower", "_upper"))
  # variable that were not passed by the user
  args_not_passed <-
    names(input_args$is_entered_by_user)[!unlist(input_args$is_entered_by_user)]
  # All args to be removed
  args_to_be_removed_in_input_args <-
    unique(c(args_to_be_replaced_by_sim, args_not_passed))

  # Prepare input_args to accommodate the new simulated values
  # (to be used below)
  input_args_prepared_for_replacement <-
    # Remove the arguments that will be replace with the simulation including upper and lower
    input_args$value[! names(input_args$value) %in% args_to_be_removed_in_input_args]


  input_table_with_sim <- input_table_central |>
    # Remove the variables with uncertainty because the new simulated values
    # are introduced in the step below
    dplyr::select(- dplyr::all_of(var_names_with_ci)) |>
    # Add the simulated values (one vector of length n_sim per row and variable)
    dplyr::bind_cols(tibble::as_tibble(sim[var_names_with_ci])) |>
    dplyr::mutate(sim_id = list(1:n_sim)) |>
    # Unnest to have table layout, i.e. one row per row of input_table_central and simulation
    tidyr::unnest(dplyr::all_of(c("sim_id", var_names_with_ci)))

  # Call get_impact taking benefit of the vectorized structure
  # impact by row no matter what you enter (e.g. multiple rr by geo_id_micro)
  impact_sim <-
    get_impact(input_table = input_table_with_sim,
               pop_fraction_type = "paf")

  # Get output
  # sim_id is an id column in get_output(), so the impacts are summed
  # within each simulation and never across simulations.
  # By geo_id_micro if the user entered it.
  # Otherwise (one single geographic unit) the results with all uncertainty
  # combinations, which are summed across the same dimensions
  output_sim <- get_output(results_raw = impact_sim$results_raw)

  if (is_geo_id_micro_entered) {
    impact_by_sim <- output_sim$health_detailed$results_by_geo_id_micro
  } else {
    impact_by_sim <- output_sim$health_detailed$results_all_ci
  }

  impact_by_sim <- impact_by_sim |>
    # Put column sim_id closer to impact
    dplyr::relocate(sim_id, .before = impact)

  # Get summary (uncertainty) for each geo_id_micro
  # (or for the single geographic unit if the user did not enter geo_id_micro)
  summary_by_geo_id_micro <-
    get_summary(attribute = impact_by_sim)

  uncertainty_main <- summary_by_geo_id_micro


  if("geo_id_macro" %in% names(output_attribute$health_main) ){

    uncertainty_main <- get_summary_by_geo_id_macro(impact_by_sim = impact_by_sim)

  }

  # Store the results in a list keeping consistency in the structure with
  # other healthiar functions
  uncertainty_detailed <- list(impact_by_sim = impact_by_sim)

  # The results by geo_id_micro only if the user entered geo_id_micro
  # (as the results_by tables of the attribute functions)
  if (is_geo_id_micro_entered) {
    uncertainty_detailed$uncertainty_by_geo_id_micro <- summary_by_geo_id_micro
  }

  uncertainty <-
    list(
      uncertainty_main = uncertainty_main,
      uncertainty_detailed = uncertainty_detailed)

  return(uncertainty)
    }

  # GENERATE RESULTS USING THE FUNCTION ##################

  ## One case (no comparison) ####

  # Identify if this is one-case or two-case (comparison) assessment

  if(is_one_case){
    # Use summarize_uncertainty_based_on_input() only once
    uncertainty <-
      c(output_attribute,
        summarize_uncertainty_based_on_input(
          input_args = input_args,
          input_table = input_table,
          stream_map = stream_map))

  ## Two cases (comparison) ####
  } else if (is_two_cases){

    # Once for the scenario 1
    attribute_scen_1 <-
      summarize_uncertainty_based_on_input(
        input_args = input_args[["input_args_scen_1"]],
        input_table = input_table[["input_table_scen_1"]],
        stream_map = stream_map)

    # Once for the scenario 2
    attribute_scen_2 <-
      summarize_uncertainty_based_on_input(
        input_args = input_args[["input_args_scen_2"]],
        input_table = input_table[["input_table_scen_2"]],
        stream_map = stream_map)

    # Extract simulation values 1 and 2
    # Extract output 1 and 2
    output_scen_1 <-
      attribute_scen_1[["uncertainty_detailed"]][["impact_by_sim"]]

    output_scen_2 <-
      attribute_scen_2[["uncertainty_detailed"]][["impact_by_sim"]]

    scenario_specific_arguments <-
      c("exp_central", "exp_lower", "exp_upper",
        "bhd_central", "bhd_lower", "bhd_upper",
        "population",
        "prop_pop_exp",
        "pop_exp",
        "year_of_analysis",
        "info",
        "impact", "pop_fraction")

    # Identify the id columns of the outputs (to be used below)
    scen_joining_cols <-
      # We use output 1 but we could use output 2
      # (same structure because same type of assessment)
      # names(output_scen_1) |>
      # grep(pattern = "_id", x = _, value = TRUE)
      find_joining_columns(
        df_1 = output_scen_1,
        df_2 = output_scen_2,
        except = scenario_specific_arguments)

    # Put together ids and sim cols
    output_both_scen <-
      dplyr::left_join(output_scen_1,
                       output_scen_2,
                       by = scen_joining_cols,
                       suffix = c("_scen_1", "_scen_2"))



    if(input_args$approach_comparison == "delta"){

      impact_by_sim <- output_both_scen |>
        dplyr::mutate(
          impact = impact_scen_1 - impact_scen_2,
          impact_rounded = round(impact),
          .after = sim_id)

    } else if(input_args$approach_comparison == "pif"){


      impact_sim_both_scen <-
        get_impact(
          input_table = output_both_scen,
          pop_fraction_type = "pif")

      # As in summarize_uncertainty_based_on_input() above:
      # sim_id is an id column in get_output(), so the simulations are not summed up.
      # By geo_id_micro if the user entered it, otherwise all uncertainty combinations
      output_sim_both_scen <-
        get_output(results_raw = impact_sim_both_scen$results_raw)

      if (is_geo_id_micro_entered) {
        impact_by_sim <- output_sim_both_scen$health_detailed$results_by_geo_id_micro
      } else {
        impact_by_sim <- output_sim_both_scen$health_detailed$results_all_ci
      }

      impact_by_sim <- impact_by_sim |>
        dplyr::relocate(impact, impact_rounded,
                        .after = sim_id)

    }

  # Get summary (uncertainty) for each geo_id_micro
  # (or for the single geographic unit if the user did not enter geo_id_micro)
  summary_by_geo_id_micro <-
    get_summary(attribute = impact_by_sim)

  uncertainty_main <- summary_by_geo_id_micro


  if("geo_id_macro" %in% names(output_attribute$health_main) ){

    uncertainty_main <- get_summary_by_geo_id_macro(impact_by_sim = impact_by_sim)

  }


    # Store the results in a list keeping consistency in the structure with
    # other healthiar functions
    uncertainty_detailed <- list(impact_by_sim = impact_by_sim)

    # The results by geo_id_micro only if the user entered geo_id_micro
    if (is_geo_id_micro_entered) {
      uncertainty_detailed$uncertainty_by_geo_id_micro <- summary_by_geo_id_micro
    }

    uncertainty <-
      c(output_attribute,
        list(
          uncertainty_main = uncertainty_main,
          uncertainty_detailed = uncertainty_detailed))

  }


  # RETURN ####################################################################

  return(uncertainty)

}

