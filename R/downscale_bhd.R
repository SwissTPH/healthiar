#' Downscale baseline health data from a macro to a micro level

# DESCRIPTION ##################################################################
#' @description
#' This function estimates the baseline health data (e.g. deaths) of one or
#' more small geographic units (micro level, e.g. municipalities) based on the
#' baseline health data of a larger geographic unit
#' (macro level, e.g. region or country) and
#' the population of the macro and micro units.

# ARGUMENTS ####################################################################
#' @param age_group_pop_macro,age_group_bhd_macro,age_group_micro
#' \code{Numeric vector} referring to the first years of the age groups of
#' \code{population_macro}, \code{bhd_macro} and \code{population_micro},
#' respectively. The three data sets can have different age groups
#' (see Details).
#' @param sex_pop_macro,sex_bhd_macro,sex_micro
#' \code{String vector} referring to the sex of
#' \code{population_macro}, \code{bhd_macro} and \code{population_micro},
#' respectively. If not entered, no stratification by sex (and no column
#' \code{sex} in the results). If entered, all three have to be entered.
#' \emph{Optional arguments.}
#' @param population_macro,population_micro \code{Numeric vector} referring to
#' the population at macro level and micro level, respectively,
#' by age group (and optionally by sex).
#' @param bhd_macro \code{Numeric vector} referring to the baseline health data
#' (e.g. deaths) at macro level by age group (and optionally by sex).
#' @param health_outcome_bhd_macro \code{String vector} specifying the health outcome of each
#' value of \code{bhd_macro}. It enables the downscaling of several health
#' outcomes at once with the same population data. If not entered, one single
#' health outcome (and no column \code{health_outcome} in the results).
#' \emph{Optional argument.}
#' @param geo_id_micro \code{Numeric vector} or \code{string vector} specifying
#' the unique ID codes of each micro unit (one value per element of
#' \code{population_micro}). If not entered, one single micro unit (and no
#' column \code{geo_id_micro} in the results). \emph{Optional argument.}
#' @param info_pop_macro,info_bhd_macro,info_micro \code{Vector} or
#' \code{data frame} providing information about \code{population_macro},
#' \code{bhd_macro} and \code{population_micro}, respectively
#' (one value or row per element, or one single value or row for all).
#' Different values define sub-groups (e.g. years or regions), which are
#' downscaled separately: the micro data of each sub-group get the rates of
#' the macro data of the same sub-group. As in \code{\link{attribute_health}},
#' the columns get the prefix \code{info_}. Either all three or none of them
#' have to be entered, in the same way (all as vectors or all as data frames
#' with the same columns, e.g. \code{year}), because the macro and micro data are
#' matched by these columns. \emph{Optional arguments.}

# DETAILS ######################################################################
#' @details
#'
#' \strong{Structure of the input data}
#'
#' Each of the three data sets (population and baseline health data at macro
#' level, population at micro level) is entered as vectors of the same
#' length. The elements at the same position belong together, like the rows
#' of a table. Therefore, values of age group, sex, health outcome and micro
#' unit are repeated as needed. For example, the population at macro level
#' for the age groups [0, 65) and [65, ) and both sexes is entered as:
#' \preformatted{
#' age_group_pop_macro = c(0, 65, 0, 65)
#' sex_pop_macro = c("female", "female", "male", "male")
#' population_macro = c(400000, 150000, 400000, 100000)
#' }
#' Optional arguments can also be entered as one single value, which then
#' applies to all elements (e.g. \code{geo_id_micro = "a"}).
#'
#' \strong{Different age groups}
#'
#' The three data sets can be entered with different age groups, which are
#' aggregated to the age groups common to all of them, e.g. c(0, 15, 65) and
#' c(0, 10, 20, 65) result in c(0, 65). The baseline health data can start
#' at a higher age than the population (e.g. only adults); the younger
#' population is then not used.
#'
#' \strong{Methodology}
#'
#' The age- (and sex-) specific rates of the macro unit are applied to the
#' population of the micro units
#' \insertCite{Kheirbek2013_aqah}{healthiar}:
#'
#' \deqn{bhd_{micro,i} = \frac{bhd_{macro,i}}{population_{macro,i}} \times population_{micro,i}}
#'
#' where \eqn{i} is the age group (and sex). The approach assumes that these
#' rates are the same in the micro units as in the macro unit. The results
#' are therefore more suitable to estimate the health impacts of all micro
#' units together than to compare single micro units.
#'
#' Detailed information about the methodology (including equations)
#' is available in the package vignette.
#' More specifically, see chapters:
#' \itemize{
#'  \item \href{https://swisstph.github.io/healthiar/articles/intro_to_healthiar.html#downscaling-of-baseline-health-data}{Downscaling}}

# VALUE ########################################################################
#' @returns This function returns a \code{tibble} containing the columns:
#' \itemize{
#'  \item \code{population_for_attribute} (\code{numeric}) containing the
#'  population of the micro units by (common) age group (and sex)
#'  \item \code{bhd_for_attribute} (\code{numeric}) containing the downscaled
#'  baseline health data of the micro units by (common) age group (and sex)
#'  \item \code{bhd_rate_macro} (\code{numeric}) containing the rate
#'  \code{bhd_macro / population_macro} applied to the micro units
#'  \item and more columns containing input data or results, e.g.
#'  \code{age_group_range} and, if entered, \code{health_outcome},
#'  \code{geo_id_micro}, \code{sex} and the \code{info} columns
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
#' results$bhd_for_attribute
#'
#' # Goal: Downscale deaths from a region to two municipalities at once
#' results <- downscale_bhd(
#'   age_group_pop_macro = c(0, 65),
#'   population_macro = c(800000, 250000),
#'   age_group_bhd_macro = c(0, 65),
#'   bhd_macro = c(3000, 11000),
#'   age_group_micro = c(0, 65, 0, 65),
#'   population_micro = c(8000, 2500, 4000, 2000),
#'   geo_id_micro = c("a", "a", "b", "b")
#' )
#' results[, c("geo_id_micro", "age_group_range", "bhd_for_attribute")]
#'
#' # Goal: Downscale two health outcomes at once,
#' # with deaths and hospital admissions available by different age groups
#' results <- downscale_bhd(
#'   age_group_pop_macro = c(0, 15, 65),
#'   population_macro = c(200000, 600000, 150000),
#'   age_group_bhd_macro = c(0, 15, 65, 0, 65),
#'   bhd_macro = c(100, 1500, 7000, 3000, 9000),
#'   health_outcome_bhd_macro = c("deaths", "deaths", "deaths",
#'                                "hospital_admissions", "hospital_admissions"),
#'   age_group_micro = c(0, 15, 65),
#'   population_micro = c(2000, 7000, 1000)
#' )
#' results[, c("health_outcome", "age_group_range", "bhd_for_attribute")]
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
#' @author Gianni Ardielli, Adrian Aebi & Alberto Castro

#' @export

downscale_bhd <- function(
  age_group_pop_macro, sex_pop_macro = NULL, population_macro,
  age_group_bhd_macro, sex_bhd_macro = NULL, bhd_macro,
  health_outcome_bhd_macro = NULL,
  age_group_micro, sex_micro = NULL, population_micro,
  geo_id_micro = NULL,
  info_pop_macro = NULL, info_bhd_macro = NULL, info_micro = NULL){

  # DATA VALIDATION: ARGUMENTS ######

  input_args_value <- list(
    age_group_pop_macro = age_group_pop_macro,
    sex_pop_macro = sex_pop_macro,
    population_macro = population_macro,
    age_group_bhd_macro = age_group_bhd_macro,
    sex_bhd_macro = sex_bhd_macro,
    bhd_macro = bhd_macro,
    health_outcome_bhd_macro = health_outcome_bhd_macro,
    age_group_micro = age_group_micro,
    sex_micro = sex_micro,
    population_micro = population_micro,
    geo_id_micro = geo_id_micro,
    info_pop_macro = info_pop_macro,
    info_bhd_macro = info_bhd_macro,
    info_micro = info_micro)

  numeric_arg_names <-
    c("age_group_pop_macro", "population_macro",
      "age_group_bhd_macro", "bhd_macro",
      "age_group_micro", "population_micro")

  ## error_if_not_numeric
  # Before the checks below, because they cannot handle text, NA or Inf.
  # Inf would otherwise give silently wrong results, e.g. bhd_micro = 0
  # if population_macro is Inf
  validate_args(
    args = input_args_value,
    arg_names = numeric_arg_names,
    is_valid = function(x){is.numeric(x) && all(is.finite(x))},
    message = "The following arguments should be numeric without NA or Inf: {arg}.",
    report = "all")

  ## error_if_na
  # For the arguments that are not numeric
  validate_args(
    args = input_args_value,
    arg_names = c("sex_pop_macro", "sex_bhd_macro", "health_outcome_bhd_macro",
                  "sex_micro", "geo_id_micro"),
    is_valid = function(x){!anyNA(x)},
    message = "The following arguments must not contain NA: {arg}.",
    report = "all")

  ## error_if_different_length
  # Within each data set, all arguments must have the same length as its
  # age groups. The optional arguments can also have one single value,
  # which then applies to all rows (e.g. geo_id_micro = "a").
  # validate_args() skips the optional arguments that are not entered (NULL).
  # The required arguments cannot: one single population for several
  # age groups would be silently repeated

  # Population at macro level
  validate_args(
    args = input_args_value,
    arg_names = "population_macro",
    is_valid = function(x){length(x) == length(age_group_pop_macro)},
    message = "{arg} must have the same length as age_group_pop_macro.")

  # NROW() is the length of a vector and the number of rows of a data frame
  validate_args(
    args = input_args_value,
    arg_names = c("sex_pop_macro", "info_pop_macro"),
    is_valid = function(x){NROW(x) %in% c(1, length(age_group_pop_macro))},
    message = "{arg} must have length 1 or the length of age_group_pop_macro.")

  # Baseline health data at macro level
  validate_args(
    args = input_args_value,
    arg_names = "bhd_macro",
    is_valid = function(x){length(x) == length(age_group_bhd_macro)},
    message = "{arg} must have the same length as age_group_bhd_macro.")

  validate_args(
    args = input_args_value,
    arg_names = c("sex_bhd_macro", "health_outcome_bhd_macro", "info_bhd_macro"),
    is_valid = function(x){NROW(x) %in% c(1, length(age_group_bhd_macro))},
    message = "{arg} must have length 1 or the length of age_group_bhd_macro.")

  # Population at micro level
  validate_args(
    args = input_args_value,
    arg_names = "population_micro",
    is_valid = function(x){length(x) == length(age_group_micro)},
    message = "{arg} must have the same length as age_group_micro.")

  validate_args(
    args = input_args_value,
    arg_names = c("sex_micro", "geo_id_micro", "info_micro"),
    is_valid = function(x){NROW(x) %in% c(1, length(age_group_micro))},
    message = "{arg} must have length 1 or the length of age_group_micro.")

  ## error_if_not_greater_than_or_equal_to_min
  # Variables that must be 0 or greater
  validate_args(
    args = input_args_value,
    arg_names = c("age_group_pop_macro", "age_group_bhd_macro", "age_group_micro",
                  "bhd_macro", "population_micro"),
    is_valid = function(x){x >= 0},
    message = "The values of {arg} must be greater than or equal to 0.")

  ## error_if_not_greater_than_min
  # population_macro must be > 0 (zero is not accepted)
  # because it is the denominator of bhd_rate_macro
  validate_args(
    args = input_args_value,
    arg_names = "population_macro",
    is_valid = function(x){x > 0},
    message = "The values of {arg} must be greater than 0.")

  ## error_if_not_whole_number
  # age_group_range assumes ages in whole years
  validate_args(
    args = input_args_value,
    arg_names = c("age_group_pop_macro", "age_group_bhd_macro", "age_group_micro"),
    is_valid = function(x){x == floor(x)},
    message = "{arg} must contain whole numeric value(s).")

  ## error_if_sex_not_entered_in_all
  # The sex columns are used to join the macro and micro data below,
  # so they are needed in all three data sets or in none
  is_sex_entered <-
    c(!is.null(sex_pop_macro), !is.null(sex_bhd_macro), !is.null(sex_micro))

  if (any(is_sex_entered) && !all(is_sex_entered)) {
    stop("sex_pop_macro, sex_bhd_macro and sex_micro must be either all entered or none.",
         call. = FALSE)
  }

  ## error_if_sex_categories_do_not_match (micro)
  # Otherwise a sex of population_micro would have no macro data to be
  # downscaled from, and the join below would fail with an unclear message
  validate_args(
    args = input_args_value,
    arg_names = "sex_micro",
    is_valid = function(x){x %in% sex_pop_macro},
    message = paste0("{arg} must only contain categories of sex_pop_macro: ",
                     toString(unique(sex_pop_macro)), "."))

  # COMPILE DATA #####
  # Compile input data in three different tables.
  # Between the two validation blocks:
  # - after the checks of the arguments, so that tibble() does not fail with
  #   an unclear message if the lengths do not fit
  # - before the checks of the tables, because these combine several
  #   arguments (e.g. sex and age group), which the tables already do.
  #   Otherwise, each check would have to build the same tables again.
  # tibble() repeats the optional arguments entered as one single value.
  # The optional arguments that are not entered are NULL and
  # tibble() does not create their columns (e.g. no column sex)

  macro_input_pop <- tibble::tibble(
    sex = if (!is.null(sex_pop_macro)) as.character(sex_pop_macro),
    age_group = age_group_pop_macro,
    population_macro = population_macro) |>
    # Columns with the prefix info_ (or one column info if a vector is entered)
    add_info(info = info_pop_macro)

  macro_input_bhd <- tibble::tibble(
    health_outcome =
      if (!is.null(health_outcome_bhd_macro)) as.character(health_outcome_bhd_macro),
    sex = if (!is.null(sex_bhd_macro)) as.character(sex_bhd_macro),
    age_group = age_group_bhd_macro,
    bhd_macro = bhd_macro) |>
    add_info(info = info_bhd_macro)

  micro_input <- tibble::tibble(
    # droplevels(): unused levels of a factor would create empty micro units
    geo_id_micro =
      if (is.factor(geo_id_micro)) droplevels(geo_id_micro) else geo_id_micro,
    sex = if (!is.null(sex_micro)) as.character(sex_micro),
    age_group = age_group_micro,
    population_micro = population_micro) |>
    add_info(info = info_micro)

  # Column to join the macro and micro data by (apart from info and age_group).
  # NULL if sex is not entered (then c() of the join columns below ignores it)
  sex_column_name <- if (!is.null(sex_micro)) "sex"

  # One table per health outcome, e.g. one for deaths and one for asthma.
  # One single table if health_outcome_bhd_macro is not entered
  bhd_macro_by_health_outcome <- dplyr::group_split(
    macro_input_bhd,
    dplyr::across(dplyr::any_of("health_outcome")))

  # DATA VALIDATION: TABLES ######
  # The checks below combine several arguments, so they use the compiled tables

  ## error_if_info_columns_do_not_match
  # The info columns are used to join the macro and micro data below.
  # A missing column would make the join fail with an unclear message
  # (e.g. info_year only in info_micro), and an additional column would
  # silently duplicate rows (e.g. info_region only in the macro data:
  # each micro row would get the rates of all regions)
  info_column_names <-
    names(dplyr::select(micro_input, dplyr::contains("info")))
  info_column_names_pop_macro <-
    names(dplyr::select(macro_input_pop, dplyr::contains("info")))
  info_column_names_bhd_macro <-
    names(dplyr::select(macro_input_bhd, dplyr::contains("info")))

  is_same_info_columns <-
    setequal(info_column_names, info_column_names_pop_macro) &&
    setequal(info_column_names, info_column_names_bhd_macro)

  if (!is_same_info_columns) {
    stop("info_pop_macro, info_bhd_macro and info_micro must have the same columns.",
         call. = FALSE)
  }

  ## error_if_duplicated
  # Otherwise the values of the same age group would be silently summed below.
  # any_of() because the optional columns only exist if entered
  id_columns_by_table <- list(
    population_macro = dplyr::select(
      macro_input_pop, dplyr::contains("info"),
      dplyr::any_of("sex"), age_group),
    bhd_macro = dplyr::select(
      macro_input_bhd, dplyr::contains("info"),
      dplyr::any_of(c("health_outcome", "sex")), age_group),
    population_micro = dplyr::select(
      micro_input, dplyr::contains("info"),
      dplyr::any_of(c("geo_id_micro", "sex")), age_group))

  tables_with_duplicates <-
    names(purrr::keep(id_columns_by_table, \(id_columns) anyDuplicated(id_columns) > 0))

  if (length(tables_with_duplicates) > 0) {
    stop(
      paste0("Each age group must appear only once in ",
             toString(tables_with_duplicates),
             " (for each sex, geo_id_micro, health_outcome_bhd_macro and info)."),
      call. = FALSE)
  }

  ## error_if_sex_categories_do_not_match (bhd)
  # Otherwise the joins below would fail with a message that does not
  # mention the arguments concerned.
  # The categories are compared for each health outcome.
  # Only if sex is entered
  is_same_sex_categories_by_health_outcome <-
    is.null(sex_bhd_macro) ||
    macro_input_bhd |>
    dplyr::summarize(
      .by = c(dplyr::any_of("health_outcome"), dplyr::contains("info")),
      is_same_sex_categories = setequal(sex, macro_input_pop$sex)) |>
    dplyr::pull(is_same_sex_categories) |>
    all()

  if (!is_same_sex_categories_by_health_outcome) {
    stop(
      paste0("sex_bhd_macro must contain the same categories as sex_pop_macro ",
             "(for each health_outcome_bhd_macro): ", toString(unique(sex_pop_macro)), "."),
      call. = FALSE)
  }

  ## error_if_info_micro_not_in_macro
  # Otherwise the micro data of a sub-group (e.g. the year 2020) would have
  # no macro data to be downscaled from and would silently disappear in the
  # join below. Only if info is entered. Joined also by sex (if entered),
  # after the sex checks, which give a more specific message.
  # bhd_macro is checked for each health outcome, e.g. an error if asthma
  # is only available for 2020
  is_info_micro_not_in_macro <-
    length(info_column_names) > 0 &&
    (nrow(dplyr::anti_join(micro_input, macro_input_pop,
                           by = c(info_column_names, sex_column_name))) > 0 ||
       purrr::some(
         bhd_macro_by_health_outcome,
         \(bhd_macro_this_outcome) nrow(dplyr::anti_join(
           micro_input, bhd_macro_this_outcome,
           by = c(info_column_names, sex_column_name))) > 0))

  if (is_info_micro_not_in_macro) {
    stop(paste0("The values of info_micro must also be in info_pop_macro and ",
                "info_bhd_macro (for each health_outcome_bhd_macro)."),
         call. = FALSE)
  }

  ## Checks of the age range ####

  # age_table_pop contains the population of the macro and the micro units in
  # one table. data_set says where each row comes from ("macro" or "micro").
  # geo_id_micro (if entered) is NA in the rows of population_macro
  age_table_pop <- dplyr::bind_rows(
    macro = macro_input_pop,
    micro = micro_input,
    .id = "data_set")

  ## error_if_population_starts_at_different_ages

  # A different start points to an error in the data.
  # One start age per data set, micro unit and sex, e.g. c(0, 0, 0, 0, 0, 0)
  # for the population by sex at macro level and in two micro units (fine),
  # or c(0, 0, 5, 0, 0, 0) if the females of one micro unit start at 5 (error)
  is_different_start_age_pop <- age_table_pop |>
    dplyr::summarize(
      .by = c(data_set, dplyr::any_of(c("geo_id_micro", "sex")),
              dplyr::contains("info")),
      start_age = min(age_group)) |>
    dplyr::pull(start_age) |>
    dplyr::n_distinct() > 1

  if (is_different_start_age_pop) {
    stop(paste0("population_macro and population_micro must start at the same ",
                "age (in all sexes and micro units)."),
         call. = FALSE)
  }

  # Since the test above passed, the minimum age is the same in all
  # combinations. Therefore, the min() can be evaluated in the whole table
  start_age_pop <- min(macro_input_pop$age_group)

  # Set to TRUE in the loop below if bhd_macro of at least one health outcome
  # starts later than the population (for the warning after the loop)
  is_population_restricted <- FALSE

  # Each health outcome can have its own age range, so the checks below are
  # done for each health outcome. For example, macro_input_bhd:
  #   health_outcome  sex       age_group
  #   "deaths"        "female"  30, 35, 40, ...
  #   "deaths"        "male"    30, 35, 40, ...
  #   "asthma"        "female"  0, 15, 65
  #   "asthma"        "male"    0, 15, 65
  # bhd_macro_this_outcome is e.g. only the rows of "deaths" in the table above
  for (bhd_macro_this_outcome in bhd_macro_by_health_outcome) {

    ## error_if_bhd_starts_at_different_ages

    # One start age per sex, e.g. c(30, 30) for deaths (fine),
    # or c(30, 25) if males start at 25 (error)
    is_different_start_age_bhd_macro <- bhd_macro_this_outcome |>
      dplyr::summarize(
        .by = c(dplyr::any_of("sex"), dplyr::contains("info")),
        start_age = min(age_group)) |>
      dplyr::pull(start_age) |>
      dplyr::n_distinct() > 1

    if (is_different_start_age_bhd_macro) {
      stop("bhd_macro must start at the same age in all sexes.",
           call. = FALSE)
    }

    # The same for all sexes (checked above), e.g. 30 for deaths
    start_age_this_outcome <- min(bhd_macro_this_outcome$age_group)

    # bhd earlier or later than pop
    is_bhd_earlier_than_pop <- start_age_this_outcome < start_age_pop
    is_bhd_later_than_pop <- start_age_this_outcome > start_age_pop

    ## error_if_population_starts_later_than_bhd

    # No rates can be obtained for the ages without population.
    # The bhd of these ages are not dropped automatically, because a later
    # start of the population can also point to an error in the data
    if (is_bhd_earlier_than_pop) {
      stop("bhd_macro must not start at a younger age than the population.",
           call. = FALSE)
    }

    # bhd are often only available for some ages (e.g. adults), whereas the
    # population is available from age 0. The younger age groups of the
    # population are then not used for this health outcome (see below)
    if (is_bhd_later_than_pop) {

      ## error_if_bhd_starts_within_age_group_of_population

      # Otherwise an age group of the population would have to be split
      # (e.g. pop 25-34 and bhd_macro starts at 30).
      # One TRUE/FALSE per data set, micro unit and sex: is 30 within one
      # of its age groups?
      # e.g. FALSE for age groups 0, 5, ..., 25, 30, 35, ... (30 is a start)
      # but TRUE for age groups 0, 15, 25, 35, ... (30 is within 25-34)
      is_pop_age_group_split_by_bhd <- age_table_pop |>
        dplyr::summarize(
          .by = c(data_set, dplyr::any_of(c("geo_id_micro", "sex")),
                  dplyr::contains("info")),
          is_split = !(start_age_this_outcome %in% age_group)) |>
        dplyr::pull(is_split) |>
        any()

      if (is_pop_age_group_split_by_bhd) {
        stop(paste0("The youngest age of bhd_macro must be the start ",
                    "of an age group of the population."),
             call. = FALSE)
      }

      is_population_restricted <- TRUE
    }
  }

  ## warning_if_population_restricted
  # After the loop, so that the warning appears only once even if several
  # health outcomes start later than the population
  if (is_population_restricted) {
    warning("The population younger than bhd_macro was not used.",
            call. = FALSE)
  }

  # DOWNSCALE #####

  # Create the two helper, internal functions (to be used further below)

  # Sum population (or bhd) of the age groups entered within each common age
  # group, e.g. population 15-19, 20-24, ..., 60-64 --> 15-64
  aggregate_to_common_age_group <- function(df, common_age_group){
    df |>
      dplyr::mutate(
        # findInterval() returns the position of the common age group
        # that contains the age group, e.g. 20 → position of 15
        age_group = common_age_group[findInterval(age_group, common_age_group)]) |>
      dplyr::summarize(
        # any_of() because each table has only some of these columns
        .by = c(dplyr::contains("info"),
                dplyr::any_of(c("health_outcome", "geo_id_micro", "sex", "age_group"))),
        dplyr::across(dplyr::any_of(c("population_macro", "bhd_macro", "population_micro")),
                      sum))
  }

  # The downscaling is done for each health outcome separately, because each
  # health outcome can have its own age groups (e.g. hospital admissions only
  # for c(0, 65)), which must not make the age groups of the others coarser
  downscale_one_health_outcome <- function(bhd_macro_this_outcome){

    # All tables and values below refer to this health outcome only

    ## Drop the population younger than bhd_macro ####
    # e.g. bhd_macro from 30: population 0-29 not used
    start_age_this_outcome <- min(bhd_macro_this_outcome$age_group)
    pop_macro_this_outcome <-
      dplyr::filter(macro_input_pop, age_group >= start_age_this_outcome)
    pop_micro_this_outcome <-
      dplyr::filter(micro_input, age_group >= start_age_this_outcome)

    ## Find the common age groups ####
    # i.e. the age groups that start in all combinations of data set,
    # micro unit, sex and info, so that no age group entered has to be split.
    # e.g. population c(0, 5, 10, 15, ...) and bhd_macro c(0, 15, 65)
    # → common age groups c(0, 15, 65)

    # All data in one table. data_set says where each row comes from.
    # geo_id_micro (if entered) is NA in the rows of pop_macro and bhd_macro
    age_table <- dplyr::bind_rows(
      pop_macro = pop_macro_this_outcome,
      bhd_macro = bhd_macro_this_outcome,
      pop_micro = pop_micro_this_outcome,
      .id = "data_set")

    # e.g. 6 for population and bhd_macro by sex and population_micro by sex
    # in one micro unit
    n_combinations <- age_table |>
      dplyr::summarize(
        n_combinations = dplyr::n_distinct(
          dplyr::pick(data_set, dplyr::any_of(c("geo_id_micro", "sex")),
                      dplyr::contains("info")))) |>
      dplyr::pull(n_combinations)

    # For each age group: is it found in all combinations?
    # e.g. age group 5 is found in the population but not in bhd_macro
    # c(0, 15, 65), so it is not in all combinations
    common_age_group <- age_table |>
      dplyr::summarize(
        .by = age_group,
        n_combinations_by_age_group = dplyr::n_distinct(
          dplyr::pick(data_set, dplyr::any_of(c("geo_id_micro", "sex")),
                      dplyr::contains("info")))) |>
      dplyr::mutate(
        is_in_all_combinations =
          n_combinations_by_age_group == n_combinations) |>
      dplyr::filter(is_in_all_combinations) |>
      dplyr::pull(age_group) |>
      # Sorted, because lead() below and findInterval() in
      # aggregate_to_common_age_group() need ascending ages
      sort()

    # Labels of the common age groups, e.g. c(0, 15, 65) → "0-14", "15-64", "65+"
    common_age_group_labels <- tibble::tibble(
      age_group = common_age_group,
      age_group_first = as.integer(common_age_group),
      # The next age group minus 1 (NA for the last age group)
      age_group_last = as.integer(dplyr::lead(common_age_group) - 1),
      age_group_range = dplyr::if_else(
        is.na(age_group_last),
        paste0(age_group_first, "+"),
        paste0(age_group_first, "-", age_group_last)))

    ## Sum population and bhd within each common age group ####
    pop_macro_this_outcome <-
      aggregate_to_common_age_group(pop_macro_this_outcome, common_age_group)
    bhd_macro_this_outcome <-
      aggregate_to_common_age_group(bhd_macro_this_outcome, common_age_group)
    pop_micro_this_outcome <-
      aggregate_to_common_age_group(pop_micro_this_outcome, common_age_group)

    ## Put the macro data together ####
    # One row per info, sex and age group
    macro_table <- dplyr::inner_join(
      pop_macro_this_outcome,
      bhd_macro_this_outcome,
      by = c(info_column_names, sex_column_name, "age_group"))

    ## Downscale ####
    # The rate of the macro unit is applied to the population of each micro
    # unit with the same info (e.g. year). Several micro units share the same
    # macro row
    dplyr::inner_join(
      pop_micro_this_outcome,
      macro_table,
      by = c(info_column_names, sex_column_name, "age_group")) |>
      dplyr::arrange(dplyr::pick(dplyr::contains("info"),
                                 dplyr::any_of(c("geo_id_micro", "sex"))),
                     age_group) |>
      dplyr::mutate(
        # Rate at macro level (e.g. deaths per inhabitant)
        bhd_rate_macro = bhd_macro / population_macro,
        # Applied to the population of the micro unit
        bhd_micro = bhd_rate_macro * population_micro) |>
      # Add labels
      dplyr::left_join(common_age_group_labels, by = "age_group")
  }

  # Use downscale_one_health_outcome() across all health outcomes
  downscaled_bhd <-
    # All results in one data frame
    purrr::map(
      bhd_macro_by_health_outcome,
      downscale_one_health_outcome) |>
    dplyr::bind_rows() |>
    # Put column health_outcome (if entered) first, then the info columns
    dplyr::relocate(dplyr::any_of("health_outcome"), dplyr::contains("info")) |>
    # Copy columns to indicate which ones are to be used in attribute_... functions
    # (as in prepare_lifetable())
    dplyr::mutate(
      population_for_attribute = population_micro,
      bhd_for_attribute = bhd_micro)

  ## warning_if_micro_larger_than_macro
  # A micro unit is expected to be part of the macro unit.
  # The only check after the calculation, because it needs the population
  # aggregated to the common age groups
  is_micro_larger_than_macro <-
    any(downscaled_bhd$population_micro > downscaled_bhd$population_macro)

  if (is_micro_larger_than_macro) {
    warning(
      paste0("population_micro is larger than population_macro in at least ",
             "one age group. Please check that the micro units are part of ",
             "the macro unit."),
      call. = FALSE)
  }

  return(downscaled_bhd)

}
