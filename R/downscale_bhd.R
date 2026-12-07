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
#' respectively. Default: "unspecified", i.e. no stratification by sex.
#' If entered, all three have to be entered. \emph{Optional arguments.}
#' @param population_macro,population_micro \code{Numeric vector} referring to
#' the population at macro level and micro level, respectively,
#' by age group (and optionally by sex).
#' @param bhd_macro \code{Numeric vector} referring to the baseline health data
#' (e.g. deaths) at macro level by age group (and optionally by sex).
#' @param health_outcome \code{String vector} specifying the health outcome of each
#' value of \code{bhd_macro}. It enables the downscaling of several health
#' outcomes at once with the same population data. Default: "unspecified",
#' i.e. one single health outcome. \emph{Optional argument.}
#' @param geo_id_micro \code{Numeric vector} or \code{string vector} specifying
#' the unique ID codes of each micro unit (one value per element of
#' \code{population_micro}). Default: "unspecified", i.e. one single micro
#' unit. \emph{Optional argument.}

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
#' applies to all elements (e.g. the default
#' \code{sex_pop_macro = "unspecified"}).
#'
#' \strong{Different age groups}
#'
#' \code{population_macro}, \code{bhd_macro} and \code{population_micro} can be
#' entered with different age groups. Before the calculation, all three are
#' aggregated to the finest age groups that are common to all of them.
#' For example, age groups starting at c(0, 15, 65) and c(0, 10, 20, 65)
#' result in age groups starting at c(0, 65). If several health outcomes are
#' entered, the common age groups (and the age range) are determined for each
#' health outcome separately.
#'
#' The population of the macro and the micro units has to start at the same
#' age. The baseline health data can start at a higher age, e.g. if they are
#' only available for adults, but this age has to be the start of an age
#' group of the population. The younger age groups of the population are
#' then not used (with a warning).
#'
#' \strong{Methodology}
#'
#' The baseline health data of the micro units are obtained by applying the
#' age- (and sex-) specific health rates (i.e. cases per inhabitant) at the
#' macro level to the age- (and sex-) specific population of the micro units:
#'
#' \deqn{bhd_{micro,i} = \frac{bhd_{macro,i}}{population_{macro,i}} \times population_{micro,i}}
#'
#' where \eqn{i} is the age group (and sex).
#'
#' The approach can be used when baseline health data are not available at
#' the micro level of the assessment. It assumes that the age- (and sex-)
#' specific rates are the same in the micro units as in the corresponding
#' macro unit. Local differences in the rates (e.g. due to socio-economic
#' factors) are not reflected. This can lead to an over- or underestimation
#' of the baseline health data in single micro units
#' \insertCite{Kheirbek2013_aqah}{healthiar}.
#' The approach is therefore more suitable to estimate the health impacts of
#' all micro units together than to compare single micro units. Whenever
#' baseline health data are available at the micro level, they should be
#' preferred.
#'
#' The function returns point estimates without uncertainty. In micro units
#' with a small population, the actual number of cases can differ
#' considerably from the downscaled value due to random variation.
#'
#' Each micro unit is calculated separately. Therefore, the micro units are
#' not required to cover the whole macro unit, i.e. their baseline health
#' data do not need to add up to \code{bhd_macro}.
#'
#' Detailed information about the methodology (including equations)
#' is available in the package vignette.
#' More specifically, see chapters:
#' \itemize{
#'  \item \href{https://swisstph.github.io/healthiar/articles/intro_to_healthiar.html#downscaling}{Downscaling}}

# VALUE ########################################################################
#' @returns This function returns a \code{tibble} containing the columns:
#' \itemize{
#'  \item \code{population_for_attribute} (\code{numeric}) containing the
#'  population of the micro units by (common) age group (and sex)
#'  \item \code{bhd_for_attribute} (\code{numeric}) containing the downscaled
#'  baseline health data of the micro units by (common) age group (and sex)
#'  \item \code{pop_ratio} (\code{numeric}) containing the ratio
#'  \code{population_micro / population_macro}
#'  \item and more columns containing input data or results, e.g.
#'  \code{health_outcome}, \code{geo_id_micro} and \code{age_group_range}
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
#'   health_outcome = c("deaths", "deaths", "deaths",
#'                      "hospital_admissions", "hospital_admissions"),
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
  age_group_pop_macro, sex_pop_macro = "unspecified", population_macro,
  age_group_bhd_macro, sex_bhd_macro = "unspecified", bhd_macro,
  health_outcome = "unspecified",
  age_group_micro, sex_micro = "unspecified", population_micro,
  geo_id_micro = "unspecified"){

  # To name the health outcome in the messages below only if entered.
  # missing() is TRUE if the default is used, so that a health outcome
  # entered as "unspecified" is also named
  is_health_outcome_entered <- !missing(health_outcome)

  # DATA VALIDATION ######

  input_args_value <- list(
    age_group_pop_macro = age_group_pop_macro,
    sex_pop_macro = sex_pop_macro,
    population_macro = population_macro,
    age_group_bhd_macro = age_group_bhd_macro,
    sex_bhd_macro = sex_bhd_macro,
    bhd_macro = bhd_macro,
    health_outcome = health_outcome,
    age_group_micro = age_group_micro,
    sex_micro = sex_micro,
    population_micro = population_micro,
    geo_id_micro = geo_id_micro)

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
    arg_names = c("sex_pop_macro", "sex_bhd_macro", "health_outcome",
                  "sex_micro", "geo_id_micro"),
    is_valid = function(x){!anyNA(x)},
    message = "The following arguments must not contain NA: {arg}.",
    report = "all")

  ## error_if_different_length
  # Within each data set, all arguments must have the same length as its
  # age groups. The optional arguments can also have one single value,
  # which then applies to all rows (e.g. the default sex = "unspecified").
  # The required arguments cannot: one single population for several
  # age groups would be silently repeated

  # Population at macro level
  validate_args(
    args = input_args_value,
    arg_names = "population_macro",
    is_valid = function(x){length(x) == length(age_group_pop_macro)},
    message = "{arg} must have the same length as age_group_pop_macro.")

  validate_args(
    args = input_args_value,
    arg_names = "sex_pop_macro",
    is_valid = function(x){length(x) %in% c(1, length(age_group_pop_macro))},
    message = "{arg} must have length 1 or the length of age_group_pop_macro.")

  # Baseline health data at macro level
  validate_args(
    args = input_args_value,
    arg_names = "bhd_macro",
    is_valid = function(x){length(x) == length(age_group_bhd_macro)},
    message = "{arg} must have the same length as age_group_bhd_macro.")

  validate_args(
    args = input_args_value,
    arg_names = c("sex_bhd_macro", "health_outcome"),
    is_valid = function(x){length(x) %in% c(1, length(age_group_bhd_macro))},
    message = "{arg} must have length 1 or the length of age_group_bhd_macro.")

  # Population at micro level
  validate_args(
    args = input_args_value,
    arg_names = "population_micro",
    is_valid = function(x){length(x) == length(age_group_micro)},
    message = "{arg} must have the same length as age_group_micro.")

  validate_args(
    args = input_args_value,
    arg_names = c("sex_micro", "geo_id_micro"),
    is_valid = function(x){length(x) %in% c(1, length(age_group_micro))},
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
  # because it is the denominator of pop_ratio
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

  ## error_if_duplicated
  # Otherwise the values of the same age group would be silently summed below.
  # A dedicated check (and not validate_args()) because it combines several
  # arguments of each data set (age group, sex, health outcome, micro unit).
  # data.frame() repeats the optional arguments entered as one single value
  id_args_by_data_set <- list(
    population_macro = data.frame(sex_pop_macro, age_group_pop_macro),
    bhd_macro = data.frame(health_outcome, sex_bhd_macro, age_group_bhd_macro),
    population_micro = data.frame(geo_id_micro, sex_micro, age_group_micro))

  data_sets_with_duplicates <-
    names(purrr::keep(id_args_by_data_set, \(id_args) anyDuplicated(id_args) > 0))

  if (length(data_sets_with_duplicates) > 0) {
    stop(
      paste0("Each age group must appear only once in ",
             toString(data_sets_with_duplicates),
             " (for each sex, geo_id_micro and health_outcome)."),
      call. = FALSE)
  }

  ## error_if_sex_categories_do_not_match
  # Otherwise the joins below would fail with a message that does not
  # mention the arguments concerned.
  # A dedicated check (and not validate_args()) for sex_bhd_macro because
  # its categories are compared for each health outcome
  is_same_sex_categories_by_health_outcome <-
    data.frame(health_outcome, sex = sex_bhd_macro) |>
    dplyr::summarize(
      .by = health_outcome,
      is_same_sex_categories = setequal(sex, sex_pop_macro)) |>
    dplyr::pull(is_same_sex_categories)

  if (!all(is_same_sex_categories_by_health_outcome)) {
    stop(
      paste0("sex_bhd_macro must contain the same categories as sex_pop_macro ",
             "(for each health_outcome): ", toString(unique(sex_pop_macro)), "."),
      call. = FALSE)
  }

  validate_args(
    args = input_args_value,
    arg_names = "sex_micro",
    is_valid = function(x){x %in% sex_pop_macro},
    message = paste0("{arg} must only contain categories of sex_pop_macro: ",
                     toString(unique(sex_pop_macro)), "."))

  ## error_if_population_starts_at_different_ages
  # The population of the macro and the micro units is expected to cover
  # the same ages. A different start points to an error in the data.
  # A dedicated check (and not validate_args()) because it combines
  # age_group_pop_macro and age_group_micro and the message lists the ages
  start_age_per_subgroup_pop <-
    c(data.frame(sex = sex_pop_macro, age_group = age_group_pop_macro) |>
        dplyr::summarize(.by = sex, start_age = min(age_group)) |>
        dplyr::pull(start_age),
      data.frame(geo_id_micro, sex = sex_micro, age_group = age_group_micro) |>
        dplyr::summarize(.by = c(geo_id_micro, sex), start_age = min(age_group)) |>
        dplyr::pull(start_age))

  if (dplyr::n_distinct(start_age_per_subgroup_pop) != 1) {
    stop(
      paste0("The youngest age group must start at the same age in ",
             "age_group_pop_macro and age_group_micro ",
             "(for all sexes and micro units). ",
             "The youngest age groups entered start at: ",
             toString(sort(unique(start_age_per_subgroup_pop))), "."),
      call. = FALSE)
  }

  # The same for all sexes and micro units (checked above)
  start_age_pop <- min(age_group_pop_macro)

  # Age range of bhd_macro for each health outcome separately (see below)
  ages_bhd_macro <-
    # data.frame() repeats the optional arguments entered as one single value
    data.frame(health_outcome, sex = sex_bhd_macro, age_group = age_group_bhd_macro)

  # A for loop (and not purrr) because purrr wraps the error messages in
  # technical information
  for (h in unique(health_outcome)) {

    # Text to name the health outcome in the messages below (only if entered)
    for_health_outcome <-
      if (is_health_outcome_entered) {
        paste0(" for health outcome \"", h, "\"")
      } else {
        ""
      }

    start_age_per_sex_bhd_macro <-
      ages_bhd_macro |>
      dplyr::filter(health_outcome == h) |>
      dplyr::summarize(.by = sex, start_age = min(age_group)) |>
      dplyr::pull(start_age)

    ## error_if_bhd_starts_at_different_ages
    if (dplyr::n_distinct(start_age_per_sex_bhd_macro) != 1) {
      stop(
        paste0("The youngest age group of age_group_bhd_macro must start ",
               "at the same age for all sexes", for_health_outcome, ". ",
               "The youngest age groups entered start at: ",
               toString(sort(unique(start_age_per_sex_bhd_macro))), "."),
        call. = FALSE)
    }

    # The same for all sexes (checked above)
    start_age_bhd_macro <- min(age_group_bhd_macro[health_outcome == h])

    ## error_if_population_starts_later_than_bhd
    # No rates can be obtained for the ages without population.
    # The bhd of these ages are not dropped automatically, because a later
    # start of the population can also point to an error in the data
    if (start_age_pop > start_age_bhd_macro) {
      stop(
        paste0("The population starts at age ", start_age_pop,
               ", but bhd_macro starts at age ", start_age_bhd_macro,
               for_health_outcome, ". ",
               "The population must start at the same age as bhd_macro or earlier. ",
               "Please remove the age groups below ", start_age_pop,
               " from bhd_macro or enter the population from age ",
               start_age_bhd_macro, " on."),
        call. = FALSE)
    }

    # bhd are often only available for some ages (e.g. adults), whereas the
    # population is available from age 0. The younger age groups of the
    # population are then not used for this health outcome (see below)
    if (start_age_pop < start_age_bhd_macro) {

      ## error_if_bhd_starts_within_age_group_of_population
      # Otherwise an age group of the population would have to be split
      is_limit_in_all_pop <-
        all(c(data.frame(sex = sex_pop_macro, age_group = age_group_pop_macro) |>
                dplyr::summarize(
                  .by = sex,
                  has_limit = start_age_bhd_macro %in% age_group) |>
                dplyr::pull(has_limit),
              data.frame(geo_id_micro, sex = sex_micro, age_group = age_group_micro) |>
                dplyr::summarize(
                  .by = c(geo_id_micro, sex),
                  has_limit = start_age_bhd_macro %in% age_group) |>
                dplyr::pull(has_limit)))

      if (!is_limit_in_all_pop) {
        stop(
          paste0("bhd_macro starts at age ", start_age_bhd_macro,
                 for_health_outcome,
                 ", which is not the start of an age group in ",
                 "age_group_pop_macro and age_group_micro. ",
                 "The population can only be restricted to the ages of ",
                 "bhd_macro if age ", start_age_bhd_macro,
                 " is the start of an age group of the population."),
          call. = FALSE)
      }

      ## warning_if_population_restricted
      warning(
        paste0("bhd_macro starts at age ", start_age_bhd_macro,
               for_health_outcome, ". ",
               "The age groups of population_macro and population_micro ",
               "below ", start_age_bhd_macro, " were not used",
               if (is_health_outcome_entered) " for this health outcome", "."),
        call. = FALSE)
    }
  }

  # COMPILE DATA #####
  # Compile input data in three different tables

  macro_input_pop <- tibble::tibble(
    sex = as.character(sex_pop_macro),
    age_group = age_group_pop_macro,
    population_macro = population_macro
  )

  macro_input_bhd <- tibble::tibble(
    health_outcome = health_outcome,
    sex = as.character(sex_bhd_macro),
    age_group = age_group_bhd_macro,
    bhd_macro = bhd_macro
  )


  micro_input <- tibble::tibble(
    # droplevels(): unused levels of a factor would create empty micro units
    geo_id_micro =
      if (is.factor(geo_id_micro)) droplevels(geo_id_micro) else geo_id_micro,
    sex = as.character(sex_micro),
    age_group = age_group_micro,
    population_micro = population_micro)


  # The downscaling is done for each health outcome separately, so that the
  # common age groups (see below) are determined for each health outcome
  # separately. Otherwise a health outcome with coarse age groups
  # (e.g. hospital admissions only for c(0, 65)) would make the age groups of
  # all other health outcomes coarser
  downscale_one_health_outcome <- function(macro_input_bhd){

    ## Restrict the population to the age range of bhd ####
    # bhd are often only available for some ages (e.g. adults), whereas the
    # population is available from age 0. The younger age groups of the
    # population are then not used for this health outcome.
    # The age ranges were checked in the data validation above
    start_age_bhd_macro <- min(macro_input_bhd$age_group)

    if (start_age_pop < start_age_bhd_macro) {

      # Local copies, so that the other health outcomes keep the whole
      # population
      macro_input_pop <-
        dplyr::filter(macro_input_pop, age_group >= start_age_bhd_macro)
      micro_input <-
        dplyr::filter(micro_input, age_group >= start_age_bhd_macro)
    }

    ## Common age groups ####

    # Age groups of each data set, sex and micro unit separately,
    # because the age groups may differ between them.
    # After the checks above, all of them start at the same age
    age_groups_by_subgroup <-
      c(split(macro_input_pop$age_group, macro_input_pop$sex),
        split(macro_input_bhd$age_group, macro_input_bhd$sex),
        split(micro_input$age_group,
              list(micro_input$geo_id_micro, micro_input$sex),
              drop = TRUE))

    # The common age groups are those whose limits are present in all data sets.
    # The intersection is taken for each data set, sex and micro unit separately.
    # Taking only the unique ages of the whole data set would not be enough:
    # e.g. if males have c(0, 15) and females c(0, 10), the age group [0, 15)
    # of males would be split at 10, which is not possible without assumptions.
    # Because every common limit is also a limit in each subgroup, each age group
    # of the input data lies entirely within one common age group
    common_age_group <-
      Reduce(intersect, age_groups_by_subgroup) |>
      sort()

    # Sum population (and bhd) across the age groups of the input data
    # that belong to the same common age group
    aggregate_to_common_age_group <- function(df){
      df |>
        dplyr::mutate(
          # findInterval() returns the position of the common age group
          # that contains the age group
          age_group = common_age_group[findInterval(age_group, common_age_group)]) |>
        dplyr::summarize(
          # any_of() because only micro_input has geo_id_micro
          .by = dplyr::any_of(c("geo_id_micro", "sex", "age_group")),
          dplyr::across(dplyr::any_of(c("population_macro", "bhd_macro", "population_micro")),
                        sum))
    }

    # After the aggregation, all data sets have the same age groups for each sex
    # (all of them contain the common limits and start at the same age),
    # so each row finds exactly one partner in the joins below.
    # relationship makes the join fail instead of multiplying rows.
    # unmatched makes the join fail instead of silently dropping rows or
    # producing NA, e.g. if sex is entered for one data set but not for the
    # others. inner_join() (and not left_join()) because only there unmatched
    # can check the rows of both tables
    macro_input <-
      dplyr::inner_join(
        aggregate_to_common_age_group(macro_input_pop),
        aggregate_to_common_age_group(macro_input_bhd),
        by = c("sex", "age_group"),
        relationship = "one-to-one",
        unmatched = "error")

    # Join micro_input and macro_input
    # Every row of micro_input needs a partner in macro_input ("error"),
    # but not the other way round ("drop"), e.g. if the micro unit is entered
    # only for one sex.
    # "many-to-one" because several micro units share the same row of macro_input
    downscaled_one_health_outcome <-
      dplyr::inner_join(
        aggregate_to_common_age_group(micro_input),
        macro_input,
        by = c("sex", "age_group"),
        relationship = "many-to-one",
        unmatched = c("error", "drop")) |>
      # Sort for lead() below
      dplyr::arrange(geo_id_micro, sex, age_group) |>
      # And get ratio and downscaled bhd
      dplyr::mutate(
        pop_ratio = population_micro / population_macro,
        bhd_micro = bhd_macro * pop_ratio) |>
      # Add age_group_last and age_group_range
      # Group by micro unit and sex to ensure that the last age group age is NA
      dplyr::group_by(geo_id_micro, sex) |>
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

    return(downscaled_one_health_outcome)
  }

  # split() creates one table of bhd_macro per health outcome.
  # .id adds the name of each table (i.e. the health outcome) as first column.
  # The column health_outcome is removed from the input of
  # downscale_one_health_outcome() because it is identical in all rows there.
  # drop = TRUE: no empty table for unused levels if health_outcome is a factor
  macro_input_bhd_by_health_outcome <-
    split(dplyr::select(macro_input_bhd, -health_outcome),
          macro_input_bhd$health_outcome,
          drop = TRUE)

  downscaled_bhd <-
    # purrr::map() keeps the names of the list, i.e. the health outcomes
    purrr::map(macro_input_bhd_by_health_outcome, downscale_one_health_outcome) |>
    dplyr::bind_rows(.id = "health_outcome") |>
    # Copy columns to indicate which ones are to be used in attribute_... functions
    # (as in prepare_lifetable())
    dplyr::mutate(
      population_for_attribute = population_micro,
      bhd_for_attribute = bhd_micro)

  ## warning_if_micro_larger_than_macro
  # A micro unit is expected to be part of the macro unit.
  # The only check after the calculation, because it needs the population
  # aggregated to the common age groups (pop_ratio)
  if (any(downscaled_bhd$pop_ratio > 1)) {
    warning(
      paste0("population_micro is larger than population_macro in at least ",
             "one age group. Please check that the micro units are part of ",
             "the macro unit."),
      call. = FALSE)
  }

  return(downscaled_bhd)


}
