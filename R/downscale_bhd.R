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

  # DATA VALIDATION: ARGUMENTS ######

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
  # before the checks of the tables, because these combine several
  # arguments (e.g. sex and age group), which the tables already do.
  # Otherwise, each check would have to build the same tables again
  # tibble() repeats the optional arguments entered as one single value

  macro_input_pop <- tibble::tibble(
    sex = as.character(sex_pop_macro),
    age_group = age_group_pop_macro,
    population_macro = population_macro)

  macro_input_bhd <- tibble::tibble(
    health_outcome = as.character(health_outcome),
    sex = as.character(sex_bhd_macro),
    age_group = age_group_bhd_macro,
    bhd_macro = bhd_macro)

  micro_input <- tibble::tibble(
    # droplevels(): unused levels of a factor would create empty micro units
    geo_id_micro =
      if (is.factor(geo_id_micro)) droplevels(geo_id_micro) else geo_id_micro,
    sex = as.character(sex_micro),
    age_group = age_group_micro,
    population_micro = population_micro)

  # DATA VALIDATION: TABLES ######
  # The checks below combine several arguments, so they use the compiled tables

  ## error_if_duplicated
  # Otherwise the values of the same age group would be silently summed below
  id_columns_by_table <- list(
    population_macro = dplyr::select(macro_input_pop, sex, age_group),
    bhd_macro = dplyr::select(macro_input_bhd, health_outcome, sex, age_group),
    population_micro = dplyr::select(micro_input, geo_id_micro, sex, age_group))

  tables_with_duplicates <-
    names(purrr::keep(id_columns_by_table, \(id_columns) anyDuplicated(id_columns) > 0))

  if (length(tables_with_duplicates) > 0) {
    stop(
      paste0("Each age group must appear only once in ",
             toString(tables_with_duplicates),
             " (for each sex, geo_id_micro and health_outcome)."),
      call. = FALSE)
  }

  ## error_if_sex_categories_do_not_match (bhd)
  # Otherwise the joins below would fail with a message that does not
  # mention the arguments concerned.
  # The categories are compared for each health outcome
  is_same_sex_categories_by_health_outcome <- macro_input_bhd |>
    dplyr::summarize(
      .by = health_outcome,
      is_same_sex_categories = setequal(sex, macro_input_pop$sex)) |>
    dplyr::pull(is_same_sex_categories)

  if (!all(is_same_sex_categories_by_health_outcome)) {
    stop(
      paste0("sex_bhd_macro must contain the same categories as sex_pop_macro ",
             "(for each health_outcome): ", toString(unique(sex_pop_macro)), "."),
      call. = FALSE)
  }

  ## Checks of the age range ####

  # age_table_pop contains the age groups of the population, macro and micro.
  # Each row is labelled with the subgroup it belongs to,
  # i.e. the combination of data set, micro unit and sex. For example:
  #   subgroup                       age_group
  #   "pop macro female"             0, 5, 10, ...
  #   "pop macro male"               0, 5, 10, ...
  #   "pop micro district_1 female"  0, 5, 10, ...
  #   "pop micro district_1 male"    0, 5, 10, ...
  #   "pop micro district_2 female"  0, 5, 10, ...
  #   "pop micro district_2 male"    0, 5, 10, ...
  # Simplified: in the real table each age group is a row, so subgroup repeats
  age_table_pop <- dplyr::bind_rows(
    data.frame(subgroup = paste("pop macro", macro_input_pop$sex),
               age_group = macro_input_pop$age_group),
    data.frame(subgroup = paste("pop micro", micro_input$geo_id_micro, micro_input$sex),
               age_group = micro_input$age_group))

  ## error_if_population_starts_at_different_ages

  # A different start points to an error in the data.
  # One start age per subgroup, e.g. c(0, 0, 0, 0, 0, 0) for the six
  # subgroups above (fine), or c(0, 0, 5, 0, 0, 0) if district_1 female
  # starts at 5 (error)
  is_different_start_age_pop <- age_table_pop |>
    dplyr::summarize(.by = subgroup, start_age = min(age_group)) |>
    dplyr::pull(start_age) |>
    dplyr::n_distinct() > 1

  if (is_different_start_age_pop) {
    stop("The population must start at the same age in all sexes and micro units.",
         call. = FALSE)
  }

  # Since the test above passed, the minimum age is the same in all subgroups.
  # Therefore, the min() can be evaluated in the whole table
  start_age_pop <- min(macro_input_pop$age_group)

  # Each health outcome can have its own age range, so the checks below are
  # done for each health outcome. For example, macro_input_bhd:
  #   health_outcome  sex       age_group
  #   "deaths"        "female"  30, 35, 40, ...
  #   "deaths"        "male"    30, 35, 40, ...
  #   "asthma"        "female"  0, 15, 65
  #   "asthma"        "male"    0, 15, 65
  for (h in unique(macro_input_bhd$health_outcome)) {

    # e.g. only the rows of "deaths" in the table above
    bhd_macro_table <- dplyr::filter(macro_input_bhd, health_outcome == h)

    ## error_if_bhd_starts_at_different_ages

    # One start age per sex, e.g. c(30, 30) for deaths (fine),
    # or c(30, 25) if males start at 25 (error)
    is_different_start_age_bhd_macro <- bhd_macro_table |>
      dplyr::summarize(.by = sex, start_age = min(age_group)) |>
      dplyr::pull(start_age) |>
      dplyr::n_distinct() > 1

    if (is_different_start_age_bhd_macro) {
      stop("bhd_macro must start at the same age in all sexes.",
           call. = FALSE)
    }

    # The same for all sexes (checked above), e.g. 30 for deaths
    start_age_bhd_macro <- min(bhd_macro_table$age_group)

    # bhd earlier or later than pop
    is_bhd_earlier_than_pop <- start_age_bhd_macro < start_age_pop
    is_bhd_later_than_pop <- start_age_bhd_macro > start_age_pop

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
      # One TRUE/FALSE per subgroup: is 30 within one of its age groups?
      # e.g. FALSE for age groups 0, 5, ..., 25, 30, 35, ... (30 is a start)
      # but TRUE for age groups 0, 15, 25, 35, ... (30 is within 25-34)
      is_pop_age_group_split_by_bhd <- age_table_pop |>
        dplyr::summarize(
          .by = subgroup,
          is_split = !(start_age_bhd_macro %in% age_group)) |>
        dplyr::pull(is_split) |>
        any()

      if (is_pop_age_group_split_by_bhd) {
        stop(paste0("The youngest age of bhd_macro must be the start ",
                    "of an age group of the population."),
             call. = FALSE)
      }

      ## warning_if_population_restricted
      warning("The population younger than bhd_macro was not used.",
              call. = FALSE)
    }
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
        .by = dplyr::any_of(c("health_outcome", "geo_id_micro", "sex", "age_group")),
        dplyr::across(dplyr::any_of(c("population_macro", "bhd_macro", "population_micro")),
                      sum))
  }

  # The downscaling is done for each health outcome separately, because each
  # health outcome can have its own age groups (e.g. hospital admissions only
  # for c(0, 65)), which must not make the age groups of the others coarser
  downscale_one_health_outcome <- function(this_health_outcome){

    bhd_macro_table <- dplyr::filter(macro_input_bhd, health_outcome == this_health_outcome)

    ## Drop the population younger than bhd_macro ####
    # e.g. bhd_macro from 30: population 0-29 not used
    start_age_bhd_macro <- min(bhd_macro_table$age_group)
    pop_macro_table <- dplyr::filter(macro_input_pop, age_group >= start_age_bhd_macro)
    pop_micro_table <- dplyr::filter(micro_input, age_group >= start_age_bhd_macro)

    ## Find the common age groups ####
    # i.e. the age groups that start in all subgroups (data set, micro unit
    # and sex), so that no age group entered has to be split.
    # e.g. population c(0, 5, 10, 15, ...) and bhd_macro c(0, 15, 65)
    # → common age groups c(0, 15, 65)
    age_table <- dplyr::bind_rows(
      data.frame(subgroup = paste("pop macro", pop_macro_table$sex),
                 age_group = pop_macro_table$age_group),
      data.frame(subgroup = paste("bhd macro", bhd_macro_table$sex),
                 age_group = bhd_macro_table$age_group),
      data.frame(subgroup = paste("pop micro", pop_micro_table$geo_id_micro,
                                  pop_micro_table$sex),
                 age_group = pop_micro_table$age_group))

    n_subgroups <- dplyr::n_distinct(age_table$subgroup)

    # Each age group appears only once per subgroup (checked above),
    # so an age group in all subgroups is counted n_subgroups times
    common_age_group <- age_table |>
      dplyr::count(age_group) |>
      dplyr::filter(n == n_subgroups) |>
      dplyr::pull(age_group)

    ## Sum population and bhd within each common age group ####
    pop_macro_table <- aggregate_to_common_age_group(pop_macro_table, common_age_group)
    bhd_macro_table <- aggregate_to_common_age_group(bhd_macro_table, common_age_group)
    pop_micro_table <- aggregate_to_common_age_group(pop_micro_table, common_age_group)

    ## Put the macro data together ####
    # One row per sex and age group.
    # relationship and unmatched make the join fail instead of silently
    # multiplying, dropping or adding rows with NA
    macro_table <- dplyr::inner_join(
      pop_macro_table, bhd_macro_table,
      by = c("sex", "age_group"),
      relationship = "one-to-one",
      unmatched = "error")

    ## Downscale ####
    # Each micro unit gets the bhd of the macro unit in proportion to its
    # population. Several micro units share the same macro row ("many-to-one").
    # Each micro row needs a macro row ("error"), but not the other way round
    # ("drop"), e.g. if the micro units are entered only for one sex
    dplyr::inner_join(
      pop_micro_table, macro_table,
      by = c("sex", "age_group"),
      relationship = "many-to-one",
      unmatched = c("error", "drop")) |>
      dplyr::arrange(geo_id_micro, sex, age_group) |>
      dplyr::mutate(
        pop_ratio = population_micro / population_macro,
        bhd_micro = bhd_macro * pop_ratio)
  }
  
  # Use downscale_one_health_outcome() across all health outcomes
  downscaled_bhd <-
    purrr::map(unique(macro_input_bhd$health_outcome), downscale_one_health_outcome) |>
    dplyr::bind_rows() |>
    dplyr::relocate(health_outcome) |> 
    ## Labels of the age groups ####
    # e.g. age groups c(0, 15, 65) → "0-14", "15-64", "65+"
    dplyr::mutate(
      .by = c(health_outcome, geo_id_micro, sex),
      age_group_first = as.integer(age_group),
      # The next age group minus 1 (NA for the last age group)
      age_group_last = as.integer(dplyr::lead(age_group) - 1),
      age_group_range = dplyr::if_else(
        is.na(age_group_last),
        paste0(age_group_first, "+"),
        paste0(age_group_first, "-", age_group_last))) |>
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
