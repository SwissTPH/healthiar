#' Check the input_args data of attribute_master()

# DESCRIPTION ##################################################################
#' @description
#' Check the input_args data in attribute_master() and provides specific warnings or errors if needed.

# ARGUMENTS ####################################################################
#' @param input_args \code{List} with the argument names and values entered in the function.
#' @param is_lifetable \code{Boolean} INTERNAL argument specifying if the life table approach is applied (TRUE) or not (FALSE)

# VALUE ########################################################################
#' @returns This function returns warning or error messages if needed.

#' @author Alberto Castro & Axel Luyten

#' @keywords internal

validate_input_attribute <-
  function(input_args, is_lifetable){

    # Relevant variables ###########

    input_args_value <- input_args$value

    arg_names_passed <-
      purrr::keep(input_args$is_entered_by_user, ~.x) |>
      names()

    # ci_suffix to avoid repetitions
    ci_suffix <- c("_central", "_lower", "_upper")

    # Arguments
    args <- names(input_args_value )

    ci_args <- args[grep("_central|_lower|_upper", args)]

    ci_args_wo_eq <- ci_args[!grepl("erf_eq", ci_args)]

    numeric_args <-
      c(ci_args_wo_eq,
        "prop_pop_exp", "pop_exp", "rr_increment", "population", "threshold",
        "year_of_analysis", "time_horizon", "min_age", "max_age",
        "fraction_lived")

    # Only if is_lifetable, then age_group is numeric.
    # Otherwise, it can be a string e.g. for socialize()
    if(is_lifetable){
      numeric_args <- c(numeric_args, "age_group")
    }

    boolean_args <- "is_lifetable"

    options_of_categorical_args <-
      list(
        approach_risk = c("relative_risk", "absolute_risk"),
        erf_shape = c("linear", "log_linear", "log_log", "linear_log"),
        approach_exposure = c("single_year", "constant"),
        approach_newborns = c("without_newborns", "with_newborns")
      )

    categorical_args <- names(options_of_categorical_args)

    # health_outcome is not validated together with the other categorical
    # arguments above because these options only apply to the life table
    # approach. In attribute_health() health_outcome may be free text
    options_of_health_outcome <- c("deaths", "yll")

    lifetable_args_with_values_above_0 <- "population"  

    lifetable_args_with_values_0_or_above <-
      c("bhd_central", "bhd_lower", "bhd_upper", "fraction_lived")


    # Only needed where the number of non-NULL arguments matters
    # (the _ci prefixes below) or where non-NULL counts as entered
    # (validate_arg_pair). The validate_args() calls do NOT need it because
    # validate_args() skips the NULL arguments itself
    arg_names_available <-
      purrr::keep(input_args_value, ~!is.null(.x)) |>
      names()


    # Define approach_risk here because in the life table approach
    # approach_risk can only be relative_risk
    # and it is defined at the level of attribute_master()
    # and therefore not available input_args

    if(is_lifetable) {
      approach_risk <- "relative_risk"
      # Otherwise what is entered in input_args
      }else{ approach_risk <- input_args_value[["approach_risk"]]}


    # Functions and calls ###########

    ## Errors #####

    ### error_if_var_1_but_not_var_2 #####

    # Create validate_arg_pair() for checks that do not depend on the
    # VALUES of an argument but on WHICH arguments were entered.
    # present_arg_names: the names that count as entered, i.e. arg_names_passed
    # if a default value must not count and arg_names_available if any non-NULL
    # value counts.
    # relation: the relation that must hold between the two arguments.

    validate_arg_pair <-
      function(present_arg_names, arg_names, relation, message, type = "error"){

        is_present <- arg_names %in% present_arg_names

        is_valid <-
          switch(
            relation,
            # The two arguments exclude each other
            "not_both" = !all(is_present),
            # The first argument cannot be used without the second one
            "requires" = !is_present[1] || is_present[2],
            # Either both arguments or none of them
            "both_or_none" = is_present[1] == is_present[2])

        if(!is_valid){

          text <- gsub("{arg_1}", arg_names[1], message, fixed = TRUE)
          text <- gsub("{arg_2}", arg_names[2], text, fixed = TRUE)

          if(type == "error"){
            stop(text, call. = FALSE)
          } else if (type == "warning"){
            warning(text, call. = FALSE)
          }
        }
      }


    # If users enter a value for geo_id_macro but not for geo_id_micro
    # the impact cannot be grouped accordingly (multiple geo_id_micro are needed)
    # arg_names_passed in case that there is a default value (safer)
    validate_arg_pair(
      present_arg_names = arg_names_passed,
      arg_names = c("geo_id_macro", "geo_id_micro"),
      relation = "requires",
      message = "If you do not pass a value for {arg_2}, you cannot use {arg_1}.")


    ### error_if_not_numeric #####

    # Find the arguments that should be numeric but are not
    # report = "all" (and not the default "first") because it is expected to
    # review quite a lot of arguments here
    # and it is nice to have all incorrect args at once
    # NA is allowed in _lower and _upper: it means no uncertainty for this row,
    # so its lower and upper impacts are NA.
    # Therefore, the checks below on _lower and _upper accept NA
    bound_args <- grep("_lower$|_upper$", numeric_args, value = TRUE)

    validate_args(
      args = input_args_value,
      arg_names = setdiff(numeric_args, bound_args),
      is_valid = function(x){is.numeric(x) & !is.na(x)},
      message = "The following arguments should be numeric without NAs: {arg}.",
      report = "all")

    validate_args(
      args = input_args_value,
      arg_names = bound_args,
      # NaN is not allowed, because the sums ignore NaN (see collapse_df_by_group()),
      # so the row would be silently left out of the lower and upper totals
      is_valid = function(x){!is.nan(x) & (is.numeric(x) | is.na(x))},
      message = "The following arguments should be numeric (NA allowed, but not NaN): {arg}.",
      report = "all")


    ### error_if_not_an_option #####
    # One call per argument (and not one call with all of them) because
    # the options and therefore also the message differ per argument.
    # In this way the users see the options of the argument they got wrong
    # instead of the options of all categorical arguments at once

    for (x in categorical_args) {

      var_options <- options_of_categorical_args[[x]]

      validate_args(
        args = input_args_value,
        arg_names = x,
        # validate_args() applies any(), so this also covers the case that
        # people enter this argument as column with repeated (or multiple) values
        is_valid = function(v){v %in% var_options},
        message =
          paste0(
            "For {arg}, please, type (between quotation marks) one of these options: ",
            toString(var_options), "."))
    }



    ### Names of the id columns coming from info #####

    # info identifies subgroups (e.g. an exposure-outcome pair) just like
    # sex or age_group do. add_info() prefixes the columns of a data frame
    # with "info_" and turns a vector into one column called "info",
    # so the names by which the user can refer to them differ
    info_id_names <-
      if (is.data.frame(input_args_value$info)) {
        names(input_args_value$info)
      } else if (!is.null(input_args_value$info)) {
        "info"
      }


    ### error_if_main_results_by_not_an_id #####

    # main_results_by names the dimensions whose impacts must never be added
    # together. Only the arguments that identify rows in the results and the
    # columns of info can be used, so typos and non-id arguments are caught
    # here instead of being silently ignored in get_output()
    if (!is.null(input_args_value$main_results_by)) {

      # exp_name is an id column in get_output() too, but it cannot be entered
      # here because it is created by multiexpose(), which builds its own
      # input_args without main_results_by.
      # year only exists in the life table approach, where the impacts are
      # otherwise summed across the years of the time horizon
      options_of_main_results_by <-
        c("geo_id_macro", "geo_id_micro",
          "exp_category", "sex", "age_group",
          if (is_lifetable) {"year"},
          info_id_names)

      main_results_by_without_option <-
        setdiff(input_args_value$main_results_by, options_of_main_results_by)

      if (length(main_results_by_without_option) > 0) {
        stop(
          paste0(
            "The following values of main_results_by are not id columns: ",
            toString(main_results_by_without_option), ".\n",
            "Please, type (between quotation marks) one of these options: ",
            toString(options_of_main_results_by), "."),
          call. = FALSE)
      }
    }

    ### error_if_multiple_approach_risk #####

    # get_impact() branches once for the whole input table
    # (unique(input_table$approach_risk) feeding an if statement),
    # so relative and absolute risk cannot be combined in one call.
    # Without this check the call fails deep inside get_impact() with
    # "the condition has length > 1", which does not tell users what to do
    if (length(unique(input_args_value$approach_risk)) > 1) {

      stop(
        paste0(
          "approach_risk must be the same for the whole assessment, ",
          "but these values were entered: ",
          toString(unique(input_args_value$approach_risk)), ".\n",
          "Please, call attribute_health() once for the relative risk ",
          "and once for the absolute risk."),
        call. = FALSE)
    }



    ### error_if_different_length #####

    # Obtain the length of all arguments
    length_args <- purrr::map_vec(input_args_value, length)
    # Remove erf_eq lengths because they are not vectors (not to be evaluated).
    # Remove main_results_by too: its length is the number of dimensions that
    # the results are to be reported by (e.g. c("pair", "geo_id_micro")) and
    # not a number of data rows. compile_input() discards it for the same
    # reason, so it must not be compared with the length of the data arguments
    length_args <-
      length_args[! names(length_args) %in%
                    c("erf_eq_central", "erf_eq_lower", "erf_eq_upper",
                      "main_results_by")]

    # If info is a data frame the length is actually the number of rows
    if(is.data.frame(input_args_value$info)){
      length_args["info"] <- nrow(input_args_value$info)
    }


    # Get length that all arguments should have (apart from 0 or 1)
    relevant_length_args <-
      length_args[names(length_args) %in%
                    c("geo_id_micro", "exp_central", "sex", "age_group")]
    # Get length that all arguments should have (apart from 0 or 1)
    # The length 0 is the one of the arguments that were not entered (NULL),
    # e.g. sex in an assessment that is not stratified by sex
    # If all relevant lengths are 0 or 1, then 1
    if(all(relevant_length_args %in% c(0, 1))){
      required_length <- 1
      # Otherwise
    } else {
      # Otherwise, the unique length that is not 0 or 1
      required_length <- unique(setdiff(relevant_length_args, c(0, 1)))
    }

    # Get the names
    # setdiff() cannot be used here because it drops the names of the vector
    # and they are important here
    names_required_length <-
      names(relevant_length_args[relevant_length_args %in% required_length])

    # Get the names of the outliers
    # i.e. args not complying with the required length

    names_not_complying_with_required_length <-
      names(length_args[!length_args %in% c(0, 1, required_length)])

    # The length must be 0 (NULL), 1 or the same as required_length
    # If there are multiple different required_length --> error.
    # It must be clarified
    if(length(required_length)> 1){
      stop(
        paste0(
          "Not clear what is the maximal length of your arguments: ",
          toString(required_length),
          ". Check: ",
          toString(names_required_length),
          "."))
    } else if (length(names_not_complying_with_required_length) > 0) {
      # If it clear the unique required_length but there are outliers
      # --> error

      stop(
        paste0(
          "All function arguments must have the same length (here ",
          required_length,
          ") or length 1. Check: ",
          toString(names_not_complying_with_required_length),
          "."))
    }

    ### error_if_ambiguous_allocation #####

    # Some arguments (e.g. bhd_central, rr_central) must have exactly one value
    # for each combination of the id arguments (e.g. geo_id_micro, sex, age_group
    # and the columns of info). Otherwise it is not clear which value has to be
    # allocated to which combination.
    # The callers check first whether the argument and at least one id argument
    # were entered. Otherwise there is nothing to check
    # (and rr_central needs to know it to apply an alternative check).

    error_if_ambiguous_allocation <- function(var_name, id_arg_names){

      # Add info columns as list element for the operation below
      input_args_value_flat <-
        c(input_args_value,
          as.list(input_args_value$info))

      # info_id_names (and not names(info)) because a vector-valued info also
      # identifies subgroups, in the column that add_info() calls "info".
      # Without it two exposure-outcome pairs entered through a vector info
      # would be reported as an ambiguous allocation
      arguments_for_combination <-
        intersect(
          names(input_args_value_flat),
          c(id_arg_names, info_id_names))

      # Find all ids which were used
      valid_ids <-
        purrr::map_lgl(
          input_args_value_flat[arguments_for_combination],
          ~ length(.x) == length(input_args_value_flat[[var_name]]))

      # Create data frame with used ids and var_name as cols
      df_id_structure <-
        as.data.frame(
          input_args_value_flat[c(var_name,
                                  arguments_for_combination[valid_ids])])

      if(nrow(df_id_structure) > 0){

        # Check if every id combination has only one assigned value
        id_ambiguity <- df_id_structure |>
          dplyr::group_by(dplyr::across(!dplyr::all_of(var_name))) |>
          dplyr::summarize(not_same = dplyr::n_distinct(.data[[var_name]]) != 1)

        if(any(id_ambiguity$not_same)){
          stop(
            paste0(
              "Allocation from ", var_name, " to ",
              toString(arguments_for_combination[valid_ids]), " is ambiguous.\n",
              "The following combinations have multiple ", var_name, " values: \n",
              toString(
                do.call(
                  paste,
                  c(id_ambiguity[id_ambiguity$not_same, 1:(ncol(id_ambiguity) - 1)],
                    sep = "_"))),
              "\n",
              "Within every combination, the ", var_name, " values need to be the same."),
            call. = FALSE)
        }
      }
    }


    bhd_id_arg_names <-
      # geo_id_macro is left out because it does not interact with bhd_central
      c("geo_id_micro", "sex", "age_group")

    rr_id_arg_names <-
      c("geo_id_macro", "geo_id_micro", "sex", "age_group")


    ### error_if_bhd_unique_longer_than_id_unique #####
    # info is in the condition because entering it is also a way of identifying
    # subgroups, but not in id_arg_names because there the COLUMNS of info count
    if(input_args$is_entered_by_user$bhd_central &&
       any(unlist(
         input_args$is_entered_by_user[c(bhd_id_arg_names, "info")]))){

      error_if_ambiguous_allocation(
        var_name = "bhd_central",
        id_arg_names = bhd_id_arg_names)
    }


    ### error_if_multiple_rr_in_one_exp_category #####
    if(input_args$is_entered_by_user$rr_central &&
       any(unlist(
         input_args$is_entered_by_user[c(rr_id_arg_names, "info")]))){

      error_if_ambiguous_allocation(
        var_name = "rr_central",
        id_arg_names = rr_id_arg_names)

      # If the allocation cannot be checked (no id argument entered by the user)
      # then rr_central can only have one single value
    } else if (input_args$is_entered_by_user$rr_central &&
               length(unique(input_args_value$rr_central)) > 1) {

      stop(
        "rr_central must be the same for all exposures.",
        call. = FALSE)
    }


    ### error_if_dw_and_no_duration #####
    # duration has no default on purpose: users have to decide consciously
    # whether they want prevalence-based YLD (duration = 1) or
    # incidence-based YLD (duration > 1).
    # A dedicated check (and not validate_args()) because
    # validate_args() skips the arguments that are NULL
    if(!is.null(input_args_value[["dw_central"]]) &&
       is.null(input_args_value[["duration_central"]])){

      stop(
        paste0(
          "You entered dw_central but no duration_central. ",
          "Please, choose the YLD approach: ",
          "enter duration_central = 1 for prevalence-based YLD ",
          "(with prevalence cases in bhd_central) ",
          "or the duration of the disease in years for incidence-based YLD ",
          "(with incidence cases in bhd_central)."),
        call. = FALSE)
    }


    if(is_lifetable){

      ### error_if_no_health_outcome #####

      # health_outcome has no meaningful default: without it
      # get_impact_with_lifetable() cannot know whether years of life lost or
      # premature deaths are to be calculated.
      # A dedicated check (and not validate_args()) because
      # validate_args() skips the arguments that are NULL
      if(is.null(input_args_value$health_outcome)){

        stop(
          paste0(
            "Please, enter a value for health_outcome. ",
            "Type (between quotation marks) one of these options: ",
            toString(options_of_health_outcome), "."),
          call. = FALSE)
      }

      ### error_if_health_outcome_not_an_option #####

      validate_args(
        args = input_args_value,
        arg_names = "health_outcome",
        # validate_args() applies any(), so this also covers the case that
        # people enter this argument as column with repeated (or multiple) values
        is_valid = function(v){v %in% options_of_health_outcome},
        message =
          paste0(
            "For {arg}, please, type (between quotation marks) one of these options: ",
            toString(options_of_health_outcome), "."))

      ### error_if_time_horizon_lower_than_1 #####

      # A time horizon of 1 means that only the year of analysis is covered.
      # Lower values have no meaning and integers are needed because the
      # time horizon defines the number of years to be projected
      validate_args(
        args = input_args_value,
        arg_names = "time_horizon",
        is_valid = function(x){x >= 1 & x == floor(x)},
        message = "{arg} must be an integer value equal to or higher than 1.")

      ### warning_if_newborns_and_single_year_exposure #####

      # With a single year exposure only the year of analysis is exposed.
      # The newborns of the following years were therefore never exposed and
      # no impact can be attributed to them. approach_newborns is thus ignored
      # (see get_impact_with_lifetable())
      if(any(input_args_value$approach_newborns %in% "with_newborns") &&
         any(input_args_value$approach_exposure %in% "single_year")){

        warning(
          paste0(
            "approach_newborns = \"with_newborns\" has no effect ",
            "if approach_exposure = \"single_year\", because the newborns of ",
            "the years after the year of analysis were never exposed. ",
            "Use approach_exposure = \"constant\" to consider newborns."),
          call. = FALSE)
      }

      ### error_if_not_positive #####

      # population must be > 0: the hazard rate of an age group is its baseline
      # health data divided by its population, so a population of 0 is not
      # defined. prepare_lifetable() rejects it in the same way
      validate_args(
        args = input_args_value,
        arg_names = lifetable_args_with_values_above_0,
        is_valid = function(x){x > 0},
        message = "The values in the following arguments must be higher than 0: {arg}.",
        report = "all")

      ### error_if_negative #####

      # The baseline health data and fraction_lived may be 0 but not negative.
      # population is not among them: it is required to be higher than 0 above
      validate_args(
        args = input_args_value,
        arg_names = lifetable_args_with_values_0_or_above,
        is_valid = function(x){is.na(x) | x >= 0},
        message = "The values in the following arguments must be 0 or higher: {arg}.",
        report = "all")


      ### error_if_not_consecutive_sequence #####
      # The cohorts get one year older from one row to the next of each
      # life table, so the age groups of each life table must be a consecutive
      # sequence of single years. Checking the age groups of all life tables
      # together does not detect an age missing in only one of them
      # (e.g. age 50 only for males, because females have it)
      age_table <-
        tibble::tibble(
          geo_id_micro = input_args_value$geo_id_micro,
          sex = input_args_value$sex,
          age_group = input_args_value$age_group) |>
        add_info(info = input_args_value$info)

      # As in get_impact_with_lifetable(), info only identifies life tables
      # if it has different values within the same age, e.g. exposure-outcome
      # pairs, but not age bands
      info_id_cols <-
        grep("^info", names(age_table), value = TRUE) |>
        purrr::keep(
          ~ age_table |>
            dplyr::summarise(
              .by = dplyr::any_of(c("geo_id_micro", "sex", "age_group")),
              n_info_values = dplyr::n_distinct(dplyr::pick(dplyr::all_of(.x)))) |>
            dplyr::pull(n_info_values) |>
            max() > 1)

      lifetables_not_consecutive <- age_table |>
        dplyr::summarise(
          .by = dplyr::any_of(c("geo_id_micro", "sex", info_id_cols)),
          is_not_consecutive = {
            # Only the distinct values, because the age groups are repeated
            # for each exposure category
            ages <- sort(unique(age_group))
            # Check that values are integers
            any(ages != floor(ages)) ||
              # Check that the difference between consecutive elements is exactly 1.
              # Attention: all(diff(x)) (without == 1) only checks that consecutive
              # values are different, which does not detect e.g. 5-year age groups
              !all(diff(ages) == 1)
          }) |>
        dplyr::filter(is_not_consecutive) |>
        dplyr::select(-is_not_consecutive)

      if (nrow(lifetables_not_consecutive) > 0) {

        stop(
          paste0(
            "age_group must be a consecutive sequence of integer values ",
            "where the difference between elements is 1. ",
            "This is not the case in: ",
            paste(
              purrr::pmap_chr(
                lifetables_not_consecutive,
                function(...) {
                  values <- list(...)
                  paste0(names(values), " = ", values, collapse = ", ")
                }),
              collapse = "; "),
            "."),
          call. = FALSE)
      }

      ### warning if bhd = 0 #####
      # arg_names_passed (and not arg_names_available) because only the bhd_
      # arguments that the users entered themselves are of interest here
      validate_args(
        args = input_args_value,
        arg_names =
          intersect(arg_names_passed,
                          c("bhd_central", "bhd_lower", "bhd_upper")),
        is_valid = function(x){is.na(x) | x != 0},
        message =
          "Zeros in bhd_ arguments are theoretically possible,
          but they lack conceptual logic,
          because survival probability become 100% in the age group with zero deaths",
        type = "warning")

    }

    ### error_if_erf_eq_not_function_or_string #####
    # If it is a function (single function or multiple functions in a list)
    # and it is not a character
    validate_args(
      args = input_args_value,
      arg_names = paste0("erf_eq", ci_suffix),
      is_valid = function(x){is.function(x) || is.character(x)},
      message = "{arg} must be a function or a character string.")



    ### error_if_lower_than_0 #####

    # Find the arguments with values <0
    validate_args(
      args = input_args_value,
      arg_names = numeric_args,
      is_valid = function(x){is.na(x) | x >= 0},
      message = "The values in the following arguments must not be lower than 0: {arg}.",
      report = "all")



    ### error_if_higher_than_1 #####

    validate_args(
      args = input_args_value,
      arg_names = c("prop_pop_exp", "fraction_lived", paste0("dw", ci_suffix)),
      is_valid = function(x){is.na(x) | x <= 1},
      message = "The values in the following arguments must not be higher than 1: {arg}.",
      report = "all")


    ### error_if_sum_higher_than_1 #####

    # If not all values of prop_pop_exp are 1, then check below
    # Otherwise this step is not excecuted and speed increases
    if(! all(input_args_value[["prop_pop_exp"]] == 1)){

      error_if_sum_higher_than_1 <- function(var_name){

        var_value <- input_args_value [[var_name]]

        var_table <-
          tibble::tibble(
            geo_id_micro = input_args_value$geo_id_micro,
            age_group = input_args_value$age_group,
            sex = input_args_value$sex,
            var = var_value) |>
          # The columns of info can identify subgroups, e.g. exposure-outcome
          # pairs, whose exposure distributions each sum up to 1. Without them
          # the fractions of two subgroups would be added together and wrongly
          # reported as higher than 1.
          # exp_name and the _ci columns were listed here before, but they are
          # not arguments: they are created later in compile_input(), so they
          # were always NULL and silently dropped by tibble()
          add_info(info = input_args_value$info)

        if(is.null(input_args_value [["pop_exp"]]) &&
           var_table |>
           dplyr::summarize(
             .by = c(-var),
             sum = sum(var, na.rm = TRUE) > 1) |>
           dplyr::pull(sum) |>
           any()){

          # Create error message
          stop(paste0(
            "The sum of values in ",
            var_name,
            " cannot be higher than 1 for each geo unit."),
            call. = FALSE)

        }
      }

      # Call function checking if sum(prop_pop_exp) > 1
      error_if_sum_higher_than_1(var_name = "prop_pop_exp")
    }




    ### error_if_not_increasing_lower_central_upper #####

    # Identify the argument names with all CI suffixes (_central, _lower_, _upper)
    arg_names_with_ci <- arg_names_available|>
      grep("_central|_lower|_upper", x= _, value = TRUE) |>
      # Remove erf_eq because it is not numeric
      setdiff(c("erf_eq_central", "erf_eq_lower", "erf_eq_upper"))

    arg_names_with_ci_prefix <- arg_names_with_ci|>
      gsub("_central|_lower|_upper", "", x = _)

    arg_names_with_all_ci_prefix <- arg_names_with_ci_prefix |>
      table() |>
      purrr::keep(~ . == 3) |>
      names()



    # Check if error if not lower>central>upper.
    # One call per prefix (rr, exp, bhd...) because the message names
    # the three arguments of that prefix
    for (x in arg_names_with_all_ci_prefix) {

      validate_args(
        args = input_args_value,
        arg_names = paste0(x, "_central"),
        is_valid = function(v){
          all(v >= input_args_value[[paste0(x, "_lower")]], na.rm = TRUE) &&
            all(v <= input_args_value[[paste0(x, "_upper")]], na.rm = TRUE)},
        message =
          paste0("{arg} must not be lower than ", x, "_lower",
                       " and not higher than ", x, "_upper."))
    }



    ### error_if_only_lower_or_upper #####
    arg_names_with_two_ci_prefix <- arg_names_with_ci_prefix |>
      table() |>
      purrr::keep(~ . == 2) |>
      names()

    # Check if lower but not upper (or vice versa).
    # arg_names_available (and not arg_names_passed) because here any
    # non-NULL value counts as entered
    for (x in arg_names_with_two_ci_prefix) {

      validate_arg_pair(
        present_arg_names = arg_names_available,
        arg_names = paste0(x, c("_lower", "_upper")),
        relation = "both_or_none",
        message = "Either both, {arg_1} and {arg_2}, or none of them must entered, but not only one.")
    }


    error_if_var_and_risk <- function(var_name, risk){

      # Identify the alternative options
      all_approach_risks <- c("relative_risk", "absolute_risk")
      all_var_names <- c("prop_pop_exp", "pop_exp")
      another_approach_risk <- setdiff(all_approach_risks, risk)
      another_var_name <- setdiff(all_var_names, var_name)

      if(var_name %in% arg_names_passed &&
         # Use all() for the case of approach_risk entered as vector
         all(approach_risk == risk)){
        stop(paste0("The argument ",
        var_name,
        " is aimed for ",
        # Remove the underscore
        gsub("_", " ", another_approach_risk),
        ". Use ",
        another_var_name,
        " instead."),
          call. = FALSE
        )
      }
    }

    # Call function
    error_if_var_and_risk(var_name = "pop_exp", risk = "relative_risk")
    error_if_var_and_risk(var_name = "prop_pop_exp", risk = "absolute_risk")

    ## NOTE 2024-08-08: the two error message tests for log-log and log-lin have been commented out, as with the new ERFs it's no problem to calculate RR's for exp=0 or when exp <= cutoff; once we've settled on these new ERFs remove these error messages
    ### error_if_any_cutoff_value_is_greater_or_equal_than_any_exp_value ####
    ### only for cases where the erf shape is log_log or lin_log
    # error_if_any_cutoff_value_is_greater_or_equal_than_any_exp_value <- function(
    # cutoff_vector,
    # exp_vector
    # ){
    #
    #   if (
    #     ( any( outer( cutoff_vector, exp_vector, `>=` ) ) ) &
    #     ( input_args$value$erf_shape == "log_log" | input_args$value$erf_shape == "linear_log" )
    #     ) {
    #     stop(
    #       "if the exposure-response function shape is log-log or linear-log then the values of cutoff_central, cutoff_lower and cutoff_upper must be lower than the values of exposure_central, exposure_lower and exposure_upper. please adjust.",
    #     call. = FALSE
    #     )
    #   }
    # }
    #
    # # Call function
    # ## only in rr cases with erf_shape specified (ar cases don't have a cutoff)
    # if ( input_args$value$approach_risk == "relative_risk" &
    #      !is.null(input_args$value$erf_shape) &
    #      !is.null(input_args$value$cutoff_central)
    #      ) {
    #   error_if_any_cutoff_value_is_greater_or_equal_than_any_exp_value(
    #     cutoff_vector = c(
    #         input_args$value$cutoff_lower,
    #         input_args$value$cutoff_central,
    #         input_args$value$cutoff_upper
    #       ),
    #     exp_vector = c(
    #       input_args$value$exp_lower,
    #       input_args$value$exp_central,
    #       input_args$value$exp_upper
    #     )
    #   )
    # }


    ### error_if_var_1_and_var_2 #####

    # The erf can be defined either by rr_ (and shape and increment) or by erf_eq_
    for (a in c("rr_central", "erf_shape", "rr_increment")){

      validate_arg_pair(
        present_arg_names = arg_names_passed,
        arg_names = c(a, "erf_eq_central"),
        relation = "not_both",
        message = "The argument {arg_1} cannot be used together with the argument {arg_2} (either one or the other but not both).")
    }


    ### error_if_no_erf #####

    # The exposure-response function must be defined in one of the two ways.
    # Otherwise the error comes later from get_risk() and is not understandable
    if(!any(c("rr_central", "erf_eq_central") %in% arg_names_passed)){

      stop(
        paste0(
          "Please define the exposure-response function ",
          "either with rr_central (together with erf_shape and rr_increment) ",
          "or with erf_eq_central."),
        call. = FALSE)
    }


    ### error_if_rr_increment_is_0 #####

    # The relative risk is re-scaled dividing the exposure by the increment,
    # so an increment of 0 does not deliver any meaningful result
    validate_args(
      args = input_args_value,
      arg_names = "rr_increment",
      is_valid = function(x){x > 0},
      message = "{arg} must be higher than 0.")


    ### error_if_rr_without_shape_or_increment #####

    # If the erf is defined by rr_, then the shape and the increment are needed
    # to re-scale the relative risk to the exposure.
    # Otherwise the error comes later from get_risk() and is not understandable
    for (a in c("erf_shape", "rr_increment")){

      validate_arg_pair(
        present_arg_names = arg_names_passed,
        arg_names = c("rr_central", a),
        relation = "requires",
        message = "If you pass a value for {arg_1}, you must also pass a value for {arg_2}.")
    }



    ## Warnings ########################

    ### warning_if_ar_and_cutoff #####
    warning_if_ar_and_cutoff <- function(var_names){

      # Store var_value
      available_var_values <- input_args_value[var_names] |>
        purrr::discard(is.null)
      available_var_names <- names(available_var_values)


      if(any(approach_risk == "absolute_risk") &
         length(available_var_names) > 0 &
         any(!unlist(available_var_values) == 0)){ # Only if available
        # Create warning message
        warning(
          paste0(
            "You entered a value for: ", paste(available_var_names, collapse = ", "), " alongside absolute risk.\n",
            "Be aware that healthiar shifts the exposure in 'erf_eq' as c = (exp - cutoff).\n"),
          call. = FALSE)
      }
    }

    # Call function only if absolute risk

    warning_if_ar_and_cutoff(var_names = c(paste0("cutoff", ci_suffix), "threshold"))


    ### warning_if_threshold_higher_than_cutoff #####
    # The cut-off is only effective if it is higher than the effect threshold.
    # Otherwise it has no impact on the results
    # (exposures below the effect threshold get the risk at the reference level)
    if(!is.null(input_args_value[["threshold"]]) &&
       !is.null(input_args_value[["cutoff_central"]]) &&
       # A cutoff of 0 means that there is no cutoff, so it takes the threshold
       # value in compile_input() and there is nothing to warn about
       !all(input_args_value[["cutoff_central"]] == 0) &&
       all(input_args_value$threshold > input_args_value$cutoff_central)){

      warning(
        "The threshold is higher than the cut-off. Therefore, the cut-off has no effect on the results.",
        call. = FALSE)
    }



    ### warning_if_rr_and_no_var_with_default #####
    warning_if_rr_and_no_var_with_default <- function(var_name, default){

    # For absolute risk no cutoff is used (not relevant)
    if(! var_name %in% arg_names_passed &&
       # Use all() for the case of approach_risk entered as vector
       all(approach_risk == "relative_risk")){

      warning(
        paste0("You entered no value for ",
        var_name,
        ". Therefore, ",
        default,
        " has been assumed as default. Be aware that this can determine your results."),
        call. = FALSE)

      }
    }

    # If threshold is entered, then cutoff takes the same value (see compile_input())
    # and therefore 0 is not assumed as default
    if(is.null(input_args_value[["threshold"]])){
      warning_if_rr_and_no_var_with_default(var_name = "cutoff_central", default = 0)
    }


  }
