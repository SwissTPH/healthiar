#' Collapse rows by grouping columns

# DESCRIPTION ##################################################################
#' @description
#' This function aggregates a data frame into one row per group, collapsing the columns that have different values within a group and (optionally) summing the columns specified in \code{sum_col_names}.
#' A collapsed column gets \code{NA} and its values are pasted as text in a new column \code{<column name>_collapsed}, e.g. \code{exp = NA} and \code{exp_collapsed = "8, 9, 10"}.

# ARGUMENTS ####################################################################
#' @param df \code{Data frame or tibble} containing the data
#' @param group_col_names \code{String vector} containing the column names in \code{df} that serve as grouping columns.
#' @param sum_col_names \code{String vector} containing the column names in \code{df} that have to be summed within each group (e.g. impacts). Optional.
#' @param multi_value_col_names \code{String vector} containing the columns names in \code{df} that do not have a unique value (but different values).
# VALUE ########################################################################
#' @returns
#' This function returns a \code{data frame} or \code{tibble} with one row per group,
#' keeping the columns and the column order of \code{df}.
#' Each new \code{_collapsed} column is placed right after its column.

#' @author Alberto Castro & Axel Luyten

#' @keywords internal




collapse_df_by_group <- function(df,
                                 group_col_names,
                                 sum_col_names = NULL,
                                 multi_value_col_names = NULL){

  col_names <- names(df)

  # Columns with different values in df.
  # Only they can have multiple values within a group
  if(is.null(multi_value_col_names)){
    multi_value_col_names <-
      find_multi_value_col_names(df = df, group_col_names = NULL)
  }

  # Identify the columns with multiple values within a group
  cols_with_multiple_values_in_group <- df |>
    dplyr::select(dplyr::all_of(c(group_col_names, multi_value_col_names))) |>
    find_multi_value_col_names(df = _, group_col_names = group_col_names) |>
    setdiff(sum_col_names)

  # Identify the columns to be collapsed.
  # A column that was already collapsed in a previous step
  # (e.g. the exposure categories before get_output()) has NA
  # and its values in the column <name>_collapsed.
  # If the values of <name>_collapsed differ within a group,
  # the column <name> is collapsed again (i.e. without "_collapsed")
  cols_to_collapse <-
    unique(sub("_collapsed$", "", cols_with_multiple_values_in_group))

  # recycle0 = TRUE to get no name (and not "_collapsed")
  # if there are no columns to collapse
  cols_collapsed <- paste0(cols_to_collapse, "_collapsed", recycle0 = TRUE)

  # Id of the group of each row
  group_id <- df |>
    dplyr::mutate(
      .by = dplyr::all_of(group_col_names),
      group_id = dplyr::cur_group_id()) |>
    dplyr::pull(group_id)

  # Collapse the columns one by one.
  # The column gets NA and its values are pasted in <name>_collapsed
  # instead of in the column itself. In this way the column keeps its type
  # (e.g. numeric) whether it is collapsed or not, and the results
  # of different assessments can be combined (e.g. with dplyr::bind_rows()).
  # In the groups without different values, the column keeps its value
  # and <name>_collapsed is NA, i.e. the information is always
  # in one of the two columns
  for (col in cols_to_collapse) {

    col_collapsed <- paste0(col, "_collapsed")

    # NA if the column was not collapsed in a previous step
    values_collapsed_before <-
      if (col_collapsed %in% names(df)) df[[col_collapsed]] else NA_character_

    col_values <-
      tibble::tibble(
        group_id = group_id,
        value = df[[col]],
        value_collapsed = values_collapsed_before) |>
      dplyr::mutate(
        .by = group_id,
        is_collapsed =
          dplyr::n_distinct(value) > 1 |
          dplyr::n_distinct(value_collapsed) > 1,
        # Paste the values (as before) or, for rows collapsed in a previous step,
        # the values already pasted. First value_collapsed and then value,
        # because value_collapsed needs the values before they become NA
        value_collapsed =
          if (is_collapsed[1]) {
            toString(dplyr::coalesce(value_collapsed, as.character(value)))
          } else {
            value_collapsed
          },
        # [NA_integer_] gives NA of the same type as the column
        value =
          if (is_collapsed[1]) value[NA_integer_] else value)

    df[[col]] <- col_values$value
    df[[col_collapsed]] <- col_values$value_collapsed
  }

  # Columns with the same value in the whole df do not have to be aggregated
  # group by group (much faster).
  # They are added again after the aggregation taking only the first row,
  # which bind_cols() recycles to all groups
  # (the value is the same in all rows, so the first row is representative)
  cols_constant <-
    setdiff(col_names,
            c(group_col_names, multi_value_col_names, sum_col_names,
              cols_to_collapse, cols_collapsed))

  # The remaining columns (including the collapsed ones)
  # have a unique value per group, so the first value can be taken
  cols_to_keep <-
    setdiff(names(df),
            c(group_col_names, cols_constant, sum_col_names))

  # Sum and keep columns in one single step
  # resulting in one row per group
  output <- df |>
    dplyr::summarise(
      .by = dplyr::all_of(group_col_names),
      dplyr::across(
        .cols = dplyr::all_of(sum_col_names),
        # NA (e.g. from NA in _lower or _upper) makes the sum NA.
        # NaN (e.g. from an erf_eq evaluated at its own threshold)
        # is ignored,
        .fns = ~ sum(.x[!is.nan(.x)])),
      dplyr::across(
        # [1] instead of dplyr::first() to also work with list columns
        .cols = dplyr::all_of(cols_to_keep),
        .fns = ~ .x[1])) |>
    # Add the columns that have constant values
    # using the first row [1, ]  because df has different number of rows
    # and because the values are constant, it does not matter
    dplyr::bind_cols(df[1, cols_constant]) |>
    # Restore the original order of the columns
    # with each _collapsed column right after its column (easier to find),
    # e.g. exp, exp_collapsed, cutoff, ...
    # unique() because a _collapsed column from a previous step is already
    # in col_names
    dplyr::select(dplyr::all_of(
      purrr::map(col_names,
                 ~ intersect(c(.x, paste0(.x, "_collapsed")),
                             c(col_names, cols_collapsed))) |>
        unlist() |>
        unique()))

  return(output)

}
