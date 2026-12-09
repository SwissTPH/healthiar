#' Find joining columns

# DESCRIPTION ##################################################################
#' @description
#' This function finds columns in two data frames that have same name and identical values (excluding exceptions).- The resulting joining columns are used to dplyr::x_join data frames and add the vector to by=.

# ARGUMENTS ####################################################################
#' @param df_1 First \code{Data frame}
#' @param df_2 Second \code{Data frame}
#' @param except \code{Vector} of strings showing columns that have to be excluded although they fulfill the inclusion criteria (same name and value)

# VALUE ########################################################################
#' @returns
#' This function returns a \code{vector} of strings

#' @author Alberto Castro & Axel Luyten

#' @keywords internal


find_joining_columns <-
  function(df_1,
           df_2,
           except = NULL){

    joining_columns <-
      # First identify the columns that are common for df_1 and df_2
      dplyr::intersect(names(df_1),
                       names(df_2))|>
      # Second, the identical columns of the common ones
      # They are the columns to be used when joining data frames
      purrr::keep(~ identical(df_1[[.x]],
                                    df_2[[.x]]))|>
      # Finally exclude
      dplyr::setdiff(except)

    # A collapsed column is NA and has its values in <name>_collapsed
    # (see collapse_df_by_group()). Both columns describe the same variable,
    # so the column is only identical if <name>_collapsed is identical too.
    # Otherwise the NA of both data frames would be used to join,
    # e.g. exp would not get the suffixes _scen_1 and _scen_2 in compare()
    joining_columns <- joining_columns |>
      purrr::discard(
        ~ paste0(.x, "_collapsed") %in% union(names(df_1), names(df_2)) &&
          !paste0(.x, "_collapsed") %in% joining_columns)

    return(joining_columns)

  }
