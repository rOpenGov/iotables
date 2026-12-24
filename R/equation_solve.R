#' Solve a basic matrix equation
#'
#' Match a left-hand side (LHS) vector to a Leontief inverse by column names
#' and compute the matrix product \eqn{\text{LHS} \times \text{Im}}.
#'
#' @details
#' This helper is used by higher-level wrappers such as
#' [multiplier_create()]. It assumes both inputs have a first key column,
#' followed by numeric columns whose names define the alignment. The function
#' multiplies the numeric row of `LHS` by the numeric block of `Im` after a
#' basic conformity check.
#'
#' @param LHS A one-row data frame (or matrix) with a key column first and
#'   numeric columns named to match the Leontief inverse.
#' @param Im A Leontief inverse with a key column first and a square numeric
#'   block whose column names match the `LHS` numeric names.
#'
#' @return A numeric 1×N matrix containing the solution
#'   \eqn{\text{LHS} \times \text{Im}}.
#'
#' @importFrom dplyr select mutate across full_join any_of
#'
#' @examples
#' Im <- data.frame(
#'   a = c("row1", "row2"),
#'   b = c(1, 1),
#'   c = c(2, 0)
#' )
#' LHS <- data.frame(
#'   a = "lhs",
#'   b = 1,
#'   c = 0.5
#' )
#' equation_solve(Im = Im, LHS = LHS)
#'
#' @export

equation_solve <- function(LHS = NULL, Im = NULL) {
  if (is.null(LHS) | is.null(Im)) {
    stop(
      "Error: matrix equation inputs are not given."
    )
  }

  LHS <- LHS %>%
    mutate(across(where(is.factor), as.character))

  Im <- Im %>%
    mutate(across(where(is.factor), as.character))

  if (ncol(Im) < ncol(LHS)) {
    not_found <- names(LHS)[which(!names(LHS) %in% names(Im))]

    if (all(not_found %in% c(
      "CPA_T", "CPA_U", "CPA_L68A",
      "TOTAL", "CPA_TOTAL"
    ))) {
      warning(
        paste(not_found, collapse = ","),
        " from the input vector is removed. These are likely zero values,
               and cannot be found in the Leontief-inverse."
      )
      LHS <- dplyr::select(LHS, -dplyr::any_of(not_found))
    } else if (any(not_found %in% c("households", "P3_S14"))) {
      stop("The input vector has households but the Leontief-inverse has not.")
    } else {
      stop("Non conforming input vector and Leontief-inverse.")
    }
  }

  ### Conform the LHS to the Leontief inverse by column names ----------------
  # The numeric columns of LHS must be multiplied with the rows of Im that
  # belong to the same product or industry, so both are put in the column
  # order of Im. The rows of Im are put in the same order as its columns when
  # its key column carries the column names.

  lhs_cols <- names(LHS)[-1]
  im_cols <- names(Im)[-1]

  if (!setequal(lhs_cols, im_cols)) {
    message("The technology columns are not matching.")
    stop("Error: no result is returned.")
  }

  im_keys <- as.character(unlist(Im[, 1]))
  if (all(im_cols %in% im_keys)) {
    Im <- Im[match(im_cols, im_keys), , drop = FALSE]
  }

  lhs <- as.matrix(LHS[, im_cols, drop = FALSE]) # numeric LHS in conforming order
  im <- as.matrix(Im[, im_cols, drop = FALSE]) # numeric Leontief inverse in conforming order

  ### Try to solve the matrix equation  ---------------------

  solution <- tryCatch(
    lhs %*% im,
    error = function(e) {
      message("Violation of the matrix operation.")
      return(NULL)
    }
  )

  solution
} # end of function
