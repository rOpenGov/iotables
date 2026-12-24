#' Create indirect effects
#'
#' Compute an indirect-effects vector from an input requirement indicator and
#' a Leontief inverse.
#'
#' @details
#' With \eqn{w} the input indicator (input per unit of output) and
#' \eqn{(I - A)^{-1}} the Leontief inverse, the total (direct and indirect)
#' requirement per unit of final demand is \eqn{w(I - A)^{-1}}. The indirect
#' effect is the part of it that arises in the supplying industries,
#' \eqn{w(I - A)^{-1} - w}. The Type I multiplier returned by
#' [input_multipliers_create()] is \eqn{(w + \textrm{indirect}) / w}.
#'
#' @param input_requirements A data frame or matrix produced by
#'   [input_indicator_create()], with a key column first and numeric columns
#'   thereafter.
#' @param inverse A Leontief inverse created by
#'   [leontief_inverse_create()], with a key column first and numeric columns
#'   thereafter.
#' @param digits Integer number of decimal places for rounding. Defaults to
#'   `NULL` (no rounding).
#'
#' @return A `data.frame` containing the indirect effects and the first
#'   (key) column to allow sorting or joins with other tables.
#'
#' @examples
#' data(netherlands_2000)
#'
#' input_coeff_nl <- input_coefficient_matrix_create(
#'   data_table = netherlands_2000,
#'   households = FALSE
#' )
#'
#' compensation_indicator <- input_indicator_create(
#'   netherlands_2000, "compensation_employees"
#' )
#'
#' I_nl <- leontief_inverse_create(input_coeff_nl)
#'
#' indirect_effects_create(
#'   input_requirements = compensation_indicator,
#'   inverse = I_nl
#' )
#'
#' @export


indirect_effects_create <- function(input_requirements,
                                    inverse,
                                    digits = NULL) {
  key_name <- names(input_requirements)[1]

  # Label the rows "<indicator>_indirect_effect"
  new_key_column <- gsub(
    pattern = "_indicator$",
    replacement = "",
    as.character(input_requirements[[1]])
  )
  new_key_column <- data.frame(
    key = paste0(new_key_column, "_indirect_effect"),
    stringsAsFactors = FALSE
  )
  names(new_key_column)[1] <- key_name

  # Conform the columns of the requirements to the Leontief inverse
  req_cols <- names(input_requirements)[-1]
  inv_cols <- names(inverse)[-1]

  if (!setequal(req_cols, inv_cols)) {
    stop(
      "Column mismatch between input requirements and inverse.\n",
      "Missing in inverse: ", paste(setdiff(req_cols, inv_cols), collapse = ", "),
      "\nMissing in input requirements: ", paste(setdiff(inv_cols, req_cols), collapse = ", ")
    )
  }

  input_requirements_matrix <- as.matrix(
    input_requirements[, inv_cols, drop = FALSE]
  )
  inverse_matrix <- as.matrix(inverse[, inv_cols, drop = FALSE])

  # Total (direct + indirect) requirements per unit of final demand,
  # minus the direct requirement of the industry itself.
  total_effects <- input_requirements_matrix %*% inverse_matrix
  indirect_effects <- total_effects - input_requirements_matrix

  if (!is.null(digits) && digits >= 0) {
    indirect_effects <- round(indirect_effects, digits)
  }

  out <- data.frame(indirect_effects, check.names = FALSE)
  row.names(out) <- NULL
  cbind(new_key_column, out)
}
