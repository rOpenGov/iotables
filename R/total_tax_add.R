#' Add a total tax row (D.2–D.3 and D.29–D.39)
#'
#' @description
#' Create and append a **total tax** row by summing selected tax rows in the
#' primary inputs block (Quadrant III) of a SIOT or use table.
#'
#' @details
#' In Eurostat/ESA terminology, tax rows commonly include:
#' - **Taxes less subsidies on products** (codes D.2–D.3), and
#' - **Other net taxes on production** (codes D.29–D.39).
#'
#' These appear in the value-added (primary inputs) section of the use/SIOT
#' layout. The function sums the specified rows **column-wise** over all
#' numeric columns and appends the result as `total_tax_name`. If a household
#' final consumption column is present (e.g. `final_consumption_households`
#' or `p3_s14`), any missing value in the new total row is replaced by zero.
#'
#' @param data_table A symmetric input–output table (SIOT) or use table
#'   whose primary inputs include tax rows (see Details). Typically obtained
#'   via [iotable_get()].
#' @param tax_names Character vector of row labels to sum. Defaults to
#'   `c("d21x31","d29x39")`, shorthand for D.2–D.3 and D.29–D.39. Matching
#'   against the key column is case-insensitive.
#' @param total_tax_name Character scalar for the new row label. Default
#'   `"TOTAL_TAX"`. The appended row preserves the supplied casing while
#'   internal matching is case-insensitive.
#'
#' @return
#' A data frame like `data_table`, with one additional row named
#' `total_tax_name` that equals the element-wise sum of the rows in
#' `tax_names` over numeric columns.
#'
#' @section Terminology:
#' Eurostat uses the lines “Taxes less subsidies on products” and “Other net
#' taxes on production” in published tables; these correspond, respectively,
#' to D.2–D.3 and D.29–D.39.
#'
#' @references
#' Eurostat (2008). *Eurostat Manual of Supply, Use and Input–Output Tables*,
#' ch. 13.
#' United Nations (2018). *Handbook on Supply and Use Tables and Input–Output
#' Tables with Extensions and Applications (Rev. 1, “white cover”)*, ch. 10.
#'
#' @examples
#' de_io <- iotable_get()
#' total_tax_add(
#'   data_table = de_io,
#'   tax_names = c("net_tax_products", "net_tax_production"),
#'   total_tax_name = "total_tax"
#' )
#'
#' @family iotables processing functions
#' @importFrom dplyr full_join summarise mutate across
#' @importFrom tidyselect where
#' @export

total_tax_add <- function(data_table,
                          tax_names = c("d21x31", "d29x39"),
                          total_tax_name = "TOTAL_TAX") {
  . <- NULL

  if (is.null(tax_names)) {
    stop("Tax names must be set.")
  }

  key_column <- tolower(as.character(unlist(data_table[, 1])))
  tax_names_lower <- tolower(as.character(tax_names))

  if (!all(tax_names_lower %in% key_column)) {
    stop(
      "The tax names ",
      paste(tax_names, collapse = ", "),
      " (not case sensitive) were not found in the data table."
    )
  }

  tax <- data_table[which(key_column %in% tax_names_lower), ]

  tax <- summarise(tax, across(where(is.numeric), sum)) %>%
    cbind(data_table[1, 1], .) %>%
    dplyr::mutate(across(where(is.factor), as.character))

  tax[1, 1] <- total_tax_name

  names(tax)[1] <- names(data_table)[1]

  siot_ext <- full_join(
    mutate(data_table, across(where(is.factor), as.character)), tax,
    by = names(tax)
  )

  if (any(c("final_consumption_households", "p3_s14") %in% tolower(names(siot_ext)))) {
    household_col <- which(tolower(names(siot_ext)) %in% c("final_consumption_households", "p3_s14"))
    new_row <- which(tolower(as.character(unlist(siot_ext[, 1]))) %in% tolower(as.character(total_tax_name)))

    for (col_idx in household_col) {
      vals <- siot_ext[[col_idx]][new_row]
      siot_ext[[col_idx]][new_row] <- ifelse(is.na(vals), 0, vals)
    }
  } # end of households case

  siot_ext
}
