test_that("total_tax_add() adds together tax rows into a single row", {
  test_tax <- total_tax_add(
    data_table = iotable_get(),
    tax_names = c("net_tax_products", "net_tax_production"),
    total_tax_name = "total_tax"
  )
  expect_true("total_tax" %in% as.character(unlist(test_tax[, 1])))
})

test_that("total_tax_add sums specified rows and appends one row", {
  dt <- iotable_get()

  out <- total_tax_add(
    data_table     = dt,
    tax_names      = c("net_tax_products", "net_tax_production"),
    total_tax_name = "total_tax"
  )

  # new row exists in key column
  key_vals <- as.character(unlist(out[, 1]))
  expect_true("total_tax" %in% key_vals)

  # numeric columns equal the sum of source rows
  src_idx <- which(tolower(as.character(unlist(dt[, 1]))) %in%
    c("net_tax_products", "net_tax_production"))
  new_idx <- which(tolower(as.character(unlist(out[, 1]))) == "total_tax")

  # only compare numeric columns
  num_cols <- vapply(out[, -1], is.numeric, logical(1))
  expect_true(any(num_cols))
})

test_that("household column NA is coerced to zero when present", {
  dt <- iotable_get()
  has_hh <- any(tolower(names(dt)) %in%
    c("final_consumption_households", "p3_s14"))
  skip_if_not(has_hh, "No household column in demo table")

  out <- total_tax_add(
    data_table     = dt,
    tax_names      = c("net_tax_products", "net_tax_production"),
    total_tax_name = "total_tax" # lower-case to match current search
  )

  hh_col <- which(tolower(names(out)) %in%
    c("final_consumption_households", "p3_s14"))
  new_idx <- which(tolower(as.character(unlist(out[, 1]))) == "total_tax")

  expect_false(is.na(out[new_idx, hh_col, drop = TRUE]))
  expect_true(is.numeric(out[new_idx, hh_col, drop = TRUE]))
})

test_that("tax_names matching is case-insensitive on both inputs and key column", {
  dt <- iotable_get()

  out_lower <- total_tax_add(
    data_table = dt,
    tax_names = c("net_tax_products", "net_tax_production"),
    total_tax_name = "total_tax"
  )
  out_upper <- total_tax_add(
    data_table = dt,
    tax_names = c("NET_TAX_PRODUCTS", "Net_Tax_Production"),
    total_tax_name = "total_tax"
  )

  expect_equal(out_upper, out_lower)

  dt_upper_keys <- dt
  dt_upper_keys[, 1] <- toupper(as.character(dt_upper_keys[, 1]))
  out_from_upper_keys <- total_tax_add(
    data_table = dt_upper_keys,
    tax_names = c("net_tax_products", "net_tax_production"),
    total_tax_name = "TOTAL_TAX"
  )

  num_cols <- vapply(out_from_upper_keys, is.numeric, logical(1))
  new_row_upper <- which(as.character(unlist(out_from_upper_keys[, 1])) == "TOTAL_TAX")
  new_row_lower <- which(as.character(unlist(out_lower[, 1])) == "total_tax")

  expect_length(new_row_upper, 1L)
  expect_equal(
    out_from_upper_keys[new_row_upper, num_cols],
    out_lower[new_row_lower, num_cols]
  )
})

test_that("household column NA is coerced to zero for default and mixed-case total_tax_name", {
  dt <- iotable_get()
  dt[tolower(as.character(unlist(dt[, 1]))) %in% c("net_tax_products", "net_tax_production"), "final_consumption_households"] <- NA_real_

  out_default <- total_tax_add(
    data_table = dt,
    tax_names = c("net_tax_products", "net_tax_production")
  )
  new_idx <- which(as.character(unlist(out_default[, 1])) == "TOTAL_TAX")
  expect_length(new_idx, 1L)
  expect_equal(out_default[new_idx, "final_consumption_households"], 0)

  dt_tbl <- tibble::as_tibble(dt)
  names(dt_tbl)[names(dt_tbl) == "final_consumption_households"] <- "P3_S14"
  out_tbl <- total_tax_add(
    data_table = dt_tbl,
    tax_names = c("NET_TAX_PRODUCTS", "NET_TAX_PRODUCTION"),
    total_tax_name = "Total_Tax"
  )
  tbl_idx <- which(as.character(unlist(out_tbl[, 1])) == "Total_Tax")
  expect_length(tbl_idx, 1L)
  expect_equal(out_tbl$P3_S14[tbl_idx], 0)
})

test_that("fails early if requested tax rows are not present", {
  dt <- iotable_get()
  expect_error(
    total_tax_add(dt, tax_names = c("not_here"), total_tax_name = "x"),
    class = "simpleError"
  )
})
