test_that("Leontief inverse works for a minimal matrix", {
  minimal_matrix <- data.frame(
    iotables_row = c("A", "B"),
    A = c(0.2, 0.4),
    B = c(0.1, 0.2)
  )

  L <- leontief_inverse_create(minimal_matrix, digits = 3)

  expected <- matrix(c(1.333, 0.667, 0.167, 1.333),
    nrow = 2,
    byrow = FALSE
  )
  colnames(expected) <- c("A", "B")
  rownames(expected) <- c("1", "2")

  expect_equal(
    as.matrix(L[, -1]),
    expected,
    tolerance = 1e-3
  )
})


test_that("leontief_inverse_create() reproduces Beutel Table 15.10
          on page 488", {
  cm_de <- input_coefficient_matrix_create(
    data_table = iotable_get(source = "germany_1995")
  )
  L <- leontief_inverse_create(cm_de)

  # Table 15.10, diagonal values
  # ~1.0339, 1.4292, 1.0289 for the same sectors
  expect_equal(round(L[1, 2], 3), 1.0339, tolerance = 1e-3)
  expect_equal(round(L[2, 3], 3), 1.4292, tolerance = 1e-3)
  expect_equal(round(L[3, 4], 3), 1.0289, tolerance = 1e-3)
})


test_that("leontief_inverse_create() gives the same result with or without
          the total row in the coefficient matrix", {
  germany_io <- iotable_get(source = "germany_1995")

  cm_products <- coefficient_matrix_create(
    data_table = germany_io,
    total = "output",
    return_part = "products"
  )
  cm_input <- input_coefficient_matrix_create(data_table = germany_io)

  # Independent reference: L = (I - A)^-1 with A = Z / x_j
  Z <- as.matrix(germany_io[1:6, 2:7])
  x <- as.numeric(germany_io[germany_io$iotables_row == "output", 2:7])
  L_ref <- solve(diag(6) - sweep(Z, 2, x, "/"))

  L_products <- leontief_inverse_create(cm_products)
  L_input <- leontief_inverse_create(cm_input)

  expect_equal(L_products[[1]], L_input[[1]])
  expect_equal(unname(as.matrix(L_products[, -1])), unname(L_ref))
  expect_equal(unname(as.matrix(L_input[, -1])), unname(L_ref))
})
