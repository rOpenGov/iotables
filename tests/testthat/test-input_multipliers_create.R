library(testthat)

context("Creating input multipliers")

nl <- netherlands_2000

input_coeff_nl <- input_coefficient_matrix_create(
  data_table = netherlands_2000,
  households = FALSE
)

compensation_indicator <- input_indicator_create(netherlands_2000, "compensation_employees")

I_nl <- leontief_inverse_create(input_coeff_nl)
mult <- input_multipliers_create(
  input_requirements = compensation_indicator,
  Im = I_nl
)

published_multipliers <- c(2.466, 2.333, 1.84, 2.372, 1.953, 1.417)


test_that("get_input_flow correct input coefficients are returned", {
  expect_equal(as.numeric(mult[2:7]), published_multipliers,
    tolerance = .0005
  )
})

test_that("input_multipliers_create() does not depend on the column order of the requirements", {
  I_nl <- leontief_inverse_create(
    input_coefficient_matrix_create(netherlands_2000)
  )
  compensation_indicator <- input_indicator_create(
    netherlands_2000, "compensation_employees"
  )
  reordered <- compensation_indicator[, c(1, 7:2)]

  w <- as.numeric(compensation_indicator[, -1])
  expected <- as.numeric(w %*% as.matrix(I_nl[, -1])) / w

  m <- input_multipliers_create(compensation_indicator, I_nl)
  m_reordered <- input_multipliers_create(reordered, I_nl)

  expect_equal(as.numeric(m[1, -1]), expected)
  expect_equal(names(m_reordered), names(m))
  expect_equal(as.numeric(m_reordered[1, -1]), expected)
})
