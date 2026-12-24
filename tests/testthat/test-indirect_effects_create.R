test_that("indirect_effects_create works", {
  nl <- netherlands_2000
  input_coeff_nl <- input_coefficient_matrix_create(
    data_table = netherlands_2000,
    households = FALSE
  )

  compensation_indicator <- input_indicator_create(
    netherlands_2000,
    "compensation_employees"
  )

  I_nl <- leontief_inverse_create(input_coeff_nl)

  expect_equal(names(indirect_effects_create(
    input_requirements = compensation_indicator,
    inverse = I_nl
  ))[1], "prod_na")
})

test_that("indirect effects are total minus direct requirements", {
  input_coeff_nl <- input_coefficient_matrix_create(
    data_table = netherlands_2000,
    households = FALSE
  )
  compensation_indicator <- input_indicator_create(
    netherlands_2000,
    "compensation_employees"
  )
  I_nl <- leontief_inverse_create(input_coeff_nl)

  ind <- indirect_effects_create(
    input_requirements = compensation_indicator,
    inverse = I_nl
  )

  w <- as.numeric(compensation_indicator[, -1])
  total <- as.numeric(w %*% as.matrix(I_nl[, -1]))

  expect_equal(as.numeric(ind[1, -1]), total - w)

  # direct requirement + indirect effect = total effect
  dir <- direct_effects_create(
    input_requirements = compensation_indicator,
    inverse = I_nl
  )
  expect_equal(w + as.numeric(ind[1, -1]), as.numeric(dir[1, -1]))

  # and (direct + indirect) / direct is the Type I multiplier
  mult <- input_multipliers_create(
    input_requirements = compensation_indicator,
    Im = I_nl
  )
  expect_equal(
    (w + as.numeric(ind[1, -1])) / w,
    as.numeric(mult[1, -1])
  )

  expect_equal(ind[[1]], "compensation_employees_indirect_effect")
})

test_that("indirect_effects_create() rounds when digits is given", {
  input_coeff_nl <- input_coefficient_matrix_create(netherlands_2000)
  compensation_indicator <- input_indicator_create(
    netherlands_2000,
    "compensation_employees"
  )
  I_nl <- leontief_inverse_create(input_coeff_nl)

  ind <- indirect_effects_create(compensation_indicator, I_nl)
  ind_3 <- indirect_effects_create(compensation_indicator, I_nl, digits = 3)

  expect_equal(as.numeric(ind_3[1, -1]), round(as.numeric(ind[1, -1]), 3))
})
