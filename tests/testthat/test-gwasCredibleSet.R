test_that("gwasCredibleSet returns current credible-set locus fields", {
  skip_on_cran()
  result <- gwasCredibleSet("GCST90002346", "1_154119580_C_A")
  expect_true(is.data.frame(result))
  expect_gt(nrow(result), 0)
  expect_true(all(c("tagVariant.id", "postProb", "confidence") %in% names(result)))
})
