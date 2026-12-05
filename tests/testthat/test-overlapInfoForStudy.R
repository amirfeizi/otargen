test_that("overlapInfoForStudy returns lead-variant overlap structure", {
  skip_on_cran()
  result <- overlapInfoForStudy("GCST90002357", list("GCST90025975"))
  expect_type(result, "list")
  expect_named(result, c("overlap_info", "variant_intersection_set"))
  expect_s3_class(result$overlap_info, "tbl_df")
  expect_type(result$variant_intersection_set, "character")
})
