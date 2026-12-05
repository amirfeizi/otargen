test_that("API URL can be configured and defaults to the current endpoint", {
  old <- getOption("otargen.api_url")
  on.exit(options(otargen.api_url = old), add = TRUE)
  options(otargen.api_url = NULL)
  expect_identical(otargen_api_url(), "https://api.platform.opentargets.org/graphql")
  options(otargen.api_url = "https://example.org/graphql")
  expect_identical(otargen_api_url(), "https://example.org/graphql")
  options(otargen.api_url = "")
  expect_error(otargen_api_url(), "non-empty URL string")
})

test_that("GraphQL errors are raised instead of appearing as empty data", {
  fake_client <- list(exec = function(query, variables) {
    jsonlite::toJSON(list(data = NULL, errors = list(list(message = "Unknown field 'oldField'"))),
                     auto_unbox = TRUE)
  })
  expect_error(otargen_exec(fake_client, "query { oldField }"),
               "Unknown field 'oldField'")
})
