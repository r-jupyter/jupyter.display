test_that("the feature is declared in DESCRIPTION, without an extension", {
  # Tables and HTML are standard MIME types, which frontends render without
  # an extension: the feature has a name, but no capability, protocols or
  # extension to check.
  desc <- utils::packageDescription("jupyter.display")
  expect_identical(desc[["Config/jupyter/feature"]], "Rich display")
  expect_null(desc[["Config/jupyter/capability"]])
  expect_null(desc[["Config/jupyter/extension"]])
})
