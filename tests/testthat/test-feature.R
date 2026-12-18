test_that("the feature is declared in DESCRIPTION, its extension optional", {
  # Tables and HTML are standard MIME types, which frontends render without
  # an extension: jupyterlab-r-display only adds to them, and jupyter reports
  # the feature as working without it.
  desc <- utils::packageDescription("jupyter.display")
  expect_identical(desc[["Config/jupyter/feature"]], "Rich display")
  expect_identical(desc[["Config/jupyter/capability"]], display_target)
  expect_identical(
    desc[["Config/jupyter/protocols"]],
    as.character(display_protocol_version)
  )
  expect_identical(desc[["Config/jupyter/extension"]], "jupyterlab-r-display")
  expect_identical(desc[["Config/jupyter/extension-required"]], "false")
})
