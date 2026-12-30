# The provider registry of the ODS layer.

test_that("registered providers are returned and missing ones fail loud", {
  expect_error(
    sasonr.ods:::ods_provider("html_template", "not_registered"),
    class = "sasonr_unsupported"
  )
  expect_error(
    sasonr.ods:::ods_register("html_template", "print", 1),
    class = "sasonr_unsupported"
  )
  sasonr.ods:::ods_register("test_provider", "identity", identity)
  expect_identical(sasonr.ods:::ods_provider("test_provider", "identity"), identity)
})
