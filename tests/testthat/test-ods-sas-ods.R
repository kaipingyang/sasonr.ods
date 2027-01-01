# Tests for the S7 sas_ods container (spec 26 section 10, R2 and B3 review).

sas_ods_test_tables <- function() {
  list(
    sas_ods_table(
      data.frame(grp = c("a", "b"), mean = c(1.5, 3.5)),
      name = "Summary",
      label = "Summary statistics",
      path = "Means.Summary",
      kind = "base.summary"
    ),
    sas_ods_table(
      data.frame(n = c(4)),
      name = "Moments",
      label = "Moments",
      path = "Univariate.Moments",
      kind = "base.summary"
    )
  )
}

test_that("sas_ods stores only tables and computes output, listing, names and paths", {
  tabs <- sas_ods_test_tables()
  o <- sas_ods(tabs)
  expect_identical(S7::prop_names(o), c("tables", "output", "listing", "names", "paths"))
  expect_identical(o@tables, tabs)
  expect_identical(o@names, c("Summary", "Moments"))
  expect_identical(o@paths, c("Means.Summary", "Univariate.Moments"))
  expect_identical(o@output$Summary, tabs[[1]]@data)
  expect_identical(o@output$Moments, data.frame(n = 4))
  expect_identical(names(o@output), c("Summary", "Moments"))
  expect_error(o@listing, "does not render ODS template")
  expect_error(o@output_inputs, "Property not found")

  one <- sas_ods(tabs[[1]])
  expect_length(one@tables, 1L)
  expect_identical(one@names, "Summary")

  empty <- sas_ods()
  expect_length(empty@tables, 0L)
  expect_identical(empty@output, list())
  expect_identical(empty@names, character())
  expect_identical(empty@listing, character())
})

test_that("computed properties of sas_ods are read-only", {
  o <- sas_ods(sas_ods_test_tables())
  expect_error(o@names <- "x", "read-only")
  expect_error(o@paths <- "x", "read-only")
  expect_error(o@output <- list(), "read-only")
  expect_error(o@listing <- character(), "read-only")
})

test_that("tables of one name are stacked by default in @output", {
  t1 <- sas_ods_table(data.frame(v = 1), name = "Summary", path = "A.Summary")
  t2 <- sas_ods_table(data.frame(v = 2), name = "Summary", path = "B.Summary")
  o <- sas_ods(list(t1, t2))
  expect_identical(names(o@output), "Summary")
  expect_identical(o@output$Summary, data.frame(v = c(1, 2)))
})

test_that("sas_ods validates its tables and renders HTML", {
  old <- .ods_providers[["html_template"]][["print"]]
  on.exit(
    {
      e <- .ods_providers[["html_template"]]
      e[["print"]] <- old
    },
    add = TRUE
  )
  ods_register("html_template", "print", function(tb) {
    "<table class=\"sas-table\"><tr><td>1.5</td></tr></table>"
  })
  tabs <- sas_ods_test_tables()
  for (i in seq_along(tabs)) {
    tabs[[i]]@template@kind <- "base.print"
  }
  o <- sas_ods(tabs)
  expect_error(sas_ods(list(1)), "`tables`")
  expect_error(sas_ods(list(data.frame(x = 1))), "`tables`")
  html <- sas_ods_html(o)
  expect_match(html, "<html", fixed = TRUE)
  expect_identical(html, sas_ods_html(tabs))
})
