test_that("the 44 keep exports exist and keep their contract signatures", {
  exports <- getNamespaceExports("sasonr.ods")
  expect_true(all(keep_contract_exports %in% exports))
  # non-keep internal-only and moved-to-core names are no longer exported
  dropped <- c(
    "ods_cols",
    "render_cell_positions",
    "render_join_lines",
    "html_center",
    "log_wrap",
    "lst_keep_trailing_blanks",
    "new_sasonr_render_table",
    "render_cells",
    "render_cols",
    "render_rows",
    "report_flow_lines",
    "report_heading_lines",
    "report_listing_render",
    "tab_wrap",
    "validate_sasonr_render_table"
  )
  expect_false(any(dropped %in% exports))
  ns <- asNamespace("sasonr.ods")
  pv <- keep_contract_params()
  for (nm in keep_contract_exports) {
    f <- get0(nm, envir = ns, inherits = FALSE)
    got <- if (is.function(f)) {
      names(formals(f))
    } else {
      fm <- suppressWarnings(tryCatch(formals(args(f)), error = function(e) NULL))
      if (is.null(fm)) "<constant>" else names(fm)
    }
    expect_identical(got, pv[[nm]], info = nm)
  }
})
