# Pure output tests moved from core tests/testthat/test-ods-rtf.R.

test_that("a PROC PRINT table wider than the page splits into balanced column groups", {
  groups <- function(w) lengths(sasonr.ods:::rtf_print_groups(w))
  expect_identical(groups(rep(462, 24)), 24L)
  expect_identical(groups(rep(462, 25)), c(18L, 7L))
  expect_identical(groups(rep(462, 52)), c(21L, 21L, 10L))
  expect_identical(groups(rep(987, 23)), c(9L, 9L, 5L))
  # balanced groups that would need one more group: filled up to the page
  expect_identical(groups(rep(810, 40)), c(14L, 14L, 12L))
  expect_identical(groups(rep(5748, 4)), c(2L, 2L))
})

test_that("the Obs or ID column starts every group and counts once per group", {
  groups <- function(w, h) lengths(sasonr.ods:::rtf_print_groups(w, h))
  expect_identical(groups(c(512, rep(462, 24)), 1L), c(18L, 8L))
  expect_identical(groups(c(247, rep(462, 28)), 1L), c(20L, 10L))
})
