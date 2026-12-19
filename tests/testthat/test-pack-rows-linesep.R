test_that("pack_rows can retain existing LaTeX row spacing", {
  data <- data.frame(left = c("first", "second", "third"), right = 1:3)
  table <- kbl(data, format = "latex", linesep = "\\addlinespace")
  marker <- "\\addlinespace\n"

  default <- pack_rows(table, "Packed rows", 1, 2)
  spaced <- pack_rows(table, "Packed rows", 1, 2, latex_keep_linesep = TRUE)

  expect_false(grepl(marker, default, fixed = TRUE))
  expect_equal(gsub(marker, "", as.character(spaced), fixed = TRUE), as.character(default))
  expect_equal(length(gregexpr(marker, spaced, fixed = TRUE)[[1]]), 2L)
})

test_that("indexed groups retain spacing and add their own group gaps", {
  data <- data.frame(left = letters[1:4], right = 1:4)
  table <- kbl(data, format = "latex", booktabs = TRUE, linesep = "\\addlinespace")
  spaced <- pack_rows(
    table,
    index = c(A = 2, B = 2),
    latex_gap_space = "0.5em",
    latex_keep_linesep = TRUE
  )

  expect_equal(length(gregexpr("\\addlinespace\n", spaced, fixed = TRUE)[[1]]), 3L)
  expect_equal(length(gregexpr("\\addlinespace[0.5em]", spaced, fixed = TRUE)[[1]]), 2L)
})
