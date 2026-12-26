test_that("LaTeX collapse_rows stacks one selected grouping column", {
  data <- data.frame(
    group = rep(c("AAA", "BBB"), each = 2),
    metric = rep(c("med", "min"), 2),
    value = c(0.19, -1.30, 0.44, -0.93)
  )
  table <- kbl(data, format = "latex", longtable = TRUE, booktabs = TRUE) %>%
    kable_styling(latex_options = "repeat_header")
  out <- collapse_rows(
    table, columns = 1, row_group_label_position = "stack",
    row_group_label_fonts = list(list(bold = FALSE, italic = TRUE))
  )

  expect_match(out, "\\multicolumn{3}{l}{\\textit{AAA}}", fixed = TRUE)
  expect_match(out, "\\multicolumn{3}{l}{\\textit{BBB}}", fixed = TRUE)
  expect_match(out, " & med & 0.19", fixed = TRUE)
  expect_match(out, " & min & -0.93", fixed = TRUE)
})

test_that("LaTeX collapse_rows keeps labels inline in a one-column table", {
  data <- data.frame(group = rep(c("AAA", "BBB"), each = 2))
  out <- collapse_rows(
    kbl(data, format = "latex", booktabs = TRUE),
    columns = 1, row_group_label_position = "stack", latex_hline = "custom"
  )
  lines <- strsplit(as.character(out), "\n", fixed = TRUE)[[1]]

  expect_equal(sum(startsWith(lines, "AAA")), 1)
  expect_equal(sum(startsWith(lines, "BBB")), 1)
  expect_false(any(grepl("\\multicolumn", lines, fixed = TRUE)))
})
