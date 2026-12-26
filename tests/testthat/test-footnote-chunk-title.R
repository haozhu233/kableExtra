test_that("a chunked LaTeX note starts with its formatted title", {
  table <- kbl(head(mtcars, 5), format = "latex", booktabs = TRUE)
  table <- kable_styling(table, latex_options = "scale_down")
  note <- strrep("-", 200)
  output <- footnote(
    table,
    general = note,
    threeparttable = TRUE,
    footnote_as_chunk = TRUE
  )

  lines <- strsplit(as.character(output), "\n", fixed = TRUE)[[1]]
  items <- lines[startsWith(lines, "\\item")]
  expect_identical(items, paste0("\\item \\textit{Note: } ", note))
})

test_that("LaTeX note titles preserve other footnote layouts", {
  table <- kbl(head(mtcars, 2), format = "latex", booktabs = TRUE)
  items <- function(x) {
    lines <- strsplit(as.character(x), "\n", fixed = TRUE)[[1]]
    lines[startsWith(lines, "\\item")]
  }

  multi <- footnote(
    table,
    general = c("First", "Second"),
    footnote_as_chunk = TRUE,
    threeparttable = TRUE
  )
  expect_identical(
    items(multi),
    c("\\item \\textit{Note: } First", "\\item Second")
  )

  separate <- footnote(table, general = "Text", threeparttable = TRUE)
  expect_identical(
    items(separate),
    c("\\item \\textit{Note: } ", "\\item Text")
  )

  numbered <- footnote(
    table,
    number = "Text",
    number_title = "Sources: ",
    threeparttable = TRUE,
    footnote_as_chunk = TRUE
  )
  expect_identical(
    items(numbered),
    c("\\item \\textit{Sources: } ", "\\item[1] Text")
  )
})
