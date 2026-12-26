# Rows are found by their position, but group labels are rows of the table as
# well, and collapsing a column leaves some rows with fewer cells.

df <- data.frame(
  g = c("a", "a", "b"), h = c("x", "x", "y"), n = 1:3, m = c("p", "q", "r")
)

# One string per row, header first: the text of its cells, or of some of them
row_text <- function(table, cells = "./*") {
  rows <- xml2::xml_find_all(xml2::read_html(as.character(table)), "//tr")
  vapply(rows, function(row) {
    text <- xml2::xml_text(xml2::xml_find_all(row, cells), trim = TRUE)
    paste(text, collapse = " ")
  }, "")
}

test_that("HTML: group labels don't count as rows", {
  grouped <- kbl(df, format = "html") |>
    pack_rows("G1", 1, 2) |>
    pack_rows("G2", 3, 3)
  bold <- "./td[contains(@style, 'font-weight: bold')]"

  output <- column_spec(grouped, 3, bold = c(TRUE, FALSE, TRUE))
  expect_identical(row_text(output, bold), c("", "", "1", "", "", "3"))

  output <- row_spec(grouped, 2:3, bold = TRUE)
  expect_identical(row_text(output, bold),
                   c("", "", "", "a x 2 q", "", "b y 3 r"))

  expect_warning(output <- remove_column(grouped, c(1, 3)), "recommended")
  expect_identical(row_text(output), c("h m", "G1", "x p", "x q", "G2", "y r"))
})

test_that("HTML: collapse and remove two columns", {
  output <- kbl(df, format = "html") |> collapse_rows(1:2)
  expect_identical(row_text(output), c("g h n m", "a x 1 p", "2 q", "b y 3 r"))
  expect_identical(row_text(remove_column(output, 2:3)),
                   c("g m", "a p", "q", "b r"))
})

test_that("LaTeX: column_spec can style some rows, then others", {
  output <- kbl(df, format = "latex", booktabs = TRUE) |>
    column_spec(4, bold = c(TRUE, FALSE, TRUE)) |>
    column_spec(4, italic = c(FALSE, TRUE, TRUE))
  expect_match(output, "1 & \\textbf{p}\\\\\n", fixed = TRUE)
  expect_match(output, "2 & \\em{q}\\\\\n", fixed = TRUE)
  expect_match(output, "3 & \\em{\\textbf{r}}\\\\\n", fixed = TRUE)
})

test_that("LaTeX: collapse_rows uses the width set by column_spec", {
  output <- kbl(df, format = "latex") |>
    column_spec(1, width = "3cm") |>
    collapse_rows(1)
  expect_match(output, "\\multirow{-2}{3cm}", fixed = TRUE)
})

test_that("LaTeX: a second kable_styling reuses the table environment", {
  output <- kbl(df, format = "latex") |> kable_styling() |> kable_styling()
  tables <- regmatches(output, gregexpr("\\begin{table}", output, fixed = TRUE))
  expect_length(tables[[1]], 1)
})

test_that("LaTeX: a column width leaves links in other columns alone", {
  # As a regular expression, this link would be invalid
  output <- kbl(data.frame(x = "a", y = "b"), format = "latex") |>
    column_spec(1, link = "https://example.org/?q=f(x") |>
    column_spec(2, width = "3cm")
  expect_match(output, "\n\\href{https://example.org/?q=f(x}{a} & b\\\\\n",
               fixed = TRUE)
})
