# The first cell of every body row, with one ">" for each level of indentation
body_rows <- function(table) {
  doc <- xml2::read_html(as.character(table))
  cells <- xml2::xml_find_all(doc, "//tbody/tr/td[1]")
  level <- as.integer(xml2::xml_attr(cells, "indentlevel", default = "0"))
  paste0(strrep(">", level), xml2::xml_text(cells, trim = TRUE))
}

# With a theme and a box, which pack_rows() has to keep
tab <- kbl(data.frame(x = letters[1:6], y = 1:6), format = "html") |>
  kable_classic() |>
  scroll_box(width = "20em")

test_that("pack_rows(index = ) gives the same table as one call per group", {
  at_once <- pack_rows(tab, index = c(A = 1, " " = 2, "B&B" = 2, C = 1),
                       color = "red")
  one_by_one <- tab |>
    pack_rows("A", 1, 1, color = "red") |>
    pack_rows("B&B", 4, 5, color = "red") |>
    pack_rows("C", 6, 6, color = "red")

  expect_identical(at_once, one_by_one)
  expect_identical(body_rows(at_once),
                   c("A", ">a", "b", "c", "B&B", ">d", ">e", "C", ">f"))
})

test_that("pack_rows(index = ) works on a table that already has groups", {
  packed <- tab |>
    pack_rows("Old", 3, 4) |>
    row_spec(4, bold = TRUE) |>
    pack_rows(index = c(A = 1, B = 4))

  # Rows c and d are in two groups, so they are indented twice
  expect_identical(body_rows(packed),
                   c("A", ">a", "B", ">b", "Old", ">>c", ">>d", ">e", "f"))
  expect_match(packed, "font-weight: bold;[^>]*> d </td>")

  # The next call can still tell the labels from the rows of the data
  expect_identical(
    body_rows(add_indent(packed, 1:6)),
    c("A", ">>a", "B", ">>b", "Old", ">>>c", ">>>d", ">>e", ">f")
  )
})

test_that("pack_rows(indent = FALSE) only adds the label rows", {
  packed <- pack_rows(tab, index = c(A = 3, B = 3), indent = FALSE)
  expect_identical(body_rows(packed),
                   c("A", "a", "b", "c", "B", "d", "e", "f"))

  # Without the label rows, it is the same table, so no <html> or <body>
  label_row <- '<tr grouplength="3"><td colspan="2"[^\n]*</tr>\n'
  expect_identical(gsub(label_row, "", as.character(packed)),
                   as.character(tab))
})

test_that("pack_rows keeps all of a label with its own rows", {
  packed <- pack_rows(tab, "A</td></tr>text<tr><td>more", 1, 6,
                      escape = FALSE, bold = FALSE, indent = FALSE)
  expect_identical(body_rows(packed),
                   c("A", "more", "a", "b", "c", "d", "e", "f"))
  expect_match(packed, "A</td></tr>text<tr><td>more</td></tr>", fixed = TRUE)
})

test_that("pack_rows returns a table without a body unchanged", {
  no_body <- structure("<table><tr><td>1</td></tr></table>",
                       format = "html", class = "knitr_kable")
  expect_identical(pack_rows(no_body, index = c(A = 1)), no_body)
})

test_that("pack_rows(index = ) parses the table once, not once per group", {
  parsed <- 0
  read_table <- read_kable_as_xml
  local_mocked_bindings(read_kable_as_xml = function(x) {
    parsed <<- parsed + 1
    read_table(x)
  })
  pack_rows(tab, index = c(A = 1, B = 2, C = 3))
  expect_equal(parsed, 1)
})
