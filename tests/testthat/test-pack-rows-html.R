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
