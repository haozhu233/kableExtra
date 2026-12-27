expected_table <- mtcars[1:3, 1:3]

test_xml_to_html_table_case_base <- kbl(expected_table, 'html')
test_xml_to_html_table_case_with_two_header_rows <- kbl(
  expected_table, 'html'
  ) %>%
  add_header_above(c(' ', 'group' = 3))
test_xml_to_html_table_case_with_pack_rows <- kbl(
  expected_table, 'html'
  ) %>%
  pack_rows('g1', 1, 2) %>%
  pack_rows('g2', 3, 3)
test_xml_to_html_table_case_with_color <- kbl(
  expected_table, 'html'
) %>%
  column_spec(1, color='red')
test_xml_to_html_table_case_with_footnote <- kbl(expected_table, 'html') %>%
  footnote('footnote test.')

for (test_case in list(
  test_xml_to_html_table_case_base,
  test_xml_to_html_table_case_with_two_header_rows,
  test_xml_to_html_table_case_with_pack_rows,
  test_xml_to_html_table_case_with_color,
  test_xml_to_html_table_case_with_footnote
)) {
  returned_table <- read_table_data_from_xml(kable_as_xml(test_case))
  returned_table[] <- lapply(returned_table, as.numeric)
  testthat::expect_equal(returned_table,expected_table, ignore_attr = TRUE)
}

test_that("collapse_rows keeps a blank first header in the column positions", {
  data <- data.frame(
    variable = c("Age", "Age", "Cost", "Cost"),
    statistic = rep(c("Mean", "Median"), 2),
    estimate = 1:4
  )
  tab <- kbl(data, format = "html", col.names = c("", "", "Overall")) |>
    collapse_rows(columns = 1L)
  doc <- xml2::read_html(as.character(tab))
  spans <- xml2::xml_find_all(doc, "//tbody/tr/td[1][@rowspan]")

  expect_identical(xml2::xml_text(spans, trim = TRUE), c("Age", "Cost"))
  expect_identical(xml2::xml_attr(spans, "rowspan"), c("2", "2"))
  cells <- xml2::xml_find_all(doc, "//tbody/tr[position() mod 2 = 0]/td[1]")
  expect_identical(xml2::xml_text(cells, trim = TRUE), rep("Median", 2))
})

test_that("collapse_rows counts displayed row names as a physical column", {
  row_names <- paste("Observation", 1:4)
  data <- data.frame(
    variable = c("Age", "Age", "Cost", "Cost"),
    estimate = 1:4,
    row.names = row_names
  )
  tab <- kbl(data, format = "html", row.names = TRUE)
  row_name_result <- collapse_rows(tab, columns = 1L)
  data_result <- collapse_rows(tab, columns = 2L)
  row_name_doc <- xml2::read_html(as.character(row_name_result))
  data_doc <- xml2::read_html(as.character(data_result))

  expect_length(xml2::xml_find_all(row_name_doc, "//tbody/tr/td[@rowspan]"), 0L)
  name_cells <- xml2::xml_find_all(data_doc, "//tbody/tr/td[1]")
  expect_identical(xml2::xml_text(name_cells, trim = TRUE), row_names)
  spans <- xml2::xml_find_all(data_doc, "//tbody/tr/td[2][@rowspan]")
  expect_identical(xml2::xml_text(spans, trim = TRUE), c("Age", "Cost"))
  expect_identical(xml2::xml_attr(spans, "rowspan"), c("2", "2"))
})

test_that("HTML before and after the table stays through several functions", {
  tab <- kbl(data.frame(x = "a"), format = "html")
  tab[1] <- paste0("<p>before</p>", tab, "<p>after</p>")
  expect_match(row_spec(tab, 1), "^<p>before</p>\n<table>.*</table>\n<p>after</p>$")

  output <- tab |>
    kable_styling() |>
    pack_rows("group", 1, 1) |>
    column_spec(1, bold = TRUE) |>
    scroll_box(width = "20em")
  expect_length(output, 1)

  box <- xml2::xml_find_all(xml2::read_html(as.character(output)), "//body/*")
  expect_length(box, 1)
  expect_identical(xml2::xml_name(xml2::xml_children(box)), c("p", "table", "p"))
})
