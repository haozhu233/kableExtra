
test_that("repeat_header marks the last row, not a rule that follows it (#299)", {
  x <- knitr::kable(data.frame(a = 1:2, b = 3:4), "latex",
                    booktabs = TRUE, longtable = TRUE)
  styled <- function(y) as.character(kable_styling(y, latex_options = "repeat_header"))

  for (y in list(row_spec(x, 2, hline_after = TRUE),
                 row_spec(x, 2, extra_latex_after = "\\hline"))) {
    out <- styled(y)
    expect_match(out, "2 & 4\\\\\\\\\\*\n\\\\(hline|midrule)\n")
    expect_no_match(out, "(hline|midrule)\\*")
  }
})

test_that("fixed_thead styles the complete header in both HTML helpers", {
  table <- kbl(data.frame(Name = c("a", "b"), Value = 1:2), format = "html")
  table <- column_spec(table, 1, color = "red", include_thead = TRUE)
  fixed <- list(enabled = TRUE, background = "#ffd060")
  styled <- function(x) kable_styling(x, fixed_thead = fixed)
  add_row <- function(x) add_header_above(x, c("Outer header" = 2))
  header <- function(x) xml2::xml_find_first(xml2::read_html(as.character(x)), "//thead")

  for (result in list(
    add_row(styled(table)),
    styled(add_row(table)),
    scroll_box(add_row(table), height = "100px", fixed_thead = fixed)
  )) {
    thead <- header(result)
    expect_length(xml2::xml_find_all(thead, "./tr"), 2)
    expect_match(xml2::xml_attr(thead, "style"), "position: sticky; top:0;", fixed = TRUE)
    expect_match(xml2::xml_attr(thead, "style"), "background-color: #ffd060;", fixed = TRUE)
    th <- xml2::xml_find_first(thead, "./tr[last()]/th")
    expect_match(xml2::xml_attr(th, "style"), "color: red", fixed = TRUE)
    expect_match(xml2::xml_attr(th, "style"), "position: sticky;", fixed = TRUE)
  }

  disabled <- header(kable_styling(add_row(table), fixed_thead = FALSE))
  expect_false(grepl("position: sticky", xml2::xml_attr(disabled, "style"), fixed = TRUE))

  no_header <- kbl(data.frame(Value = 1:2), format = "html", col.names = NULL)
  expect_false(grepl(
    "position: sticky", as.character(kable_styling(no_header, fixed_thead = TRUE)), fixed = TRUE
  ))
})
