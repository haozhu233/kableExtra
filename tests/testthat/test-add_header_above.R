test_that("add_header_above accepts p{3cm}", {
  expect_snapshot(
    kbl(
      mtcars[1:3, 1:3], 'latex'
    ) %>%
      add_header_above(c(' ',
                       'This is a very long header that will need to be wrapped' = 3),
                     align = c('l', 'p{3cm}')))
})

test_that("add_header_above updates both headers of a repeating longtable", {
  add_group <- function(table) {
    add_header_above(table, c(" " = 1, "Sample Group" = 2))
  }
  repeat_header <- function(table) {
    kable_styling(table, latex_options = "repeat_header")
  }

  for (booktabs in c(FALSE, TRUE)) {
    table <- kbl(
      data.frame(label = "Row", x = 1L, y = 2L),
      format = "latex", longtable = TRUE, booktabs = booktabs, caption = "Example"
    )

    expect_identical(
      as.character(add_group(repeat_header(table))),
      as.character(repeat_header(add_group(table)))
    )
  }
})
