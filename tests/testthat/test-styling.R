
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
