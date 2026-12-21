test_kable_md_parser_case_base <- data.frame(
  Name = c('John', 'Jane', 'Adam'),
  Age = c(30, 28, 35),
  City = c('NY', 'LA', '')
)

md_table = as.character(knitr::kable(test_kable_md_parser_case_base, caption='sss', label='ss', align = c('l', 'c', 'r')))

test_that("Markdown table conversion escapes every LaTeX backslash", {
  cells <- matrix(
    c("$\\alpha + \\beta$", "plain text", "\\gamma", NA_character_),
    nrow = 2
  )
  expected <- matrix(
    c("$\\\\alpha + \\\\beta$", "plain text", "\\\\gamma", NA_character_),
    nrow = 2
  )

  expect_identical(sim_all_double_escape(cells), expected)
})
