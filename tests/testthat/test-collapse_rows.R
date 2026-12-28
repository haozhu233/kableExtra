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

test_that("LaTeX collapse_rows valign = 'top' anchors multirow on the first row", {
  df <- data.frame(
    a = c("a", "a", "a", "a", "b", "b"),
    b = c("a1", "a1", "a2", "a2", "b1", "b1"),
    c = 1:6,
    d = rep("Lorem ipsum dolor sit amet", 6),
    stringsAsFactors = FALSE
  )

  for (hline in c("major", "full", "custom", "none", "linespace")) {
    out <- kbl(df, format = "latex", booktabs = TRUE, longtable = TRUE) %>%
      column_spec(4, width = "10em") %>%
      collapse_rows(columns = 1:2, valign = "top", latex_hline = hline)

    lines <- strsplit(as.character(out), "\n", fixed = TRUE)[[1]]
    body_rows <- lines[grepl("Lorem ipsum dolor sit amet", lines, fixed = TRUE)]
    expect_length(body_rows, 6L)

    expect_match(body_rows[1], "\\multirow[t]{4}{*}", fixed = TRUE)
    expect_match(body_rows[1], "\\multirow[t]{2}{*}", fixed = TRUE)
    expect_match(body_rows[3], "\\multirow[t]{2}{*}", fixed = TRUE)
    expect_match(body_rows[5], "\\multirow[t]{2}{*}", fixed = TRUE)
    expect_false(any(grepl("\\multirow[t]{-", body_rows, fixed = TRUE)))
    expect_false(any(grepl("\\normalbaselineskip", body_rows, fixed = TRUE)))
  }

  full_width_out <- kbl(df, format = "latex", booktabs = TRUE, longtable = TRUE) %>%
    collapse_rows(columns = 1:2, valign = "top", latex_hline = "major") %>%
    kable_styling(full_width = TRUE)
  expect_match(full_width_out, "\\begin{xltabular}", fixed = TRUE)
  expect_match(full_width_out, "\\multirow[t]{4}{*}", fixed = TRUE)
  expect_false(grepl("\\multirow[t]{-", full_width_out, fixed = TRUE))
})

test_that("LaTeX collapse_rows valign = 'bottom' omits upward vmove", {
  df <- data.frame(
    a = c("a", "a", "a", "b", "b", "b"),
    b = 1:6,
    c = rep("Lorem ipsum dolor sit amet", 6),
    stringsAsFactors = FALSE
  )

  for (hline in c("major", "full", "custom", "none", "linespace")) {
    out <- kbl(df, format = "latex", booktabs = TRUE) %>%
      column_spec(3, width = "10em") %>%
      collapse_rows(columns = 1, valign = "bottom", latex_hline = hline)

    lines <- strsplit(as.character(out), "\n", fixed = TRUE)[[1]]
    body_rows <- lines[grepl("Lorem ipsum dolor sit amet", lines, fixed = TRUE)]
    expect_length(body_rows, 6L)

    expect_match(
      body_rows[3],
      "\\multirow[b]{-3}{*}{\\raggedright\\arraybackslash a}",
      fixed = TRUE
    )
    expect_match(
      body_rows[6],
      "\\multirow[b]{-3}{*}{\\raggedright\\arraybackslash b}",
      fixed = TRUE
    )
  }
})

