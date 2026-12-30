test_that("Issue #598: column widths preserve explicit LaTeX vertical rules", {
  df <- data.frame(a = 1:3, b = 1:3, c = 1:3)
  wide <- ">{\\raggedleft\\arraybackslash}p{3cm}"

  tab <- knitr::kable(df, "latex", vline = "", caption = "rrr")
  out <- column_spec(tab, 1:3, width = "3cm")
  expect_match(out, "\\caption{rrr}", fixed = TRUE)
  expect_match(out, paste0("{", strrep(wide, 3), "}"), fixed = TRUE)

  tab <- knitr::kable(df, "latex", booktabs = TRUE, vline = "||")
  out <- column_spec(tab, 1, width = "3cm")
  out <- column_spec(out, 3, width = "3cm")
  expect_match(out, paste0("{", wide, "||r||", wide, "}"), fixed = TRUE)
})

test_that("Issue #887: multiple escapes", {
  expect_snapshot(
    kbl(x = head(mtcars), format = "latex") %>%
      pack_rows(group_label = "Group $\\Delta = \\text{A}^1$",
                start_row = 2, end_row = 5, escape = FALSE)
  )
})

test_that("Issue #876: complex alignment", {
  expect_snapshot(
    kbl(x = mtcars[1:2,1:2],
        format = "latex",
        align = rep("p{2cm}",2)) %>%
      kable_styling(latex_options = "scale_down")
  )
})


test_that("Issue #861:  pack_rows with tabularx", {
  expect_snapshot(
    kbl(mtcars, format="latex", tabular = "tabularx",
        valign="{\\textwidth}") %>%
      kableExtra::pack_rows("XXX", 1,2)

  )
}
)

test_that("Issue #849: kbl uses tab.cap when caption is omitted", {
  knit_table <- function(code, tab_cap = "'Chunk caption'") {
    knitr::knit(
      text = c(
        paste0("```{r table-cap, echo = FALSE, results = 'asis', tab.cap = ", tab_cap, "}"),
        code,
        "```"
      ),
      envir = new.env(),
      quiet = TRUE
    )
  }

  html <- knit_table("kableExtra::kbl(data.frame(x = 1), format = 'html')")
  expect_match(html, "<caption>Chunk caption</caption>", fixed = TRUE)

  latex <- knit_table("kableExtra::kbl(data.frame(x = 1), format = 'latex')")
  expect_match(latex, "\\caption{\\label{tab:table-cap}Chunk caption}", fixed = TRUE)

  grouped <- knit_table(
    "kableExtra::kbl(list(data.frame(x = 1), data.frame(y = 2)), format = 'latex')"
  )
  floats <- regmatches(grouped, gregexpr("\\begin{table}", grouped, fixed = TRUE))
  expect_length(floats[[1]], 1L)
  expect_match(grouped, "\\caption{\\label{tab:table-cap}Chunk caption}", fixed = TRUE)

  no_caption <- knit_table(
    "kableExtra::kbl(data.frame(x = 1), format = 'latex')", tab_cap = "NA"
  )
  expect_false(any(grepl("\\begin{table}", no_caption, fixed = TRUE)))

  explicit <- knit_table(
    "kableExtra::kbl(data.frame(x = 1), format = 'html', caption = 'Explicit')"
  )
  expect_match(explicit, "<caption>Explicit</caption>", fixed = TRUE)

  suppressed <- knit_table(
    "kableExtra::kbl(data.frame(x = 1), format = 'html', caption = NULL)"
  )
  expect_false(any(grepl("<caption>", suppressed, fixed = TRUE)))
})

test_that("Issue #836:  latex allowed in add_header_above", {
  expect_snapshot(
    kbl(mtcars[1:2, 1:2], col.names=NULL,
             format = "latex") |>
    add_header_above("\\textbf{HEADER}", escape = FALSE)
  )
}
)

test_that("Issue #921: pre-doubled backslashes (tablet-style) round-trip", {
  # Callers such as `tablet` pre-double every backslash before passing to
  # add_header_above() / pack_rows(). With `latex_prescaped = "auto"` (default)
  # the header/label is auto-detected as pre-doubled and produces the correct
  # single-backslash LaTeX in the output.
  expect_snapshot(
    kbl(mtcars[1:2, 1:2], col.names = NULL, format = "latex") |>
      add_header_above(c("\\\\(\\\\textrm{Group}\\\\)" = 2, " " = 1),
                       escape = FALSE)
  )
  expect_snapshot(
    kbl(mtcars[1:4, 1:2], format = "latex", booktabs = TRUE) |>
      pack_rows("\\\\(\\\\textrm{Group}\\\\)", 1, 2, escape = FALSE)
  )
})

test_that("Issue #921: latex_prescaped = FALSE preserves raw \\\\ line break", {
  # For the rare case where a user really wants a `\\` LaTeX line break
  # inside a header/label with escape = FALSE, `latex_prescaped = FALSE`
  # disables the auto-normalization and treats the input as raw LaTeX.
  expect_snapshot(
    kbl(mtcars[1:2, 1:2], col.names = NULL, format = "latex") |>
      add_header_above(c("A\\\\B" = 2, " " = 1),
                       escape = FALSE, latex_prescaped = FALSE)
  )
})

test_that("Issue #921: latex_prescaped = TRUE halves pre-doubled input", {
  # Callers that always pre-double can pin the behavior explicitly.
  expect_snapshot(
    kbl(mtcars[1:2, 1:2], col.names = NULL, format = "latex") |>
      add_header_above(c("\\\\textbf{H}" = 2, " " = 1),
                       escape = FALSE, latex_prescaped = TRUE)
  )
})

test_that("pack_rows(index=, escape=FALSE) does not eat backslashes", {
  # Prior to 1.4.1 the `index =` branch called `regex_unescape()` on the
  # user-supplied labels, which silently halved every backslash. Raw LaTeX
  # like "\\Delta" or "\\alpha" therefore rendered as "Delta"/"alpha". The
  # two `pack_rows()` paths (`index =` vs `group_label =`) should agree.
  expect_snapshot(
    kbl(mtcars[1:4, 1:2], format = "latex", booktabs = TRUE) |>
      pack_rows(index = c("\\Delta" = 2, "\\alpha" = 2), escape = FALSE)
  )
})

test_that("Issue #814: pack_rows decodes named HTML entities in group labels", {
  tab <- kbl(data.frame(id = 1:2, sa = 3:4), format = "html")
  packed <- pack_rows(tab, index = c("&alpha;" = 2), escape = FALSE)
  doc <- xml2::read_html(as.character(packed), encoding = "UTF-8")
  rows <- xml2::xml_find_all(doc, "//table/tbody/tr")

  expect_length(rows, 3L)
  expect_identical(xml2::xml_attr(rows[[1]], "grouplength"), "2")
  expect_length(xml2::xml_children(rows[[1]]), 1L)
  expect_identical(xml2::xml_attr(xml2::xml_child(rows[[1]], 1L), "colspan"), "2")
  expect_identical(
    xml2::xml_text(xml2::xml_find_first(rows[[1]], "./td/strong")), "\u03b1"
  )
  body_cells <- xml2::xml_find_all(doc, "//tbody/tr[position() > 1]/td[1]")
  expect_identical(xml2::xml_text(body_cells, trim = TRUE), c("1", "2"))
})

test_that("pack_rows honors literal escaping and preserves raw HTML markup", {
  tab <- kbl(data.frame(id = 1:2), format = "html")
  literal <- pack_rows(tab, "<em>&alpha;</em>", 1, 2)
  literal_doc <- xml2::read_html(as.character(literal), encoding = "UTF-8")
  expect_identical(
    xml2::xml_text(xml2::xml_find_first(literal_doc, "//tr/td/strong")),
    "<em>&alpha;</em>"
  )

  markup <- pack_rows(tab, "<em>\u96ea&nbsp;&alpha;</em>", 1, 2, escape = FALSE)
  markup_doc <- xml2::read_html(as.character(markup), encoding = "UTF-8")
  expect_identical(
    xml2::xml_text(xml2::xml_find_first(markup_doc, "//tr/td/strong/em")),
    "\u96ea\u00a0\u03b1"
  )
})

test_that("Issue #812:  table without header works in collapse_rows", {
  tab <- kbl(mtcars[1:3, 1:4], col.names = NULL,
             format = "html", booktabs = TRUE) |>
    kable_styling(full_width=TRUE) |>
    collapse_rows(columns=2:3)
  expect_s3_class(tab, "knitr_kable")
})

test_that("Issue #806: custom rule widths", {
  expect_snapshot(
    kbl(mtcars[1:3, 1:4],
        caption="kable vary line thickness",
        booktabs = TRUE,
        toprule = "\\toprule[4pt]",
        midrule = "\\midrule[3pt]",
        bottomrule = "\\bottomrule[5pt]",
        linesep = "\\midrule[2pt]") |>
      kable_styling(repeat_header_text = TRUE) |>
      add_header_above(c("", "Group 1" = 2, "Group 2" = 2)) |>
      add_footnote("The footnote") |>
      footnote("Another footnote")
  )
})

test_that("Issue #796", {
    expect_snapshot(
        kbl(mtcars[1:3, 1:4], caption = "Demo table", booktabs = TRUE, format = "latex") |>
            kable_styling(latex_options = c("striped", "hold_position"))
    )
})


# Issue #658: column_spec() fails at single-row headerless tables in latex format.
dat <- data.frame(x = 1, y = 1)
dat <- setNames(dat, NULL)
tab <- kbl(dat, format = "latex") %>%
  column_spec(2, latex_column_spec = "l")
expect_s3_class(tab, "knitr_kable")


# Issue #613: Errors with single row tables using latex_options = "striped" and col.names = NULL
a <- data.frame(b = "Hello World", c = "Goodbye")
tab <- kbl(a, col.names = NULL, format = "latex") %>%
    column_spec(1, width = "16cm")
expect_s3_class(tab, "knitr_kable")

tab <- kbl(a, col.names = NULL, format = "latex") %>%
    kable_styling(latex_options = c("striped"), position = "left")
expect_s3_class(tab, "knitr_kable")



# Issue #534
BelQ <- structure(list(Source = "Kalender 2019", `Sourse of Questions` = "The survey instruments were part of a larger survey that included other motivational constructs. The development and validation of these surveys is reported in prior work [18–22,59]. ", Results = "PCA analysis reveals that for both genders, sense of belonging and identity were not separate from the Expectancy Value Theory constructs. Instead, sense of belonging was closely tied to self-efficacy, which was therefore labeled as “self-efficacy or belonging” component or factor. ", Questions = "Sense of Belonging or Self-efficacy (not separated in a paper):<br>1. Sometimes I worry that I do not belong in this physics class<br>2. I feel like I can be myself in this class<br>3. I am able to help my classmates with physics in the laboratory or in recitation<br>4. I understand concepts I have studied in physics<br>5. If I wanted to, I could be good at physics research<br>6. ", Reference = "Kalender, Z. Y., Marshman, E., Schunn, C. D., Nokes-Malach, T. J., & Singh, C. (2019). Gendered patterns in the construction of physics identity from motivational factors. Physical Review Physics Education Research, 15(2), [020119](https://journals.aps.org/prper/abstract/10.1103/PhysRevPhysEducRes.15.020119)"), row.names = c(NA, -1L), class = c("tbl_df", "tbl", "data.frame"))

# mtcars[1:4, 1:4] |> kbl() |> column_spec(1, italic = TRUE)
tab <- BelQ |>
    kbl(escape = FALSE) |>
    kable_styling(bootstrap_options = c("striped", "hover", "condensed"), font_size = 12, full_width = TRUE) |>
    column_spec(1, width = "40em", include_thead = TRUE) |>
    scroll_box(width = "100%", height = "500px")
expect_s3_class(tab, "kableExtra")

tab <- BelQ |>
    kbl(escape = FALSE) |>
    kable_styling(bootstrap_options = c("striped", "hover", "condensed"), font_size = 12, full_width = TRUE) |>
    column_spec(1, width = "40em", include_thead = FALSE) |>
    scroll_box(width = "100%", height = "500px")
expect_s3_class(tab, "kableExtra")

## This breaks because scroll_box breaks `kable_as_html()`
# tab <- BelQ |>
#     kbl(escape = FALSE) |>
#     kable_styling(bootstrap_options = c("striped", "hover", "condensed"), font_size = 12, full_width = TRUE) |>
#     scroll_box(width = "100%", height = "500px") |>
#     column_spec(1, width = "40em", include_thead = FALSE)
# expect_s3_class(tab, "kableExtra")

test_that("Issue #637: repeated threeparttable footnotes share their environment", {
  cases <- list(
    list(longtable = FALSE, every_page = FALSE, notes = "tablenotes"),
    list(longtable = TRUE, every_page = FALSE, notes = "TableNotes"),
    list(longtable = TRUE, every_page = TRUE, notes = "TableNotes")
  )
  for (case in cases) {
    table <- kbl(
      data.frame(x = 1:2), "latex", booktabs = TRUE,
      longtable = case$longtable
    )
    first <- footnote(
      table, general = "First note", general_title = "",
      threeparttable = TRUE, show_every_page = case$every_page
    )
    second <- footnote(
      first, general = "Second note, 50% & enough", general_title = "",
      threeparttable = TRUE, show_every_page = case$every_page
    )

    closing <- paste0("\\end{", case$notes, "}")
    first_note <- paste0("\\item First note\n", closing)
    expect_match(as.character(first), first_note, fixed = TRUE)
    expected <- sub(
      first_note,
      paste0("\\item First note\n\\item Second note, 50\\% \\& enough\n", closing),
      as.character(first), fixed = TRUE
    )
    expect_identical(as.character(second), expected)
    expect_identical(attr(second, "kable_meta"), attr(first, "kable_meta"))
  }
})

test_that("Issue #564: duplicate-row vphantom stays at the start of the last cell", {
  toydata <- data.frame(
    Var1 = c(1, 2, 2, 3),
    Var2 = c("Hello", "\\kern 1em", "\\kern 1em", "\\kern 1em")
  )
  out <- kbl(toydata, align = "lc", caption = "Test", escape = FALSE,
             booktabs = TRUE, longtable = TRUE, format = "latex") |>
    column_spec(1, latex_column_spec = "p{8em}")
  expect_match(out, "\n2 & \\vphantom{1} \\kern 1em\\\\\n", fixed = TRUE)
  expect_match(out, "\n2 & \\kern 1em\\\\\n", fixed = TRUE)
  expect_false(grepl("\\kern \\vphantom", out, fixed = TRUE))

  df_multi <- data.frame(
    x = c(1, 1, 1),
    y = c("a \\kern 1em", "a \\kern 1em", "a \\kern 1em")
  )
  out_multi <- kbl(df_multi, escape = FALSE, booktabs = TRUE, format = "latex") |>
    row_spec(3, bold = TRUE)
  expect_match(out_multi, "\n1 & \\vphantom{2} a \\kern 1em\\\\\n", fixed = TRUE)
  expect_match(out_multi, "\n1 & \\vphantom{1} a \\kern 1em\\\\\n", fixed = TRUE)
  expect_match(out_multi, "\n\\textbf{1} & \\textbf{a \\kern 1em}\\\\\n", fixed = TRUE)

  df_amp <- data.frame(x = c("a", "a"), y = c("1 \\& 2", "1 \\& 2"))
  out_amp <- kbl(df_amp, escape = FALSE, format = "latex") |>
    row_spec(2, bold = TRUE)
  expect_match(out_amp, "\na & \\vphantom{1} 1 \\& 2\\\\\n", fixed = TRUE)

  df_one <- data.frame(x = c("\\kern 1em", "\\kern 1em"))
  out_one <- kbl(df_one, escape = FALSE, format = "latex") |>
    row_spec(2, bold = TRUE)
  expect_match(out_one, "\n\\vphantom{1} \\kern 1em\\\\\n", fixed = TRUE)
  expect_match(out_one, "\n\\textbf{\\kern 1em}\\\\\n", fixed = TRUE)

  df_one_word <- data.frame(x = c("same", "same"))
  out_one_word <- kbl(df_one_word, format = "latex") |>
    row_spec(2, bold = TRUE)
  expect_match(out_one_word, "\n\\vphantom{1} same\\\\\n", fixed = TRUE)
  expect_match(out_one_word, "\n\\textbf{same}\\\\\n", fixed = TRUE)

  df_empty_last <- data.frame(x = c("b", "b"), y = c("", ""))
  out_empty_last <- kbl(df_empty_last, format = "latex") |>
    row_spec(2, bold = TRUE)
  expect_match(out_empty_last, "\nb & \\vphantom{1} \\\\\n", fixed = TRUE)
  expect_match(out_empty_last, "\n\\textbf{b} & \\textbf{}\\\\\n", fixed = TRUE)

  mc_tex <- paste(
    "\\begin{tabular}{ll}",
    "\\hline",
    "x & y\\\\",
    "\\hline",
    "a & \\multicolumn{1}{>{\\centering\\arraybackslash}p{2cm}}{\\kern 1em}\\\\",
    "a & \\multicolumn{1}{>{\\centering\\arraybackslash}p{2cm}}{\\kern 1em}\\\\",
    "\\hline",
    "\\end{tabular}",
    sep = "\n"
  )
  mc_out <- structure(mc_tex, format = "latex", class = "knitr_kable") |>
    column_spec(1, latex_column_spec = "p{8em}")
  expect_match(
    mc_out,
    "\na & \\multicolumn{1}{>{\\centering\\arraybackslash}p{2cm}}{\\vphantom{1} \\kern 1em}\\\\\n",
    fixed = TRUE
  )
  expect_match(
    mc_out,
    "\na & \\multicolumn{1}{>{\\centering\\arraybackslash}p{2cm}}{\\kern 1em}\\\\\n",
    fixed = TRUE
  )

  lb_tex <- paste(
    "\\begin{tabular}{ll}",
    "\\hline",
    "x & y\\\\",
    "\\hline",
    "a\\\\& \\kern 1em\\\\",
    "a\\\\& \\kern 1em\\\\",
    "\\hline",
    "\\end{tabular}",
    sep = "\n"
  )
  lb_out <- structure(lb_tex, format = "latex", class = "knitr_kable") |>
    column_spec(1, latex_column_spec = "p{8em}")
  expect_match(lb_out, "\na\\\\& \\vphantom{1} \\kern 1em\\\\\n", fixed = TRUE)
})

test_that("LaTeX pack_rows and indentation match whole rows", {
  table <- kbl(data.frame(a = c("Fred", ""), b = 1, c = 4),
               format = "latex", booktabs = TRUE)
  packed <- pack_rows(table, index = c(First = 1, Second = 1))
  expect_match(
    as.character(packed),
    paste0(
      "\\hspace{1em}Fred & 1 & 4\\\\\n",
      "\\addlinespace[0.3em]\n",
      "\\multicolumn{3}{l}{\\textbf{Second}}\\\\\n",
      "\\hspace{1em} & 1 & 4\\\\\n"
    ),
    fixed = TRUE
  )

  indented <- add_indent(table, 2)
  expect_match(
    as.character(indented),
    "Fred & 1 & 4\\\\\n\\hspace{1em} & 1 & 4\\\\\n",
    fixed = TRUE
  )

  table <- kbl(data.frame(a = c("Asian", "n"), b = 0), format = "latex")
  packed <- pack_rows(table, "Group", 2, 2)
  expect_match(
    as.character(packed),
    paste0(
      "Asian & 0\\\\\n\\hline\n",
      "\\multicolumn{2}{l}{\\textbf{Group}}\\\\\n\\hline\n",
      "\\hspace{1em}n & 0\\\\\n"
    ),
    fixed = TRUE
  )
})
