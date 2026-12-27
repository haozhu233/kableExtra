# TODO: use system.file() instead of here::here()
test_that("Rmarkdown  compilation", {
    tmp <- tempfile(fileext = ".Rmd")
    file.copy(here::here("inst/rmarkdown/test_row_spec.Rmd"), tmp)
    compile <- try(rmarkdown::render(tmp, quiet = TRUE), silent = TRUE)
    expect_false(inherits(compile, "try-error"))
})


test_that("LaTeX: basic argument tests", {
    df <- data.frame(1:4, 4:7)

    expect_snapshot(
        kbl(df, format = "latex") |>
            row_spec(3,
                bold = TRUE,
                monospace = TRUE,
                underline = TRUE,
                italic = TRUE
            )
    )

    expect_snapshot(
        kbl(df, format = "latex") |>
            row_spec(3, angle = 45)
    )

    expect_snapshot(
        kbl(df, format = "latex") |>
            row_spec(3, font_size = 10)
    )

    expect_snapshot(
        kbl(df, format = "latex") |>
            row_spec(3, color = "blue", background = "pink")
    )

    expect_snapshot(
        kbl(df, format = "latex", booktabs = TRUE) |>
            kable_classic() |>
            row_spec(3, hline_after = TRUE)
    )

    df <- data.frame(a = c("ab", "abc"), b = c("abcd", "abcde"))
    expect_snapshot(
        kbl(df, format = "latex") |>
            row_spec(1, align = "r") |>
            row_spec(2, align = "c")
    )
})


test_that("issue #582: RMD kable styling repeates rows when rendering striped table to LaTeX in some data combination", {
    dfWithDot <- data.frame(
        A = c("A1", "A2", "A."),
        B1 = c("A1B1", "A2B1", "A.B1"),
        B2 = c("A1B2", "A2B2", "A.B2"),
        B3 = c("A1B3", "A2B3", "A.B3"),
        B. = c("A1B.", "A2B.", "A.B."))
    expect_snapshot(
        kbl(dfWithDot, format = "latex") |>
            kable_styling(latex_options = "striped")
    )
})


test_that("LaTeX: match the whole row when the last cell is empty", {
    df <- data.frame(x = c("a", "b", "b", "c"), y = c("", "extra", "", ""))

    for (booktabs in c(FALSE, TRUE)) {
        for (longtable in c(FALSE, TRUE)) {
            table <- kbl(df, format = "latex", booktabs = booktabs, longtable = longtable)
            for (hline_after in c(FALSE, TRUE)) {
                output <- row_spec(table, 3, bold = TRUE, hline_after = hline_after)
                expect_match(output, "\nb & extra\\\\\n", fixed = TRUE)
                expect_match(output, "\n\\textbf{b} & \\textbf{}\\\\\n", fixed = TRUE)
            }
        }
    }

    striped <- kbl(df, format = "latex") |>
        kable_styling(latex_options = "striped")
    expect_match(striped, "\nb & extra\\\\\n", fixed = TRUE)
    expect_match(striped, "\n\\cellcolor{gray!10}{b} & \\cellcolor{gray!10}{}\\\\\n",
                 fixed = TRUE)
})

test_that("LaTeX: disambiguate duplicates without styling a longer row", {
    df <- data.frame(x = c("ab", "b", "b"), y = "same")
    output <- kbl(df, format = "latex") |>
        row_spec(2, bold = TRUE)
    expect_match(output, "\nab & same\\\\\n", fixed = TRUE)
    expect_match(output, "\n\\textbf{b} & ", fixed = TRUE)
    expect_match(output, "\nb & same\\\\\n", fixed = TRUE)
})

test_that("LaTeX: match raw backslashes and brackets as row content", {
    df <- data.frame(x = c("plain", "\\E["), y = "raw")
    output <- kbl(df, format = "latex", escape = FALSE) |>
        row_spec(2, bold = TRUE)
    expect_match(output, "\n\\textbf{\\E[} & \\textbf{raw}\\\\\n", fixed = TRUE)
})

test_that("LaTeX: handle spacing and star modifiers on backslash terminators", {
    tex <- paste(
        "\\begin{tabular}{ll}",
        "\\hline",
        "x & y\\\\",
        "\\hline",
        "a & \\\\[6pt]",
        "b & extra\\\\*",
        "b & \\\\*[4pt]",
        "c & \\\\[2pt]",
        "\\hline",
        "\\end{tabular}",
        sep = "\n"
    )
    table <- structure(tex, format = "latex", class = "knitr_kable")

    output <- row_spec(table, 3, bold = TRUE)
    expect_match(output, "\nb & extra\\\\*\n", fixed = TRUE)
    expect_match(output, "\n\\textbf{b} & \\textbf{}\\\\*[4pt]\n", fixed = TRUE)
    expect_match(output, "\nc & \\\\[2pt]\n", fixed = TRUE)

    with_rule <- row_spec(table, 1, bold = TRUE, hline_after = TRUE)
    expect_match(
        with_rule,
        "\n\\textbf{a} & \\textbf{}\\\\[6pt]\n\\hline\n",
        fixed = TRUE
    )

    dup_tex <- paste(
        "\\begin{tabular}{ll}",
        "\\hline",
        "x & y\\\\",
        "\\hline",
        "b & same\\\\*",
        "b & same\\\\*[4pt]",
        "\\hline",
        "\\end{tabular}",
        sep = "\n"
    )
    dup_table <- structure(dup_tex, format = "latex", class = "knitr_kable")
    dup_output <- row_spec(dup_table, 2, bold = TRUE)
    expect_match(dup_output, "\nb & \\vphantom{1} same\\\\*\n", fixed = TRUE)
    expect_match(dup_output, "\n\\textbf{b} & \\textbf{same}\\\\*[4pt]\n", fixed = TRUE)

    lt_df <- data.frame(x = c("a", "b"), y = c("extra", ""))
    lt_repeat <- kbl(lt_df, format = "latex", booktabs = TRUE, longtable = TRUE) |>
        kable_styling(latex_options = "repeat_header") |>
        row_spec(2, bold = TRUE, hline_after = TRUE)
    expect_match(
        lt_repeat,
        "\n\\textbf{b} & \\textbf{}\\\\*\n\\midrule\n",
        fixed = TRUE
    )
})

test_that("LaTeX: handle \\tabularnewline and \\tabularnewline* terminators", {
    tex <- paste(
        "\\begin{tabular}{ll}",
        "\\toprule",
        "x & y\\tabularnewline",
        "\\midrule",
        "a & \\tabularnewline[6pt]",
        "b & extra\\tabularnewline*",
        "b & \\tabularnewline*[4pt]",
        "b & same\\tabularnewline",
        "b & same\\tabularnewline*[2pt]",
        "\\bottomrule",
        "\\end{tabular}",
        sep = "\n"
    )
    table <- structure(tex, format = "latex", class = "knitr_kable")

    output <- row_spec(table, 3, bold = TRUE, hline_after = TRUE)
    expect_match(output, "\nb & extra\\tabularnewline*\n", fixed = TRUE)
    expect_match(
        output,
        "\n\\textbf{b} & \\textbf{}\\tabularnewline*[4pt]\n\\midrule\n",
        fixed = TRUE
    )

    dup_output <- row_spec(table, 5, bold = TRUE)
    expect_match(dup_output, "\nb & \\vphantom{1} same\\tabularnewline\n", fixed = TRUE)
    expect_match(
        dup_output,
        "\n\\textbf{b} & \\textbf{same}\\tabularnewline*[2pt]\n",
        fixed = TRUE
    )
})

test_that("LaTeX: handle trailing horizontal rules after row terminators", {
    tex <- paste(
        "\\begin{tabular}{ll}",
        "\\toprule",
        "x & y\\\\\\midrule",
        "a & 1\\\\ \\hline",
        "b & same\\tabularnewline\\hline",
        "b & same\\\\\\bottomrule[2pt]",
        "\\end{tabular}",
        sep = "\n"
    )
    table <- structure(tex, format = "latex", class = "knitr_kable")

    styled_header <- row_spec(table, 0, bold = TRUE)
    expect_match(
        styled_header,
        "\n\\textbf{x} & \\textbf{y}\\\\\\midrule\n",
        fixed = TRUE
    )

    styled_last <- row_spec(table, 3, bold = TRUE)
    expect_match(styled_last, "\na & 1\\\\ \\hline\n", fixed = TRUE)
    expect_match(
        styled_last,
        "\nb & \\vphantom{1} same\\tabularnewline\\hline\n",
        fixed = TRUE
    )
    expect_match(
        styled_last,
        "\n\\textbf{b} & \\textbf{same}\\\\\\bottomrule[2pt]\n",
        fixed = TRUE
    )

    with_hline <- row_spec(table, 1, bold = TRUE, hline_after = TRUE)
    expect_match(
        with_hline,
        "\n\\textbf{a} & \\textbf{1}\\\\\n\\midrule\n\\hline\n",
        fixed = TRUE
    )

    cmid_tex <- paste(
        "\\begin{tabular}{ll}",
        "\\toprule",
        "x & y\\\\",
        "\\midrule",
        "a & 1\\\\\\cmidrule[1pt](lr){1-2}",
        "b & 2\\\\",
        "\\bottomrule",
        "\\end{tabular}",
        sep = "\n"
    )
    cmid_table <- structure(cmid_tex, format = "latex", class = "knitr_kable")
    cmid_out <- row_spec(cmid_table, 1, bold = TRUE)
    expect_match(
        cmid_out,
        "\n\\textbf{a} & \\textbf{1}\\\\\\cmidrule[1pt](lr){1-2}\n",
        fixed = TRUE
    )
})

test_that("LaTeX: handle missing final row terminator", {
    tex <- paste(
        "\\begin{tabular}{ll}",
        "\\toprule",
        "x & y\\\\",
        "\\midrule",
        "b & extra\\\\",
        "b & same\\\\",
        "b & same",
        "\\bottomrule",
        "\\end{tabular}",
        sep = "\n"
    )
    table <- structure(tex, format = "latex", class = "knitr_kable")

    output <- row_spec(table, 3, bold = TRUE)
    expect_match(output, "\nb & \\vphantom{1} same\\\\\n", fixed = TRUE)
    expect_match(
        output,
        "\n\\textbf{b} & \\textbf{same}\n\\bottomrule\n",
        fixed = TRUE
    )

    empty_last_tex <- paste(
        "\\begin{tabular}{ll}",
        "\\hline",
        "x & y\\\\",
        "\\hline",
        "b & extra\\\\",
        "b & ",
        "\\end{tabular}",
        sep = "\n"
    )
    empty_last_table <- structure(
        empty_last_tex,
        format = "latex",
        class = "knitr_kable"
    )
    empty_last_out <- row_spec(empty_last_table, 2, bold = TRUE)
    expect_match(empty_last_out, "\nb & extra\\\\\n", fixed = TRUE)
    expect_match(
        empty_last_out,
        "\n\\textbf{b} & \\textbf{}\n\\end{tabular}",
        fixed = TRUE
    )

    with_hline <- row_spec(empty_last_table, 2, bold = TRUE, hline_after = TRUE)
    expect_match(
        with_hline,
        "\n\\textbf{b} & \\textbf{}\\\\\n\\hline\n\\end{tabular}",
        fixed = TRUE
    )

    same_line_tex <- paste(
        "\\begin{tabular}{ll}",
        "\\toprule",
        "x & y\\\\",
        "\\midrule",
        "a & 1\\\\",
        "b & 2\\bottomrule",
        "\\end{tabular}",
        sep = "\n"
    )
    same_line_table <- structure(
        same_line_tex,
        format = "latex",
        class = "knitr_kable"
    )
    same_line_out <- row_spec(same_line_table, 2, bold = TRUE)
    expect_match(
        same_line_out,
        "\n\\textbf{b} & \\textbf{2}\\bottomrule\n\\end{tabular}",
        fixed = TRUE
    )

    same_line_hline <- row_spec(same_line_table, 2, bold = TRUE, hline_after = TRUE)
    expect_match(
        same_line_hline,
        "\n\\textbf{b} & \\textbf{2}\\\\\n\\midrule\n\\bottomrule\n\\end{tabular}",
        fixed = TRUE
    )

    one_col <- kbl(data.frame(x = c("", "b")), format = "latex", booktabs = TRUE) |>
        row_spec(1, bold = TRUE)
    expect_match(one_col, "\n\\midrule\n\\textbf{}\\\\\nb\\\\\n", fixed = TRUE)

    lt_tbl <- kbl(
        data.frame(x = c("a", "b"), y = c("1", "2")),
        format = "latex",
        booktabs = TRUE,
        longtable = TRUE
    ) |>
        footnote(general = "Note", threeparttable = TRUE)
    attr(lt_tbl, "kable_meta") <- NULL
    lt_notes <- row_spec(lt_tbl, 2, bold = TRUE)
    expect_equal(attr(lt_notes, "kable_meta")$nrow, 3L)
    expect_match(
        lt_notes,
        "\n\\textbf{b} & \\textbf{2}\\\\\n\\bottomrule\n\\insertTableNotes\n",
        fixed = TRUE
    )
})


test_that("awesome table example", {
    set.seed(1024)
    collapse_rows_dt <- data.frame(
        C1 = c(rep("a", 10), rep("b", 5)),
        C2 = c(rep("c", 7), rep("d", 3), rep("c", 2), rep("d", 3)),
        C3 = 1:15,
        C4 = sample(c(0, 1), 15, replace = TRUE))
    expect_snapshot(
        kbl(collapse_rows_dt[-1], align = "c", booktabs = T, format = "latex") %>%
            column_spec(1, bold = T, width = "5em") %>%
            row_spec(c(1:7, 11:12) - 1, extra_latex_after = "\\rowcolor{gray!6}") %>%
            collapse_rows(1, latex_hline = "none")
    )
})



test_that("Issue #576: string font_size in html", {
    expect_snapshot(
        data.frame(a = c("foo", "bar", "foo", "bar", "foo", "bar")) %>%
            kbl() %>%
            row_spec(3, font_size = "xx-large") |>
            cat()
    )
})

test_that("Issue #634: striped rows and row_spec wrap inside \\multicolumn", {
    cs_dt <- mtcars[1:4, 1:2]
    cs_dt$mpg <- cell_spec(cs_dt$mpg, format = "latex", align = "c")
    striped <- kbl(cs_dt, format = "latex", escape = FALSE) |>
        kable_styling(latex_options = "striped", stripe_color = "gray!6")
    expect_match(
        striped,
        "\\cellcolor{gray!6}{Mazda RX4} & \\multicolumn{1}{c}{\\cellcolor{gray!6}{21}} & \\cellcolor{gray!6}{6}\\\\",
        fixed = TRUE
    )
    expect_match(striped, "Mazda RX4 Wag & \\multicolumn{1}{c}{21} & 6\\\\", fixed = TRUE)

    styled_row <- kbl(cs_dt, format = "latex", escape = FALSE) |>
        row_spec(1, bold = TRUE, background = "gray!6") |>
        row_spec(2, angle = 45)
    expect_match(
        styled_row,
        "\\multicolumn{1}{c}{\\cellcolor{gray!6}{\\textbf{21}}}",
        fixed = TRUE
    )
    expect_match(styled_row, "\\multicolumn{1}{c}{\\rotatebox{45}{21}}", fixed = TRUE)

    bg_cs <- mtcars[1:2, 1:2]
    bg_cs$mpg <- cell_spec(bg_cs$mpg, format = "latex", align = "c", background = "pink")
    bg_striped <- kbl(bg_cs, format = "latex", escape = FALSE) |>
        kable_styling(latex_options = "striped")
    expect_match(
        bg_striped,
        "\\multicolumn{1}{c}{\\cellcolor{gray!10}{21}}",
        fixed = TRUE
    )

    realigned <- kbl(mtcars[1:2, 1:2], format = "latex") |>
        row_spec(1, align = "c") |>
        kable_styling(latex_options = "striped") |>
        row_spec(1, align = "r")
    expect_match(
        realigned,
        "\\multicolumn{1}{r}{\\cellcolor{gray!10}{21}}",
        fixed = TRUE
    )

    dup_dt <- mtcars[1:4, 1:2]
    dup_dt$cyl <- cell_spec(dup_dt$cyl, format = "latex", align = "c")
    dup_striped <- kbl(dup_dt, format = "latex", escape = FALSE, row.names = FALSE) |>
        kable_styling(latex_options = "striped")
    expect_match(
        dup_striped,
        "\\cellcolor{gray!10}{21.0} & \\multicolumn{1}{c}{\\cellcolor{gray!10}{\\vphantom{1} 6}}\\\\",
        fixed = TRUE
    )
    expect_match(dup_striped, "\n21.0 & \\multicolumn{1}{c}{6}\\\\", fixed = TRUE)

    dup_striped_2 <- kbl(dup_dt, format = "latex", escape = FALSE, row.names = FALSE) |>
        kable_styling(latex_options = "striped", stripe_index = 2)
    expect_match(dup_striped_2, "\n21.0 & \\multicolumn{1}{c}{\\vphantom{1} 6}\\\\", fixed = TRUE)
    expect_match(
        dup_striped_2,
        "\\cellcolor{gray!10}{21.0} & \\multicolumn{1}{c}{\\cellcolor{gray!10}{6}}\\\\",
        fixed = TRUE
    )

    one_col_dup <- data.frame(a = cell_spec(c("x", "x", "y"), format = "latex", align = "c"))
    one_col_striped <- kbl(one_col_dup, format = "latex", escape = FALSE, row.names = FALSE) |>
        kable_styling(latex_options = "striped", stripe_index = 2)
    expect_match(one_col_striped, "\n\\multicolumn{1}{c}{\\vphantom{1} x}\\\\", fixed = TRUE)
    expect_match(
        one_col_striped,
        "\n\\multicolumn{1}{c}{\\cellcolor{gray!10}{x}}\\\\",
        fixed = TRUE
    )

    span_tbl <- structure(
        paste(
            "\\begin{tabular}{lll}",
            "\\hline",
            "a & b & c\\\\",
            "\\hline",
            "x & \\multicolumn{2}{c}{wide}\\\\",
            "\\hline",
            "\\end{tabular}",
            sep = "\n"
        ),
        format = "latex",
        class = "knitr_kable"
    )
    span_realigned <- row_spec(span_tbl, 1, align = "r")
    expect_match(
        span_realigned,
        "\\multicolumn{1}{r}{x} & \\multicolumn{2}{r}{wide}\\\\",
        fixed = TRUE
    )
})