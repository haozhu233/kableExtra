test_that("HTML: insert a single inline pointrange in a one-row table", {
    plot <- spec_pointrange(1.2, 0.2, 1.5, file_type = svglite::svglite, dir = tempdir())
    table <- kbl(data.frame(item = "a", plot = ""), format = "html")
    output <- column_spec(table, 2, image = plot)
    expect_identical(as.character(output),
                     as.character(column_spec(table, 2, image = list(plot))))
    expect_match(output, "<svg", fixed = TRUE)
})

test_that("LaTeX: keep dimensions for a single inline image", {
    image <- spec_image("fixture.png", width = 100, height = 200, res = 100)
    table <- kbl(data.frame(item = "a", image = ""), format = "latex")
    output <- column_spec(table, 2, image = image)
    expect_identical(as.character(output),
                     as.character(column_spec(table, 2, image = list(image))))
    expect_match(output, "\\includegraphics[width=1in, height=2in]{fixture.png}",
                 fixed = TRUE)
})

test_that("HTML column links preserve all URL query parameters", {
    url <- "https://example.org/search?q=ggplot&newwindow=1&hl=en"
    table <- kable_paper(kbl(data.frame(Label = "Search"), format = "html"), "striped")

    output <- as.character(column_spec(table, 1, link = url, color = "red"))
    node <- xml2::xml_find_first(xml2::read_html(output), "//tbody/tr/td/a")

    expect_identical(xml2::xml_attr(node, "href"), url)
    expect_identical(trimws(xml2::xml_text(node)), "Search")
    expect_match(xml2::xml_attr(node, "style"), "color: red", fixed = TRUE)
    expect_match(output, "q=ggplot&amp;newwindow=1&amp;hl=en", fixed = TRUE)
})

test_that("HTML column links accept already escaped URL parameters", {
    url <- "https://example.org/search?q=ggplot&hl=en"
    links <- c(
        url,
        gsub("&", "&amp;", url, fixed = TRUE),
        gsub("&", "&#38;", url, fixed = TRUE),
        gsub("&", "&#x26;", url, fixed = TRUE)
    )
    table <- kbl(data.frame(Label = rep("Search & guidance", length(links))), format = "html")

    output <- as.character(column_spec(table, 1, link = links))
    nodes <- xml2::xml_find_all(xml2::read_html(output), "//tbody/tr/td/a")

    expect_identical(xml2::xml_attr(nodes, "href"), rep(url, length(links)))
    expect_identical(trimws(xml2::xml_text(nodes)), rep("Search & guidance", length(links)))
})


# TODO: use system.file() instead of here::here()
test_that("Rmarkdown  compilation", {
    tmp <- tempfile(fileext = ".Rmd")
    file.copy(here::here("inst/rmarkdown/test_column_spec.Rmd"), tmp)
    compile <- try(rmarkdown::render(tmp, quiet = TRUE), silent = TRUE)
    expect_false(inherits(compile, "try-error"))
})


test_that("Rmarkdown example from inst/", {
    df <- data.frame(a = 1:4, b = 4:7)
    expect_snapshot(
        kbl(df, format = "latex") |>
            column_spec(2,
                bold = TRUE,
                monospace = TRUE,
                underline = TRUE,
                italic = TRUE,
                color = "red",
                background = "#FFFF00",
                width = "3in",
                border_right = TRUE
            )
    )

    dt <- mtcars[1:5, 1:6]
    expect_snapshot(
        kbl(dt, format = "latex", booktabs = TRUE) %>%
            kable_styling(full_width = TRUE) %>%
            column_spec(1, width = "8cm")
    )
})

test_that("LaTeX image dimensions use a period decimal mark", {
    df <- data.frame(item = c("a", "b"), image = "")
    table <- kbl(df, format = "latex", booktabs = TRUE)
    images <- spec_image(rep("fixture.png", 2), width = 50, height = 60, res = 300)
    render_image <- function(decimal_mark) {
        previous <- options(OutDec = decimal_mark)
        on.exit(options(previous), add = TRUE)
        as.character(column_spec(table, 2, image = images))
    }

    comma <- render_image(",")
    expect_identical(comma, render_image("."))
    expect_match(comma, "\\includegraphics[width=0.17in, height=0.2in]{fixture.png}",
                 fixed = TRUE)
})

latex_cell_with_width <- function(cell, ...) {
    table <- kbl(data.frame(x = "k", y = cell), format = "latex",
                 escape = FALSE)
    output <- column_spec(table, 2, width = "5em", ...)
    row <- grep("^k &", strsplit(output, "\n")[[1]], value = TRUE)
    sub("\\\\\\\\$", "", sub("^k & ", "", row))
}

test_that("LaTeX: width replaces makecell and keeps its content", {
    cases <- c(
        "\\makecell[l]{a\\\\b}" = "a\\newline b",
        "\\makecell[c]{a\\\\b}" = "a\\newline b",
        "\\makecell[r]{a\\\\b}" = "a\\newline b",
        "\\makecell[l]{\\textbf{a}\\\\{b}}" = "\\textbf{a}\\newline {b}",
        "\\makecell[l]{\\{a\\\\b}" = "\\{a\\newline b",
        "\\makecell[l]{$x^2$ (a.b)\\\\c|d*}" = "$x^2$ (a.b)\\newline c|d*",
        "x \\makecell[l]{a\\\\b}" = "x a\\newline b",
        "\\makecell[l]{a\\\\b} \\textit{y}" = "a\\newline b \\textit{y}",
        "\\textbf{\\makecell[l]{a\\\\b}}" = "\\textbf{a\\newline b}",
        "\\makecell[l]{a\\\\b} \\makecell[c]{c\\\\d}" =
            "a\\newline b c\\newline d",
        "p\\\\q \\makecell[l]{a}" = "p\\\\q a"
    )
    for (cell in names(cases)) {
        expect_identical(latex_cell_with_width(cell), cases[[cell]])
    }
    expect_identical(latex_cell_with_width(linebreak("a\nb")), "a\\newline b")
})

test_that("LaTeX: width keeps other uses of makecell as written", {
    cells <- c(
        "\\makecell{a\\\\b}",
        "\\makecell{\\textbf{a\\\\b}}",
        "\\makecell*[l]{a\\\\b}",
        "\\makecell[tl]{a\\\\b}",
        "\\makecell[l]{a\\\\b"
    )
    for (cell in cells) {
        expect_identical(latex_cell_with_width(cell), cell)
    }
})

test_that("LaTeX: width and text styles keep the brackets of makecell cells", {
    style <- function(x) {
        paste0("\\cellcolor{yellow}{\\textcolor{red}{\\ttfamily{\\em{",
               "\\textbf{", x, "}}}}}")
    }
    cases <- c(
        "\\makecell{a\\\\b}" = "\\makecell{a\\\\b}",
        "\\makecell[l]{a\\\\b} y" = "a\\newline b y"
    )
    for (cell in names(cases)) {
        output <- latex_cell_with_width(
            cell, bold = TRUE, italic = TRUE, monospace = TRUE,
            color = "red", background = "yellow")
        expect_identical(output, style(cases[[cell]]))
    }
})

test_that("LaTeX: rows with a link or an image can still be styled", {
    table <- kbl(data.frame(x = "a", y = "b"), format = "latex")

    url <- "https://example.org/~me/a_b?q=f(x)+y"
    output <- table |>
        column_spec(1, link = url) |>
        column_spec(2, bold = TRUE)
    expect_match(output, paste0("\\href{", url, "}{a} & \\textbf{b}"),
                 fixed = TRUE)

    path <- "plots (1)/a+b.png"
    for (image in list(path, spec_image(path, width = 100, height = 100))) {
        output <- table |>
            column_spec(1, image = image) |>
            column_spec(2, bold = TRUE)
        expect_match(output, paste0("{", path, "} & \\textbf{b}"), fixed = TRUE)
    }
})
