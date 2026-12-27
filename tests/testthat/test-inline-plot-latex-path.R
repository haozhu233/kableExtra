test_that("LaTeX: inline histograms need an image file", {
    table <- kbl(data.frame(plot = ""), format = "latex")
    image <- spec_hist(1:5, file_type = svglite::svglite)

    expect_error(column_spec(table, 1, image = image),
                 "LaTeX inline plots require an image file", fixed = TRUE)

    html <- kbl(data.frame(plot = ""), format = "html")
    expect_match(column_spec(html, 1, image = image), "<svg", fixed = TRUE)
})

test_that("LaTeX: inline histogram paths remain usable outside knitting", {
    old_format <- knitr::opts_knit$get("out.format")
    on.exit(knitr::opts_knit$set(out.format = old_format), add = TRUE)
    knitr::opts_knit$set(out.format = NULL)

    table <- kbl(data.frame(plot = c("", "")), format = "latex")
    images <- spec_hist(list(1:5, 2:6), file_type = "pdf")
    paths <- vapply(images, function(image) sub("^file:///", "", image$path), "")
    on.exit(unlink(paths), add = TRUE)

    output <- column_spec(table, 1, image = images)
    expect_false(grepl("file:///", output, fixed = TRUE))
    expect_true(all(file.exists(paths)))
    for (path in paths) {
        expect_match(output, paste0("{", path, "}"), fixed = TRUE)
    }
})
