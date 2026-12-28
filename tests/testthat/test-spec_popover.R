test_that("popover delays work in both cell and column markup", {
  table <- kbl(data.frame(value = c("one", "two")), format = "html")

  for (delay in list(350, list(show = 250, hide = 500))) {
    expected <- if (is.list(delay)) {
      '{"show":250,"hide":500}'
    } else {
      '{"show":350,"hide":350}'
    }

    popover <- spec_popover("More information", delay = delay)
    cell <- xml2::read_html(cell_spec("example", "html", popover = popover))
    column <- xml2::read_html(as.character(column_spec(table, 1, popover = popover)))

    expect_identical(attr(popover, "list")[["data-delay"]], expected)
    expect_identical(xml2::xml_attr(xml2::xml_find_first(cell, "//span"), "data-delay"), expected)
    expect_identical(xml2::xml_attr(xml2::xml_find_all(column, "//td"), "data-delay"), rep(expected, 2))
  }
})

test_that("column popovers keep each row's content", {
  table <- kbl(data.frame(value = c("one", "two")), format = "html")
  content <- c("First detail", "Second detail")
  popover <- spec_popover(content, title = "Details", delay = 350)
  output <- column_spec(table, 1, popover = popover)
  cells <- xml2::xml_find_all(xml2::read_html(as.character(output)), "//td")

  expect_identical(xml2::xml_attr(cells, "data-content"), content)
  expect_identical(xml2::xml_attr(cells, "title"), rep("Details", 2))
})

test_that("popover delays preserve defaults and validate their input", {
  popover <- spec_popover("More information")
  expect_identical(popover, spec_popover("More information", delay = NULL))
  expect_null(attr(popover, "list")[["data-delay"]])
  expect_identical(
    attr(spec_popover("More information", delay = list(hide = 0)), "list")[["data-delay"]],
    '{"hide":0}'
  )

  for (invalid in list(-1, Inf, "500", c(200, 400), list(250), list(open = 250),
                       list(show = 250, show = 500))) {
    expect_error(spec_popover("More information", delay = invalid), "delay")
  }
})

test_that("popover delays are encoded with a JSON decimal point", {
  old <- options(OutDec = ",")
  on.exit(options(old), add = TRUE)

  popover <- spec_popover("More information", delay = list(show = 250.25))
  expect_identical(attr(popover, "list")[["data-delay"]], '{"show":250.25}')
})
