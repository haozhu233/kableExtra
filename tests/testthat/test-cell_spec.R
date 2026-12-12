test_that("HTML cell alignment applies across the cell", {
  values <- cell_spec(
    c("A", "B"), "html",
    align = c("c", "left", "r", "center"),
    color = c("red", "blue", "green"), background = "lightblue",
    link = "https://example.com"
  )
  table <- kbl(data.frame(label = values), "html", escape = FALSE)
  table <- column_spec(table, 1, width = "7em")
  html <- xml2::read_html(as.character(table))
  wrappers <- xml2::xml_find_all(html, ".//tbody/tr/td/span")

  expect_equal(xml2::xml_attr(wrappers, "style"), paste0(
    "display: block; text-align: ", c("center", "left", "right", "center"), ";"
  ))
  expect_equal(xml2::xml_text(wrappers), c("A", "B", "A", "B"))
  links <- xml2::xml_find_all(wrappers, "./a")
  expect_equal(xml2::xml_attr(links, "href"), rep("https://example.com", 4))
  expect_true(all(grepl("background-color:", xml2::xml_attr(links, "style"))))
})
