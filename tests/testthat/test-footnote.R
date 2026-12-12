test_that("HTML footnotes span the table and align left after packing rows", {
  table <- kbl(data.frame(Name = c("A", "B"), Mean = 1:2, SD = 3:4), "html")
  table <- pack_rows(table, "Group", 1, 2)

  for (chunk in c(FALSE, TRUE)) {
    output <- footnote(
      table,
      general = c("First note.", "Second note."),
      footnote_as_chunk = chunk
    )
    cells <- xml2::xml_find_all(kable_as_xml(output), "./tfoot/tr/td")
    expected_cells <- if (chunk) 1L else 3L

    expect_identical(xml2::xml_attr(cells, "colspan"), rep("3", expected_cells))
    expect_true(all(grepl("text-align: left;", xml2::xml_attr(cells, "style"), fixed = TRUE)))
  }
})
