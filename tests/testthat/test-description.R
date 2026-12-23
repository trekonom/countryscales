test_that("DESCRIPTION reflects full country coverage", {
  desc_path <- system.file("DESCRIPTION", package = "countryscales")
  desc <- unname(read.dcf(desc_path)[, "Description"])

  expect_false(
    grepl("Germany, Switzerland and the United States", desc, fixed = TRUE)
  )
  expect_match(desc, "27|G20")

  pkg_rd <- testthat::test_path("..", "..", "man", "countryscales-package.Rd")
  if (file.exists(pkg_rd)) {
    rd_text <- paste(readLines(pkg_rd, warn = FALSE), collapse = "\n")
    expect_false(
      grepl("Germany, Switzerland and the United States", rd_text, fixed = TRUE)
    )
    expect_match(rd_text, "27|G20")
  }
})
