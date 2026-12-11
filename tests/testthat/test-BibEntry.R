context("BibEntry")

## unloadNamespace("RefManageR")
## library(RefManageR)

test_that("BibEntry function parses LaTeX-style name fields", {
  bib <- BibEntry(bibtype = "Article", key = "mclean2014",
              title = "An Article Title",
              editora = "Smith, Bob",
              author = "McLean, Mathew W. and Ruppert, David and Wand, Matt P.",
              journaltitle = "The Journal Title",date = "2014-02-06",
              pubstate = "forthcoming")  
  expect_equal(length(bib$author$family), 3L)
  expect_equal(length(bib$author[[3]]$given), 2L)
  expect_equal(bib$editora$given, "Bob")
})

test_that("BibEntry still works if latexToUtf8 hangs", {
  bib <- BibEntry(bibtype = "Article", key = "mclean2014",
              title = "An Article Title",
              editora = "Smith, Bob",
              author = "Abad, Mar{\\'\\i}a J. F. and Balboa, Mar{\\a'\\i}a A",
              journaltitle = "The Journal Title",date = "2014-02-06",
              pubstate = "forthcoming")
  expect_output(print(bib))
  expect_equal(length(bib$author$family), 2L)
})

test_that("Software bibtype is formatted (#97)", {
  item <- list(bibtype = "Software",
               title = "RefManageR", year = "2017",
               url = "https://github.com/ropensci/RefManageR",
               key = "McLean2017")
  bib <- as.BibEntry(item)
  out <- capture.output(print(bib))
  expect_false(any(grepl("not implemented", out, fixed = TRUE)))
  expect_true(any(grepl("RefManageR", out, fixed = TRUE)))

  bib <- BibEntry(bibtype = "Software", key = "pkg2020",
                  author = "Doe, Jane", title = "A Package",
                  version = "1.2.3", year = "2020",
                  url = "https://example.org/pkg")
  out <- capture.output(print(bib))
  expect_false(any(grepl("not implemented", out, fixed = TRUE)))
  expect_true(any(grepl("Version 1.2.3", out, fixed = TRUE)))
})
