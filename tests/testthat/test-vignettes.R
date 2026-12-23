test_that("vignettes are self-contained so R CMD build does not drop assets", {
  vignettes_dir <- testthat::test_path("..", "..", "vignettes")
  doc_dir <- system.file("doc", package = "forestly")
  htmls <- if (nzchar(doc_dir)) {
    list.files(doc_dir, pattern = "\\.html$", full.names = TRUE)
  } else {
    character()
  }

  checked <- FALSE

  if (dir.exists(vignettes_dir)) {
    skip_if_not_installed("rmarkdown")
    rmds <- list.files(vignettes_dir, pattern = "\\.Rmd$", full.names = TRUE)
    for (rmd in rmds) {
      fmt <- rmarkdown::default_output_format(rmd)
      expect_true(isTRUE(fmt$options$self_contained), info = basename(rmd))
    }
    checked <- TRUE
  }

  if (length(htmls) > 0L) {
    for (html_file in htmls) {
      html_text <- paste(readLines(html_file, warn = FALSE), collapse = "\n")
      expect_false(
        grepl('(?:src|href)="[^"]*_files/', html_text, perl = TRUE),
        info = basename(html_file)
      )
    }
    checked <- TRUE
  }

  if (!checked) {
    skip("Neither source vignettes nor built doc HTML files are available")
  }
})
