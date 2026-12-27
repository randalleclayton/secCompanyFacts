test_that("only the package's own files are deleted, by age", {
  dir <- withr::local_tempdir()
  withr::local_options(secCompanyFacts.cache_dir = dir)
  ours <- c("company_tickers.json", "edgar/CIK0000000001.json", "frames/a.json")
  others <- c("notes.txt", "edgar/list.json", "edgar/old/CIK0000000001.json")
  for (f in c(ours, others)) {
    dir.create(dirname(file.path(dir, f)), recursive = TRUE, showWarnings = FALSE)
    writeLines("{}", file.path(dir, f))
  }
  Sys.setFileTime(file.path(dir, ours[2]), Sys.time() - 40 * 86400)

  expect_message(gone <- secClearCache(30), "Deleted 1 file ")
  expect_equal(basename(gone), "CIK0000000001.json")
  expect_message(secClearCache(), "Deleted 2 files")
  expect_setequal(list.files(dir, recursive = TRUE), others)
  expect_message(secClearCache(), "Deleted 0 files")
  expect_error(secClearCache(-1), "0 or more")
})
