#' Delete saved SEC files
#'
#' Responses from the SEC are saved, so that asking again is quick and doesn't
#' trouble the SEC. A large company's file is several megabytes. This deletes
#' them; they are downloaded again when needed.
#'
#' Only the files this package saves are deleted: companies' facts, frames and the
#' ticker list, in the folder given by the option `secCompanyFacts.cache_dir`
#' (by default, `tools::R_user_dir("secCompanyFacts", "cache")`). Files you saved
#' with [secDownload()] are left alone.
#'
#' @param older_than_days Delete only files saved more than this many days ago.
#'   `0` deletes them all.
#' @return The paths of the deleted files, invisibly.
#' @examplesIf interactive()
#' secClearCache(older_than_days = 30)
#' @export
secClearCache <- function(older_than_days = 0) {
  if (!is.numeric(older_than_days) || length(older_than_days) != 1 ||
      is.na(older_than_days) || older_than_days < 0) {
    stop("`older_than_days` must be one number, 0 or more.", call. = FALSE)
  }
  files <- list.files(cache_dir(), recursive = TRUE)
  ours <- "^(edgar/CIK[0-9]{10}[.]json|frames/[^/]+[.]json|company_tickers[.]json)$"
  files <- file.path(cache_dir(), files[grepl(ours, files)])
  info <- file.info(files)
  age <- as.numeric(difftime(Sys.time(), info$mtime, units = "days"))
  old <- older_than_days == 0 | age > older_than_days
  unlink(files[old])
  message("Deleted ", sum(old), if (sum(old) == 1) " file" else " files", " (",
          round(sum(info$size[old]) / 1e6, 1), " MB).")
  invisible(files[old])
}
