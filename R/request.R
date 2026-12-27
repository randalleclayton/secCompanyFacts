# Requests to the SEC -----------------------------------------------------
#
# The SEC asks automated users to say who they are and to stay under 10
# requests a second (https://www.sec.gov/os/accessing-edgar-data). Here:
# - each request carries SEC_USER_AGENT;
# - requests are at least 5 seconds apart (option secCompanyFacts.wait);
# - responses are saved, and reused while fresh;
# - after a refusal (HTTP 403 or 429) no more are sent for 10 minutes.

state <- new.env(parent = emptyenv())
state$last_request <- 0
state$refused_at <- -Inf

now <- function() as.numeric(Sys.time())

# Where responses are saved (option secCompanyFacts.cache_dir).
cache_dir <- function() {
  getOption("secCompanyFacts.cache_dir",
            tools::R_user_dir("secCompanyFacts", "cache"))
}

user_agent <- function() {
  ua <- Sys.getenv("SEC_USER_AGENT")
  if (!nzchar(ua)) {
    stop("The SEC asks who is downloading. Add a line like\n",
         "  SEC_USER_AGENT=\"Your Name you@example.com\"\n",
         "to ~/.Renviron, then restart R.", call. = FALSE)
  }
  ua
}

refused <- function(message) {
  stop(structure(class = c("sec_refused", "error", "condition"),
                 list(message = message, call = NULL)))
}

# Send one request; returns the response body as raw bytes.
sec_download <- function(url, not_found = NULL) {
  ua <- user_agent()
  if (now() - state$refused_at < 600) {
    refused(paste("The SEC refused a request in the last 10 minutes, so no",
                  "more are being sent yet. Saved data still works."))
  }
  wait <- getOption("secCompanyFacts.wait", 5)
  if (!is.numeric(wait) || length(wait) != 1 || is.na(wait) || wait < 0.1) {
    stop("Option secCompanyFacts.wait must be 0.1 seconds or more.", call. = FALSE)
  }
  Sys.sleep(max(0, state$last_request + wait - now()))
  on.exit(state$last_request <- now())

  resp <- httr2::request(url) |>
    httr2::req_user_agent(ua) |>
    httr2::req_retry(
      max_tries = 3,
      is_transient = function(r) httr2::resp_status(r) %in% c(500, 502, 503, 504),
      backoff = function(attempt) 5 * 2^attempt
    ) |>
    httr2::req_error(is_error = function(r) FALSE) |>
    httr2::req_perform()

  status <- httr2::resp_status(resp)
  if (status %in% c(403, 429)) {
    state$refused_at <- now()
    refused(paste0("The SEC refused the request (HTTP ", status, "). Check ",
                   "SEC_USER_AGENT, and wait at least 10 minutes."))
  }
  if (status == 404 && !is.null(not_found)) {
    stop(structure(class = c("sec_not_found", "error", "condition"),
                   list(message = not_found, call = NULL)))
  }
  if (status >= 400) {
    stop("SEC request failed (HTTP ", status, "): ", url, call. = FALSE)
  }
  httr2::resp_body_raw(resp)
}

#' Download any file from the SEC
#'
#' For SEC data the other functions don't cover, such as a company's list of
#' filings or a filing itself. It follows the same manners as the rest of the
#' package: it says who you are, waits between requests, stops for 10 minutes if
#' the SEC refuses one, and doesn't download again what is already saved.
#'
#' If a download fails and there is an older copy, that is kept, with a warning
#' of class `"sec_saved_copy"`. A refusal by the SEC has class `"sec_refused"` as
#' well, whether it ends as that warning or as an error.
#'
#' @param url An address at sec.gov.
#' @param file Where to save it. Folders are created as needed. A file ending in
#'   `.json` is saved only if it is valid JSON.
#' @inheritParams secCompanyFacts
#' @return The path of the file, invisibly.
#' @examplesIf interactive() && nzchar(Sys.getenv("SEC_USER_AGENT"))
#' # Apple's list of filings
#' f <- secDownload("https://data.sec.gov/submissions/CIK0000320193.json",
#'                  tempfile(fileext = ".json"))
#' filings <- jsonlite::fromJSON(f)
#' @export
secDownload <- function(url, file, max_age_days = 1) {
  if (!grepl("^https://([a-z]+\\.)?sec\\.gov/", url)) {
    stop("`url` must be an https address at sec.gov.", call. = FALSE)
  }
  save_file(url, file, max_age_days)
  invisible(file)
}

# Download `url` to `file`, unless the saved copy is fresh.
save_file <- function(url, file, max_age_days, not_found = NULL) {
  saved <- file.exists(file)
  if (saved) {
    age <- as.numeric(difftime(Sys.time(), file.mtime(file), units = "days"))
    if (max_age_days > 0 && age <= max_age_days) return()
  }
  tryCatch({
    body <- sec_download(url, not_found)
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
    # Saved under the real name only once it is known to be whole.
    part <- paste0(file, ".part")
    on.exit(unlink(part), add = TRUE)
    writeBin(body, part)
    if (grepl("\\.json$", file)) {
      tryCatch(read_json(part), error = function(e) {
        stop("The SEC's reply wasn't valid JSON: ", url, call. = FALSE)
      })
    }
    file.rename(part, file)
  }, error = function(e) {
    if (!saved) stop(e)
    warning(structure(
      class = c(intersect(class(e), "sec_refused"), "sec_saved_copy", "warning", "condition"),
      list(message = paste0("Using the copy saved ", format(file.mtime(file), "%Y-%m-%d"),
                            ": ", conditionMessage(e)), call = NULL)))
  })
}

read_json <- function(file) jsonlite::fromJSON(file, simplifyVector = TRUE)

# JSON from the SEC, or from the saved copy while it is fresh.
sec_json <- function(url, file, max_age_days, not_found = NULL) {
  save_file(url, file, max_age_days, not_found)
  read_json(file)
}
