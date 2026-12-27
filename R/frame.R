#' One figure for all companies
#'
#' One kind of figure, for one year or quarter, for every company that reported
#' it under that tag. Useful for ranking companies or comparing one with the
#' rest. It takes a single request, however many companies there are.
#'
#' Periods are calendar ones. The SEC puts each company's fiscal year in the
#' calendar year it fits best, so 2025 holds Apple's year to September 2025.
#' `start` and `end` give each company's actual dates.
#'
#' For a balance, such as total assets, you get the figure at the end of the
#' year or quarter. Finding out that a tag is a balance can take a second request.
#'
#' Companies using another tag for the same thing are left out. The filers
#' include funds, subsidiaries and companies that aren't listed; to keep those
#' with a ticker symbol, match `cik` with [secTickers()].
#'
#' @section Mistakes in filings:
#' Figures are as the companies filed them, mistakes included, and the largest
#' mistakes go to the top of the list. Some companies file millions as billions,
#' for example. Check surprising figures against [secCompanyFacts()] or the
#' filing itself.
#'
#' @param tag One tag, such as `"NetIncomeLoss"`. [secFindTag()] helps you find it.
#' @param year Calendar year, such as `2025`.
#' @param quarter Calendar quarter, 1 to 4. Leave it out for the full year. Few
#'   companies report a fourth quarter by itself, so for that quarter most are
#'   missing, except for balances.
#' @param unit The unit, such as `"USD"`, `"shares"` or `"USD/shares"`.
#' @param taxonomy `"us-gaap"`, or `"ifrs-full"` for companies using
#'   international standards, or `"dei"`.
#' @inheritParams secCompanyFacts
#' @return A tibble with one row per company, largest value first: `cik`,
#'   `entity`, `location` (such as `"US-CA"`, often missing), `start` and `end` (`start` is `NA`
#'   for a balance), `value`, `unit`, `tag` and `accn` (the filing it came from).
#' @examplesIf interactive() && nzchar(Sys.getenv("SEC_USER_AGENT"))
#' secFrame("NetIncomeLoss", 2025)
#' secFrame("Assets", 2025, quarter = 2)
#' secFrame("EarningsPerShareDiluted", 2025, unit = "USD/shares")
#' @export
secFrame <- function(tag, year, quarter = NULL, unit = "USD",
                     taxonomy = "us-gaap", max_age_days = 1) {
  one_name <- function(x) {
    is.character(x) && length(x) == 1 && grepl("^[A-Za-z][A-Za-z0-9/-]*$", x)
  }
  if (!one_name(tag)) stop("`tag` must be one tag name, as text.", call. = FALSE)
  if (!one_name(unit)) stop("`unit` must be one unit, such as \"USD\".", call. = FALSE)
  if (!one_name(taxonomy)) stop("`taxonomy` must be one name.", call. = FALSE)
  if (!is.numeric(year) || length(year) != 1 || !year %in% 1990:2100) {
    stop("`year` must be one year, such as 2025.", call. = FALSE)
  }
  if (!is.null(quarter) && !(length(quarter) == 1 && quarter %in% 1:4)) {
    stop("`quarter` must be 1, 2, 3 or 4.", call. = FALSE)
  }

  # The SEC's names for a period, and for a balance at the end of it.
  period <- paste0("CY", year, if (!is.null(quarter)) paste0("Q", quarter))
  balance <- paste0("CY", year, "Q", if (is.null(quarter)) 4 else quarter, "I")
  names <- c(period, balance)
  path <- paste(taxonomy, tag, gsub("/", "-per-", unit, fixed = TRUE), sep = "/")
  files <- file.path(cache_dir(), "frames",
                     paste0(gsub("/", "_", path, fixed = TRUE), "_", names, ".json"))
  urls <- sprintf("https://data.sec.gov/api/xbrl/frames/%s/%s.json", path, names)

  # A tag has one kind or the other. A saved copy shows which.
  for (i in order(!file.exists(files))) {
    frame <- tryCatch(sec_json(urls[i], files[i], max_age_days, not_found = "none"),
                      sec_not_found = function(e) NULL)
    if (!is.null(frame)) return(flatten_frame(frame, tag, unit))
  }
  stop("The SEC has no figures tagged ", tag, " in ", unit, " for ", year,
       if (!is.null(quarter)) paste0(" quarter ", quarter),
       ". Check the tag's spelling, capitals included, and the unit.", call. = FALSE)
}

flatten_frame <- function(frame, tag, unit) {
  d <- frame$data
  n <- if (is.data.frame(d)) nrow(d) else 0L
  text <- function(name) {
    if (is.null(d[[name]])) rep(NA_character_, n) else as.character(d[[name]])
  }
  x <- tibble::tibble(
    cik = vapply(if (n) d$cik else numeric(), format_cik, character(1)),
    entity = text("entityName"),
    # The SEC writes "-" where it has no location.
    location = ifelse(text("loc") %in% "-", NA_character_, text("loc")),
    start = as.Date(text("start"), format = "%Y-%m-%d"),
    end = as.Date(text("end"), format = "%Y-%m-%d"),
    value = if (n) as.numeric(d$val) else numeric(),
    unit = rep(unit, n),
    tag = rep(tag, n),
    accn = text("accn")
  )
  x[order(-x$value), ]
}
