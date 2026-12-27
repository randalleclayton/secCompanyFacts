#' One figure per quarter
#'
#' Boils the output of [secCompanyFacts()] down to one row per quarter for one
#' kind of figure, working out the quarters that aren't reported separately.
#'
#' Companies rarely report the fourth quarter by itself: it is the full year
#' less the first nine months. Cash flow figures are reported only for the year
#' to date, so their second and third quarters need subtracting too. These rows
#' have `derived` set to `TRUE`. A reported figure is always used if there is one.
#'
#' Where several filings give the same quarter, the latest is used. A derived
#' quarter uses two totals filed close together, so that both are on the same
#' basis. After a revision, four quarters may not add up to the year in
#' [secAnnual()], as older quarters aren't always revised with it.
#'
#' A quarter is 75 to 120 days, which allows for companies with quarters of 12
#' and 16 weeks. A balance, such as total assets, must fall on the last day of
#' a quarter. As in [secAnnual()], `end` is the date the company uses most, so
#' that different figures can be joined by `cik` and `end`.
#'
#' @section Figures that can't be derived:
#' Per-share figures, averages and ratios can't be subtracted, so their fourth
#' quarters are missing unless the company reported them; you get a message.
#' Quarters are also missing if a company changed tags partway through a year.
#' Check `end` for gaps before adding up four rows.
#'
#' @inheritSection secAnnual Stock splits
#' @inheritParams secAnnual
#' @return A tibble with one row per company and quarter, oldest first: `cik`,
#'   `entity`, `start` and `end` (the first and last day of the quarter; `start`
#'   is `NA` for a balance), `value`, `unit`, `tag`, `derived`, `form`, `filed`
#'   and `accn` (the filing the figure came from; for a derived one, the filing
#'   with the longer period).
#' @examples
#' \dontrun{
#' apple <- secCompanyFacts("AAPL")
#' secQuarterly(apple, "NetIncomeLoss")
#' secQuarterly(apple, "NetCashProvidedByUsedInOperatingActivities")
#' }
#' @export
secQuarterly <- function(facts, tag, unit = NULL) {
  needed <- c("cik", "entity", "tag", "unit", "start", "end", "value", "form",
              "filed", "accn")
  check_facts(facts, needed)
  if (!is.character(tag) || !length(tag) || anyNA(tag)) {
    stop("`tag` must be one or more tag names, as text.", call. = FALSE)
  }
  if (!any(facts$tag %in% tag)) stop(unknown_tag(tag, facts$tag), call. = FALSE)

  x <- facts[facts$form %in% c(quarterly_forms, annual_forms), needed]
  days <- as.numeric(x$end - x$start)
  is_period <- !is.na(days) & days >= 75 & days <= 380
  periods <- x[is_period, ]
  x <- x[x$tag %in% tag &
           (is_period | (is.na(x$start) & on_period_end(x, is_period))), ]
  x <- choose_unit(x, unit)

  days <- as.numeric(x$end - x$start)
  reported <- x[is.na(days) | days <= 120, ]
  reported$derived <- rep(FALSE, nrow(reported))
  adds_up <- !grepl("/", x$unit, fixed = TRUE) & x$unit != "pure" &
    !grepl("average", x$tag, ignore.case = TRUE)
  if (any(!adds_up & !is.na(days) & days > 120)) {
    message("Per-share figures, averages and ratios can't be worked out by ",
            "subtraction, so quarters not reported separately are left out.")
  }
  x <- rbind(reported, subtract_periods(x[adds_up & !is.na(days), ]))

  # Best row first within each quarter: preferred tag, reported before derived,
  # latest filing, then the length nearest to 13 weeks.
  quarter <- same_day_groups(x$cik, x$end)
  off <- abs(as.numeric(x$end - x$start) - 91)
  best <- order(quarter, match(x$tag, tag), x$derived, -as.numeric(x$filed), off,
                x$accn, method = "radix")
  x <- x[best[!duplicated(quarter[best])], ]
  x$end <- usual_end(x, periods)
  warn_overlap(x, 75, "a quarter")
  x[c("cik", "entity", "start", "end", "value", "unit", "tag", "derived", "form",
      "filed", "accn")]
}

quarterly_forms <- c("10-Q", "10-Q/A", "10-QT", "10-QT/A", "10-KT", "10-KT/A")

# Quarters worked out as one total less a shorter one from the same start:
# 12 months less 9, 9 less 6, 6 less 3.
subtract_periods <- function(x) {
  x$from <- same_day_groups(x$cik, x$start)
  short <- x[c("cik", "tag", "unit", "from", "end", "value", "filed")]
  names(short)[5:7] <- c("short_end", "short_value", "short_filed")
  p <- merge(as.data.frame(x), as.data.frame(short),
             by = c("cik", "tag", "unit", "from"))
  gap <- as.numeric(p$end - p$short_end)
  p <- p[gap >= 75 & gap <= 120, ]

  # Companies revise past figures, so the two totals should come from filings
  # close together: the latest shorter total that has a longer one filed after
  # it, and the first such longer one.
  after <- p$filed >= p$short_filed
  filed <- as.numeric(p$filed)
  p <- p[order(p$cik, p$tag, p$unit, p$from, p$end, !after,
               -as.numeric(p$short_filed), ifelse(after, filed, -filed), p$accn,
               method = "radix"), ]
  p <- p[!duplicated(p[c("cik", "tag", "unit", "from", "end")]), ]
  p$value <- p$value - p$short_value
  p$start <- p$short_end + 1
  p$derived <- rep(TRUE, nrow(p))
  tibble::as_tibble(p[c("cik", "entity", "tag", "unit", "start", "end", "value",
                        "form", "filed", "accn", "derived")])
}
