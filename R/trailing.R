#' The last twelve months
#'
#' Gives one figure per company for the twelve months to its latest quarterly
#' or annual report, so that you needn't wait for the next annual report.
#'
#' After a quarterly report, the twelve months are the last fiscal year, plus
#' this year to date, less the same part of last year. The three parts are
#' returned too, so that you can check the sum. When the latest report is an
#' annual one, the figure is simply the fiscal year's.
#'
#' Where several filings give the same part, the latest is used, except for the
#' same part of last year, which has to be on the same basis as the year. If a
#' company has restated its figures or merged since its annual report, the version
#' from before that report is used. The months left from last year are then as
#' first reported and this year's are not, so you get a warning.
#'
#' A balance, such as total assets, is the one on the last day of the latest
#' period.
#'
#' A company is left out, with a message, if its latest report has no figure
#' under the tag, or if one of the parts is missing. This happens when a company
#' changes tags or its year end, and saves you from taking an old figure for a
#' new one.
#'
#' @section Per-share figures, averages and ratios:
#' Earnings per share are added up like other figures. That is the usual way,
#' but only close to exact, as the number of shares changes during the year.
#' After a stock split, the last annual report may be on the old basis and the
#' quarterly one on the new, which makes the sum wrong. Averages, such as the
#' average number of shares, and ratios can't be added, so you get the latest
#' quarter's figure and a message.
#'
#' @inheritParams secAnnual
#' @return A tibble with one row per company: `cik`, `entity`, `start` and `end`
#'   (the first and last day covered; `start` is `NA` for a balance), `value`,
#'   `unit`, `tag`, `year`, `ytd` and `ytd_before` (the parts: the last fiscal
#'   year, this year to date, and the same part of last year; `NA` if not
#'   needed), and `form`, `filed` and `accn` (the latest report used).
#' @examplesIf interactive() && nzchar(Sys.getenv("SEC_USER_AGENT"))
#' apple <- secCompanyFacts("AAPL")
#' secTrailing(apple, "NetIncomeLoss")
#' secTrailing(apple, "StockholdersEquity")
#' @export
secTrailing <- function(facts, tag, unit = NULL) {
  needed <- c("cik", "entity", "tag", "unit", "start", "end", "value", "form",
              "filed", "accn")
  check_facts(facts, needed)
  check_tag(tag, facts$tag)

  x <- facts[facts$form %in% c(quarterly_forms, annual_forms), needed]
  x$days <- as.numeric(x$end - x$start)
  is_period <- !is.na(x$days) & x$days >= 75 & x$days <= 380
  wanted <- x$tag %in% tag &
    (is_period | (is.na(x$start) & on_period_end(x, is_period)))
  # Dates of the periods covered, from all of the company's figures
  periods <- x[is_period & x$filed >= x$end, c("cik", "end", "days", "form")]
  x <- choose_unit(one_kind(x[wanted, ]), unit)

  companies <- unique(facts[c("cik", "entity")])
  companies <- companies[!duplicated(companies$cik), ]
  rows <- lapply(companies$cik, function(cik) {
    mine <- x[x$cik == cik, ]
    last <- latest_ends(periods[periods$cik == cik, ])
    for (t in tag) {
      row <- trailing_row(mine[mine$tag == t, ], last$period, last$year)
      if (!is.null(row)) return(row)
    }
    NULL
  })
  missing <- vapply(rows, is.null, logical(1))
  if (any(missing)) {
    message("No figure for the twelve months to the latest report: ",
            paste(companies$entity[missing], collapse = ", "))
  }
  mixed <- vapply(rows, function(r) isTRUE(r[["mixed"]]), logical(1))
  if (any(mixed)) {
    warning("Figures changed since the last annual report, so the total mixes old ",
            "and new ones: ", paste(companies$entity[mixed], collapse = ", "),
            call. = FALSE)
  }
  empty <- trailing_columns(x[0, ])
  out <- do.call(rbind, c(list(empty), lapply(rows[!missing], `[`, names(empty))))
  if (any(!can_add(out) & !is.na(out$start) & out$form %in% quarterly_forms)) {
    message("Averages and ratios can't be added up, so the latest quarter's ",
            "figure is given.")
  }
  out
}

# The last day of a company's latest period, and of its latest fiscal year.
latest_ends <- function(periods) {
  full_year <- periods$form %in% annual_forms & periods$days >= 350
  list(period = latest_day(periods$end), year = latest_day(periods$end[full_year]))
}

# One company's figure under one tag, or NULL.
trailing_row <- function(x, end, year_end) {
  latest <- function(keep) {
    x <- x[which(keep), ]
    x[order(-as.numeric(x$filed), x$accn, method = "radix"), ][1, ]
  }
  found <- function(...) all(vapply(list(...), function(r) !is.na(r$value), NA))
  if (!nrow(x) || is.na(end)) return(NULL)
  at_end <- near(x$end, end)

  if (all(is.na(x$start[at_end]))) {
    row <- latest(at_end)
    if (!found(row)) return(NULL)
    row$end <- end
    return(trailing_columns(row))
  }

  # Annual reports only: quarterly ones sometimes date a quarter as a whole year
  year <- latest(x$form %in% annual_forms & x$days >= 350 & near(x$end, year_end))
  if (near(year_end, end) %in% TRUE) {
    if (!found(year)) return(NULL)
    year$end <- end
    return(trailing_columns(year, year = year$value))
  }

  quarterly <- x$form %in% quarterly_forms
  if (!can_add(x)[1]) {
    row <- latest(quarterly & at_end & x$days <= 120)
    if (!found(row)) return(NULL)
    row$end <- end
    return(trailing_columns(row))
  }

  ytd <- latest(quarterly & at_end & near(x$start, year_end + 1))
  before <- same_part(x[which(near(x$start, year_end + 1 - 365) &
                                near(x$end, end - 365)), ],
                      year, x[which(x$days >= 350 & near(x$end, year_end - 365)), ])
  if (!found(year, ytd, before)) return(NULL)
  row <- ytd
  row$start <- before$end + 1
  row$end <- end
  row$value <- year$value + ytd$value - before$value
  row <- trailing_columns(row, year$value, ytd$value, before$value)
  row$mixed <- before$mixed
  row
}

near <- function(day, target) abs(as.numeric(day - target)) <= 15

# The same part of last year, from the filing on the same basis as the year.
#
# Taken from the year, it leaves the rest of that year, so both have to be on one
# basis. When the versions of it differ, the question is whether the change came
# before the year was filed, as when an annual report leaves out a business being
# sold, or after, as with a merger since then. An annual report that changed its
# figures changed the previous year's too (`previous` has all versions of that).
same_part <- function(x, year, previous) {
  x <- x[order(-as.numeric(x$filed), x$accn, method = "radix"), ]
  latest <- x[1, ]
  latest$mixed <- FALSE
  if (!nrow(x) || is.na(year$filed)) return(latest)

  known <- which(x$filed <= year$filed)
  first <- x[if (length(known)) known[1] else nrow(x), ]
  if (same_value(first$value, latest$value)) return(latest)

  previous <- previous[order(-as.numeric(previous$filed)), ]
  now <- previous$value[previous$accn == year$accn][1]
  was <- previous$value[previous$filed < year$filed][1]
  if (!is.na(now) && !is.na(was) && !same_value(now, was)) return(latest)
  first$mixed <- TRUE
  first
}

# Within 1%, which leaves out rounding and small corrections.
same_value <- function(x, y) abs(x - y) <= 0.01 * abs(y)

trailing_columns <- function(row, year = NA_real_, ytd = NA_real_,
                             ytd_before = NA_real_) {
  row$year <- rep(year, nrow(row))
  row$ytd <- rep(ytd, nrow(row))
  row$ytd_before <- rep(ytd_before, nrow(row))
  row[c("cik", "entity", "start", "end", "value", "unit", "tag", "year", "ytd",
        "ytd_before", "form", "filed", "accn")]
}

# Averages and ratios can't be added up; amounts and per-share amounts can.
can_add <- function(x) {
  x$unit != "pure" & !grepl("average", x$tag, ignore.case = TRUE)
}

# The latest period end. Filings contain the odd wrong date, so a day counts only
# if it, with those close to it, has a tenth as many figures as the most used of
# the last three. (Older periods are repeated in more filings.)
latest_day <- function(day) {
  if (!length(day)) return(as.Date(NA))
  group <- same_day_groups(rep("", length(day)), day)
  n <- tabulate(group)
  last <- day[group == max(which(n >= max(utils::tail(n, 3)) / 10))]
  counts <- table(as.numeric(last))
  as.Date(as.numeric(names(counts)[which.max(counts)]))
}
