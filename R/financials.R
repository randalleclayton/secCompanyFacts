#' A company's main figures, year by year
#'
#' A simple table with one row per fiscal year and one column per figure, such as
#' revenue, earnings per share or return on equity. You don't need to know
#' the SEC's tags. [secMetrics()] lists the figures you can ask for.
#'
#' A figure is `NA` when the company didn't report it under any of the tags tried.
#' It doesn't mean zero: a company that pays no dividend usually reports nothing.
#'
#' Companies differ in how they report debt, and some don't report gross profit or
#' operating income at all (banks and insurers, for example). To see exactly
#' what a company reported, use [secCompanyFacts()] and [secAnnual()].
#'
#' Filings contain mistakes. Figures are given as the SEC has them, but you get a
#' warning if a dividend is far below what the company paid out, or if a number of
#' shares doesn't fit the earnings per share. Other mistakes can go unnoticed.
#'
#' `year` is the calendar year in which the fiscal year ends; one ending in the
#' first week of January counts as the year before. Some companies, mostly
#' retailers, name their years differently.
#'
#' @section The last 12 months:
#' With `last_12_months = TRUE`, a last row covers the twelve months to the latest
#' quarterly report: the last fiscal year, plus this year to date, less the same
#' part of last year. See [secTrailing()] for how that works. Its `year` is `NA`,
#' and a column `end` gives the last day each row covers. Just after an annual
#' report, the last 12 months are the latest fiscal year, so there is no extra
#' row, and a message says so.
#'
#' In that row, balances such as `debt` are those at the end of the latest quarter,
#' and `shares_diluted` is that quarter's average, as averages can't be added up.
#' Earnings per share are added up, which is the usual way but not exact. More
#' figures are `NA` than for a fiscal year, as quarterly reports have less in them.
#'
#' @section Stock splits:
#' Per-share figures and numbers of shares are all put on the basis of the
#' company's latest filing, and a message says so. Splits are worked out from the
#' filings: after a split, they give earlier periods again with more shares and
#' less earnings per share. A split since the latest filing can't be seen yet.
#'
#' @param symbol One or more ticker symbols, such as `"AAPL"`.
#' @param metrics The figures you want, by their names in [secMetrics()].
#' @param years How many of the latest fiscal years to give. The SEC's data goes
#'   back to about 2009.
#' @param last_12_months Add a row for the last twelve months?
#' @inheritParams secCompanyFacts
#' @return A tibble with one row per fiscal year, oldest first: `year`, then a
#'   column for each of `metrics`. With several symbols, `symbol` comes first.
#'   With `last_12_months`, `end` follows `year`, and a row may be added.
#'   Amounts are in US dollars unless a message says otherwise. Ratios are
#'   fractions: 0.25 is 25%.
#' @examplesIf interactive() && nzchar(Sys.getenv("SEC_USER_AGENT"))
#' # Ten years of Apple's earnings and dividends per share
#' secFinancials("AAPL", c("eps", "dividends_per_share"))
#'
#' # Two companies compared
#' secFinancials(c("KO", "PEP"), c("revenue", "net_margin", "roe"), years = 5)
#'
#' # With the twelve months to the latest quarterly report
#' secFinancials("MSFT", years = 3, last_12_months = TRUE)
#' @export
secFinancials <- function(symbol,
                          metrics = c("revenue", "net_income", "eps",
                                      "dividends_per_share"),
                          years = 10, last_12_months = FALSE, max_age_days = 1) {
  if (!is.character(symbol) || !length(symbol) || anyNA(symbol)) {
    stop("Give one or more ticker symbols, as text.", call. = FALSE)
  }
  metrics <- unique(metrics)
  unknown <- setdiff(metrics, names(metric_list))
  if (!length(metrics) || length(unknown)) {
    stop("Not a figure secFinancials() knows: ", paste(unknown, collapse = ", "),
         ". Choose from ", paste(names(metric_list), collapse = ", "), ".",
         call. = FALSE)
  }
  if (!is.numeric(years) || length(years) != 1 || is.na(years) || years < 1) {
    stop("`years` must be a number, 1 or more.", call. = FALSE)
  }
  if (!isTRUE(last_12_months) && !isFALSE(last_12_months)) {
    stop("`last_12_months` must be TRUE or FALSE.", call. = FALSE)
  }
  symbol <- unique(toupper(trimws(symbol)))
  cik <- vapply(symbol, secCIK, character(1))  # stops here if one is unknown

  tables <- lapply(seq_along(symbol), function(i) {
    facts <- secCompanyFacts(CIK = cik[[i]], max_age_days = max_age_days)
    d <- financials(facts, metrics, years, last_12_months)
    if (length(symbol) > 1) {
      d <- tibble::add_column(d, symbol = rep(symbol[i], nrow(d)), .before = 1)
    }
    d
  })
  do.call(rbind, tables)
}

# The table for one company, from its facts.
financials <- function(facts, metrics, years, last_12_months = FALSE) {
  annual <- facts[facts$form %in% annual_forms, ]
  empty <- function(problem) {
    warning(facts$entity[1], ": ", problem, call. = FALSE)
    none <- rep(list(numeric()), length(metrics))
    tibble::as_tibble(c(list(year = integer()),
                        if (last_12_months) list(end = as.Date(character())),
                        stats::setNames(none, metrics)))
  }
  always <- c("NetIncomeLoss", "ProfitLoss", "Assets")
  if (!any(annual$tag %in% always)) {
    return(empty(paste("no annual figures under US accounting rules (US GAAP).",
                       "Try secFindTag() and secAnnual().")))
  }
  currency <- main_currency(annual[annual$tag %in% always, ])
  if (currency != "USD") {
    message(facts$entity[1], ": amounts are in ", currency, ".")
  }

  # What to look up: the figures asked for, and what they are worked out from
  need <- metrics
  repeat {
    more <- unlist(lapply(metric_list[intersect(need, names(metric_list))],
                          `[[`, "needs"))
    if (!length(setdiff(more, need))) break
    need <- union(need, more)
  }
  need <- need[vapply(need, function(n) is.null(metric_list[[n]]$needs), NA)]
  parts <- lapply(stats::setNames(nm = need), function(name) {
    m <- c(metric_list, metric_parts)[[name]]
    m$currency <- switch(m$unit, currency = currency, shares = "shares",
                         "per share" = paste0(currency, "/shares"))
    m
  })
  factors <- NULL
  adjust <- function(x, m) {
    if (m$unit != "currency" && nrow(x)) {
      if (is.null(factors)) factors <<- split_factors(facts)
      x$factor <- factor_for(x$accn, x$filed, factors)
      x$value <- if (m$unit == "shares") x$value * x$factor else x$value / x$factor
    }
    x
  }
  found <- lapply(parts, function(m) adjust(yearly(annual, m$tags, m$currency), m))

  # One row per fiscal year, also for years with none of the figures
  end <- sort(unique(do.call(c, unname(lapply(
    c(found, list(yearly(annual, always, currency))), `[[`, "end")))))
  d <- c(list(end = end), lapply(found, function(x) x$value[match(end, x$end)]))
  d <- work_out(d, metrics)

  # After a change of year end, two can fall in one calendar year
  year <- as.integer(format(end - 7, "%Y"))
  gaps <- rowSums(is.na(as.data.frame(d[metrics])))
  best <- order(year, gaps, -as.numeric(end))
  keep <- utils::tail(best[!duplicated(year[best])], years)

  label <- year[keep]
  if (last_12_months) {
    recent <- last_twelve(facts, parts, found, adjust, metrics)
    if (!is.null(recent)) label <- c(label, "the last 12 months")
  }

  # Give the figures as filed, but say which look wrong
  for (name in metrics) {
    m <- metric_list[[name]]
    if (is.null(m$suspect)) next
    odd <- m$suspect(d)[keep] & !is.na(d[[name]][keep])
    if (last_12_months && !is.null(recent)) {
      odd <- c(odd, m$suspect(recent)[2] & !is.na(recent[[name]][2]))
    }
    if (any(odd)) {
      warning(facts$entity[1], ": ", name, " looks wrong in the SEC's data for ",
              paste(label[odd], collapse = ", "), " (", m$why, ").", call. = FALSE)
    }
  }

  used <- unlist(lapply(found, function(x) {
    if ("factor" %in% names(x)) x$filed[x$factor != 1 & x$end %in% end[keep]]
  }))
  if (length(used)) {
    message(facts$entity[1], ": earlier years are adjusted for ",
            describe_splits(factors$factor[factors$filed >= min(used)]), ".")
  }
  unsure <- factors$filed[factors$unsure]
  if (length(unsure) && any(vapply(found, function(x) {
    "factor" %in% names(x) && any(x$filed[x$end %in% end[keep]] <= max(unsure))
  }, NA))) {
    warning(facts$entity[1], ": the number of shares changed a lot after the filing of ",
            max(unsure), ", and the filings don't show whether it was a split. ",
            "Earlier per-share figures may be on another basis.", call. = FALSE)
  }
  table <- tibble::as_tibble(c(list(year = year[keep]),
                               if (last_12_months) list(end = end[keep]),
                               lapply(d[metrics], `[`, keep)))
  if (last_12_months && !is.null(recent)) {
    row <- c(list(year = NA_integer_, end = recent$end[2]),
             lapply(recent[metrics], `[`, 2))
    table <- rbind(table, tibble::as_tibble(row))
  }
  table
}

# Adds the figures in `metrics` to `d`, a list with the figures they need.
work_out <- function(d, metrics) {
  for (name in metrics) {
    if (is.null(d[[name]])) {
      m <- metric_list[[name]]
      d <- work_out(d, m$needs)
      d[[name]] <- m$from(d)
    }
  }
  d
}

# The figures for the twelve months to the latest quarterly report, or NULL with a
# message. Like `d` in financials(), but with two rows: the first has only the
# balances a year earlier, for averages, and the second is the one wanted.
last_twelve <- function(facts, parts, found, adjust, metrics) {
  x <- facts[facts$form %in% c(quarterly_forms, annual_forms), ]
  x$days <- as.numeric(x$end - x$start)
  is_period <- !is.na(x$days) & x$days >= 75 & x$days <= 380
  last <- latest_ends(x[is_period & x$filed >= x$end, ])
  if (near(last$period, last$year) %in% TRUE) {
    message(facts$entity[1], ": the latest report is an annual one, so the last 12 ",
            "months are the latest fiscal year.")
    return(NULL)
  }
  x <- x[is_period | (is.na(x$start) & on_period_end(x, is_period)), ]

  mixed <- FALSE
  look_up <- function(name) {
    m <- parts[[name]]
    mine <- adjust(one_kind(x[x$tag %in% m$tags & x$unit == m$currency, ]), m)
    annual <- found[[name]]
    annual <- annual$value[which(near(annual$end, last$year))][1]
    for (tag in m$tags) {
      tagged <- mine[mine$tag == tag, ]
      row <- trailing_row(tagged, last$period, last$year)
      if (is.null(row) && name %in% c("dps_declared", "dps_paid")) {
        # Often given for each quarter only, not for the year to date
        tagged <- rbind(tagged, sum_quarters(tagged, last$year + 1, last$period),
                        sum_quarters(tagged, last$year - 364, last$period - 365))
        row <- trailing_row(tagged, last$period, last$year)
      }
      # Another tag than the fiscal year's may leave something out
      if (is.null(row) || !(is.na(row$year) || is.na(annual) ||
                              same_value(row$year, annual))) next
      before <- NA_real_
      if (is.na(row$start)) {
        old <- tagged[near(tagged$end, last$period - 365), ]
        before <- old$value[order(-as.numeric(old$filed))][1]
        # Debt due soon can really be next to nothing
        due_soon <- name %in% c("debt_long_due", "debt_due", "debt_short")
        if (!due_soon && row$value != 0 && isTRUE(abs(row$value) < abs(annual) / 1000)) {
          warning(facts$entity[1], ": ", tag, " looks wrong in the SEC's data for ",
                  last$period, " (", format(row$value, big.mark = ",", scientific = FALSE),
                  ", less than a thousandth of the fiscal year's).", call. = FALSE)
        }
      }
      mixed <<- mixed || isTRUE(row[["mixed"]])
      return(c(before, row$value))
    }
    c(NA_real_, NA_real_)
  }
  d <- lapply(stats::setNames(nm = names(parts)), look_up)
  d <- work_out(c(list(end = last$period - c(365, 0)), d), metrics)
  if (all(vapply(d[metrics], function(v) is.na(v[2]), NA))) {
    message(facts$entity[1], ": no figures for the last 12 months.")
    return(NULL)
  }
  if (mixed) {
    warning(facts$entity[1], ": figures changed since the last annual report, so ",
            "the last 12 months mix old and new ones.", call. = FALSE)
  }
  d
}

# The quarters from `start` to `end` added up, as a row like those of `x`; no rows
# if a quarter is missing.
sum_quarters <- function(x, start, end) {
  q <- x[which(x$form %in% quarterly_forms & x$days <= 120 & x$start >= start - 15 &
                 x$end <= end + 15), ]
  q <- q[order(q$end, q$filed), ]
  # The latest filing of each quarter
  group <- same_day_groups(rep("", nrow(q)), q$end)
  q <- q[!duplicated(group, fromLast = TRUE), ]
  n <- nrow(q)
  if (n < 2 || n != round(as.numeric(end - start) / 91) || !near(q$end[n], end)) {
    return(x[0, ])
  }
  row <- q[n, ]
  row$start <- start
  row$days <- as.numeric(row$end - start)
  row$value <- sum(q$value)
  row
}

# secAnnual(), but with no rows instead of an error when the tags aren't there.
# `annual` holds only annual reports.
yearly <- function(annual, tags, unit) {
  if (!any(annual$tag %in% tags & annual$unit == unit)) {
    return(data.frame(end = as.Date(character()), value = numeric(),
                      filed = as.Date(character()), accn = character()))
  }
  # The caller keeps one row per calendar year, so overlaps don't matter
  suppressWarnings(secAnnual(annual, tags, unit))[c("end", "value", "filed", "accn")]
}

# Some foreign companies add a translation of the latest year into dollars.
main_currency <- function(x) names(which.max(table(x$unit)))

# `factors` run from the oldest filing used to the latest.
describe_splits <- function(factors) {
  ratio <- factors / c(factors[-1], 1)
  text <- vapply(ratio[abs(ratio - 1) > 1e-6], function(r) {
    if (r > 1) paste0(format(r, digits = 4), "-for-1") else
      paste0("1-for-", format(1 / r, digits = 4))
  }, character(1))
  paste0(if (length(text) > 1) "stock splits: " else "a ", paste(text, collapse = ", "),
         if (length(text) == 1) " stock split")
}
