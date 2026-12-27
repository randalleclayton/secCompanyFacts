# Stock splits, worked out from the filings themselves.
#
# After a split, filings give earlier periods again with, say, four times the
# shares and a quarter of the earnings per share. Both have to change, and by the
# same factor, so other corrections aren't taken for splits.
#
# The latest filing sets the basis. Each other filing gets its factor from a filing
# that has some of the same figures. Annual reports mostly share figures with annual
# reports, and first quarters with first quarters, so the latest of each may have
# nothing to be compared with, or too little to tell. Then the choice is between the factors of the filings
# before and after it, or one that allows for a split the company mentions, and the
# one that fits the number of shares best is taken.
#
# Returns one row per filing, oldest first: `accn`, `filed` and `factor`, the
# number of today's shares per share in that filing, and `unsure`, whether the number
# of shares changed a lot and there was no telling why. `facts` holds one company.
split_factors <- function(facts) {
  x <- split_evidence(facts)
  accn <- unique(x$accn)
  n <- length(accn)
  factor <- rep(NA_real_, n)
  unsure <- rep(FALSE, n)
  if (n) {
    is_shares <- x$unit == "shares"
    figure <- paste(x$tag, x$unit, x$start, x$end)
    id <- match(figure, unique(figure))
    filings <- split(seq_len(nrow(x)), match(x$accn, accn))
    # For each figure: its value on today's basis, and the filing it is from
    today <- rep(NA_real_, max(id))
    from <- rep(NA_integer_, max(id))
    set <- function(i, f) {
      rows <- filings[[i]]
      # Share counts are rounded, so close to a factor already found is the same
      near <- which(abs(factor / f - 1) < 0.02)
      if (length(near)) f <- factor[near[1]]
      factor[i] <<- f
      today[id[rows]] <<- x$value[rows] * ifelse(is_shares[rows], f, 1 / f)
      from[id[rows]] <<- i
    }
    set(n, 1)
    while (anyNA(factor)) {
      linked <- FALSE
      for (i in rev(which(is.na(factor)))) {
        rows <- filings[[i]]
        rows <- rows[!is.na(from[id[rows]])]
        if (!length(rows)) next
        # Expect the same basis as the filing with most of the same figures, and
        # look for a change from that
        f <- factor[as.integer(names(which.max(table(from[id[rows]]))))]
        s <- is_shares[rows]
        now <- x$value[rows]
        expected <- today[id[rows]] * ifelse(s, 1 / f, f)
        ratio <- split_ratio(now[s], expected[s], now[!s], expected[!s])
        if (is.na(ratio)) next
        set(i, f * ratio)
        linked <- TRUE
      }
      if (linked) next
      i <- max(which(is.na(factor)))
      known <- which(!is.na(factor))
      after <- factor[known[known > i][1]]
      before <- factor[rev(known[known < i])[1]]
      stated <- stated_splits(facts, x$filed[filings[[i]][1]])
      choices <- c(after, before, after * stated, after / stated)
      rows <- filings[[i]]
      change <- share_change(x[rows, ], today[id], x)
      gap <- abs(log(change * choices))
      gap[is.na(choices)] <- Inf
      best <- 1
      if (!is.na(change)) {
        # A split a company mentions counts only if it explains the change
        gap[-(1:2)][gap[-(1:2)] > log(1.3) | gap[1] < log(1.3)] <- Inf
        best <- which.min(gap)
        unsure[i] <- gap[best] > log(1.8)
      }
      set(i, choices[best])
    }
  }
  tibble::tibble(accn = accn, filed = x$filed[match(accn, x$accn)], factor = factor,
                 unsure = unsure)
}

# The split ratios a company gives in filings after a date.
stated_splits <- function(facts, filed) {
  ratio <- facts$value[facts$tag == "StockholdersEquityNoteStockSplitConversionRatio1" &
                         facts$filed > filed]
  unique(ratio[is.finite(ratio) & ratio > 0])
}

# How a filing's latest number of shares compares with the one nearest in time on
# today's basis, or NA. `today` holds the figures `all` has on today's basis.
share_change <- function(filing, today, all) {
  for (tag in c("WeightedAverageNumberOfSharesOutstandingBasic",
                "CommonStockSharesOutstanding",
                "WeightedAverageNumberOfDilutedSharesOutstanding")) {
    mine <- filing[filing$tag == tag, ]
    known <- which(all$tag == tag & !is.na(today))
    if (!nrow(mine) || !length(known)) next
    mine <- mine[which.max(mine$end), ]
    nearest <- known[which.min(abs(as.numeric(all$end[known] - mine$end)))]
    return(mine$value / today[nearest])
  }
  NA_real_
}

# The figures that change with a split, oldest filing first.
split_evidence <- function(facts) {
  basic <- c("WeightedAverageNumberOfSharesOutstandingBasic", "EarningsPerShareBasic")
  diluted <- c("WeightedAverageNumberOfDilutedSharesOutstanding", "EarningsPerShareDiluted")
  either <- c("WeightedAverageNumberOfShareOutstandingBasicAndDiluted",
              "EarningsPerShareBasicAndDiluted")
  outstanding <- "CommonStockSharesOutstanding"

  x <- facts[facts$tag %in% c(basic, diluted, either, outstanding), ]
  x <- x[!is.na(x$value) & is.na(x$start) == (x$tag == outstanding) &
           (x$unit != "shares" | x$value > 0), ]
  # A figure for both basic and diluted counts as one of each, since companies
  # change from one way to the other
  both <- match(x$tag, either)
  as_basic <- as_diluted <- x[!is.na(both), ]
  as_basic$tag <- basic[both[!is.na(both)]]
  as_diluted$tag <- diluted[both[!is.na(both)]]
  x <- rbind(x[is.na(both), ], as_basic, as_diluted)
  x[order(x$filed, x$accn, method = "radix"), ]
}

# The factor for each figure's filing. A filing without shares or earnings per
# share is taken to be on the same basis as the next one.
factor_for <- function(accn, filed, factors) {
  i <- match(accn, factors$accn)
  i[is.na(i)] <- findInterval(as.numeric(filed[is.na(i)]), as.numeric(factors$filed),
                              left.open = TRUE) + 1L
  first_known(factors$factor[i], 1)
}

# New shares per old one, from the same figures in two filings: 1 if they are on
# the same basis, NA if there is no telling.
split_ratio <- function(shares_before, shares, eps_before, eps) {
  both <- is.finite(eps_before) & is.finite(eps)
  eps_before <- eps_before[both]
  eps <- eps[both]
  # Earnings per share are rounded to a cent, before the split and after
  slack <- function(ratio) 0.006 + 0.006 / ratio + 0.02 * abs(eps_before / ratio)
  eps_same <- mean(abs(eps - eps_before) <= slack(1)) >= 0.5

  r <- shares / shares_before
  r <- r[is.finite(r) & r > 0]
  if (!length(r)) return(if (isTRUE(eps_same)) 1 else NA_real_)
  ratio <- stats::median(r)
  if (abs(log(ratio)) < log(1.09)) return(1)
  if (mean(abs(r / ratio - 1) < 0.02) < 0.5) return(if (isTRUE(eps_same)) 1 else NA_real_)
  ratio <- round_ratio(ratio)

  expected <- eps_before / ratio
  telling <- abs(expected - eps_before) > 2 * slack(ratio)
  if (!any(telling)) return(NA_real_)
  if (mean((abs(eps - expected) <= slack(ratio))[telling]) >= 0.5) return(ratio)
  # The share count was corrected, but it wasn't a split
  if (isTRUE(eps_same)) 1 else NA_real_
}

# Share counts are rounded, so 3.998 is 4-for-1.
round_ratio <- function(ratio) {
  up <- if (ratio > 1) ratio else 1 / ratio
  for (old in 1:4) {
    new <- round(up * old)
    if (abs(up * old / new - 1) < 0.005) {
      return(if (ratio > 1) new / old else old / new)
    }
  }
  ratio
}
