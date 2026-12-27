# secCompanyFacts

Every tagged figure a company has reported to the SEC, as one data frame. The data comes
from the SEC's free `companyfacts` service and goes back to about 2009.

```r
library(secCompanyFacts)

apple <- secCompanyFacts("AAPL")
apple <- secCompanyFacts(CIK = 320193)   # the same
```

There is one row per figure per filing. The main columns are `taxonomy`, `tag`, `label`,
`unit`, `start`, `end`, `value`, `form` and `filed`; see `?secCompanyFacts` for all of them.

Also: `secTickers()` lists the SEC's symbols, and `secCIK("AAPL")` looks one up.

## Set up

1. Install from this folder: `devtools::install("path/to/secCompanyFacts")`
2. The SEC asks who is downloading. Add this line to `~/.Renviron`, then restart R:

   ```
   SEC_USER_AGENT="Your Name you@example.com"
   ```

## Examples

Find a tag:

```r
library(dplyr)
apple |> distinct(tag, label) |> filter(grepl("repurchase", label, ignore.case = TRUE))
```

Yearly net income. Each filing repeats earlier years, so keep the latest filing for each:

```r
apple |>
  filter(tag == "NetIncomeLoss", unit == "USD", form %in% c("10-K", "10-K/A"),
         between(as.numeric(end - start), 350, 380)) |>
  slice_max(filed, by = end, with_ties = FALSE) |>
  arrange(end) |>
  select(end, value)
```

Several companies:

```r
bind_rows(lapply(c("AAPL", "MSFT"), secCompanyFacts))
```

## Things to know

- **`fy` and `fp` describe the filing, not the figure.** A 2025 10-K gives 2024's figures
  `fy` 2025. Use `start` and `end`.
- **Companies change tags over time.** Revenue, for one, is often under two or three.
- **Per-share figures aren't adjusted for later splits.**
- **Not included:** figures by segment, product or share class, a company's own custom tags,
  and companies that don't tag their filings.

## Downloads

Requests are at least 5 seconds apart. Responses are saved and reused for a day (30 days for
the ticker list); use `max_age_days = 0` for a fresh copy. After a refusal by the SEC, nothing
is sent for 10 minutes.

| Option | Default |
|---|---|
| `secCompanyFacts.wait` | `5` (seconds between requests; at least 0.1) |
| `secCompanyFacts.cache_dir` | `tools::R_user_dir("secCompanyFacts", "cache")` |
