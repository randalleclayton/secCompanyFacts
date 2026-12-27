# One made-up fact; the defaults are a full-year figure from a 10-K.
fact <- function(end, value, filed, tag = "NetIncomeLoss", start = as.Date(end) - 364,
                 form = "10-K", unit = "USD", cik = "0000000001") {
  tibble::tibble(cik = cik, entity = paste("Company", as.integer(cik)), tag = tag,
                 unit = unit, start = as.Date(start), end = as.Date(end),
                 value = value, form = form, filed = as.Date(filed),
                 accn = paste0("a-", filed))
}
