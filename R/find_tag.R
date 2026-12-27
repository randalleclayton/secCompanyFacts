#' Find a company's tags by searching for words
#'
#' Tags have names such as `"PaymentsForRepurchaseOfCommonStock"`. This finds
#' the ones a company uses from ordinary words, looking in the tag, its label and
#' its definition.
#'
#' The likeliest tags come first: those with every word in their name or label
#' before those where a word is only in the definition; then names or labels that
#' start with your words; then tags still in use; then those in the most filings.
#' Check `last`: a tag the company has stopped using has an old date there, and
#' another tag has probably taken over.
#'
#' @param facts Output of [secCompanyFacts()]. With several companies stacked,
#'   the counts and dates cover all of them.
#' @param words Words to look for, such as `"repurchase"` or
#'   `"earnings share diluted"`. All must be present, in any order; capitals
#'   don't matter, and part of a word will do. Leave it out to list every tag.
#' @return A tibble with one row per tag and unit: `tag`, `label`, `unit`,
#'   `filings` (how many filings use it), `first` and `last` (the earliest and
#'   latest dates it has figures for), `taxonomy` and `description`.
#' @examplesIf interactive() && nzchar(Sys.getenv("SEC_USER_AGENT"))
#' apple <- secCompanyFacts("AAPL")
#' secFindTag(apple, "repurchase")
#' secFindTag(apple, "earnings share diluted")
#' @export
secFindTag <- function(facts, words = "") {
  needed <- c("taxonomy", "tag", "label", "unit", "end", "accn", "description")
  check_facts(facts, needed)
  if (!is.character(words) || anyNA(words)) {
    stop("`words` must be text.", call. = FALSE)
  }
  words <- tolower(unlist(strsplit(trimws(words), "[[:space:]]+")))
  words <- words[nzchar(words)]

  # Search each tag once, not once per figure.
  id <- paste(facts$taxonomy, facts$tag, facts$unit)
  one <- facts[!duplicated(id), needed]
  has_all <- function(text) {
    text <- tolower(text)
    Reduce(`&`, lapply(words, grepl, x = text, fixed = TRUE), rep(TRUE, length(text)))
  }
  text <- function(x) ifelse(is.na(x), "", x)
  by_name <- has_all(paste(one$tag, text(one$label)))
  phrase <- paste(words, collapse = " ")
  starts <- startsWith(tolower(text(one$label)), phrase) |
    startsWith(tolower(one$tag), gsub(" ", "", phrase))
  found <- by_name | has_all(paste(one$tag, text(one$label), text(one$description)))
  one <- one[found, ]
  by_name <- by_name[found]
  starts <- starts[found]

  key <- paste(one$taxonomy, one$tag, one$unit)
  rows <- facts[id %in% key, c("end", "accn")]
  group <- factor(id[id %in% key], levels = key)
  one$filings <- as.integer(table(group[!duplicated(data.frame(group, rows$accn))]))
  day <- function(f) {
    as.Date(vapply(split(as.numeric(rows$end), group), f, numeric(1), USE.NAMES = FALSE))
  }
  one$first <- day(min)
  one$last <- day(max)

  # In use: has a figure from about the last year of the data.
  in_use <- one$last > max(facts$end, as.Date("1900-01-01")) - 400
  one[order(!by_name, !starts, !in_use, -one$filings, one$tag, one$unit),
      c("tag", "label", "unit", "filings", "first", "last", "taxonomy", "description")]
}
