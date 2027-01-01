# Binding is exact. Never infer an alias from two disconnected words or
# a label appearing somewhere else in a paragraph.
review_legend <- function(question, id, label) {
  lists <- regmatches(question, gregexpr("\\([^()\r\n]+,[^()\r\n]+\\)", question, perl = TRUE))[[1L]]
  result <- character()
  for (item in lists) {
    pieces <- trimws(strsplit(substring(item, 2L, nchar(item) - 1L), ",", fixed = TRUE)[[1L]])
    if (!all(grepl("^[0-9]+\\s+[[:alpha:]][[:alpha:] '-]*$", pieces))) next
    keys <- sub("\\s+.*", "", pieces)
    if (anyDuplicated(keys)) return(FALSE)
    result <- c(result, sub("^[0-9]+\\s+", "", pieces[keys == id]))
  }
  identical(unique(tolower(result)), tolower(label))
}

# A quoted citation must be the full original span and unique. This
# changes the address only. All statuses and evidence requirements apply.
review_span_id <- function(id, spans) {
  if (!review_string(id) || id %in% names(spans) || identical(id, "missing")) return(id)
  hits <- which(spans == id)
  if (length(hits) == 1L) names(spans)[hits] else NULL
}

# Only format the writer's copy. Ranks and gaps use the unrounded
# measurements, and the auditor always receives full precision.
review_display_rows <- function(rows, question) {
  words <- tolower(question)
  pattern <- "\\b([0-6]|zero|one|two|three|four|five|six) decimal(?: places?|s)?\\b"
  found <- regmatches(words, gregexpr(pattern, words, perl = TRUE))[[1L]]
  count <- unique(sub(" .*", "", found))
  if (length(count) != 1L) return(rows)
  digits <- if (count %in% review_cardinals) match(count, review_cardinals) - 1L else as.integer(count)
  for (key in intersect(c("value", "behind_leader"), names(rows))) {
    x <- rows[[key]]
    # Resolve binary noise at a decimal half-step on the presentation
    # copy only. Do not pre-round either operand of a difference.
    y <- abs(x) * 10^digits
    near <- is.finite(y) & y < 2^48 &
      abs((y - floor(y)) - .5) <= 8 * .Machine$double.eps * pmax(1, y)
    x[near] <- sign(x[near]) * ceiling(y[near]) / 10^digits
    rows[[key]] <- sprintf("%.*f", digits, x)
  }
  rows
}
