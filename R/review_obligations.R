# A correction request must not be turned into successful coverage by
# citing the rows that explain why the writer omitted a deliverable.
review_unfinished <- function(span, question) {
  phrase <- paste0("\\b(?:I|we)\\s+(?:did not|didn't|could not|couldn't|cannot|can't|",
                   "have not|haven't|was unable to|were unable to)\\s+")
  action <- paste0("(?:run|perform|execute|complete|carry out|verify|validate|check|test)",
                   "\\s+(?:the |a |any )?(?:requested |required )?")
  reporting <- "(?:provide|give|state|calculate|determine|compute|report|identify)\\b"
  has <- function(x, s) grepl(x, s, perl = TRUE, ignore.case = TRUE)
  tasks <- "\\b(?:verify|verification|validate|check|replay|test|rerun|run|repeat)\\b"
  results <- "\\b(?:report|give|present|provide|compute|identify|calculate|estimate|state)\\b"
  admitted <- (has(tasks, question) && has(paste0(phrase, action), span)) ||
    (has(results, question) && has(paste0(phrase, reporting), span))
  if (!admitted) return(FALSE)
  # A statement about an unrequested method or inference can be a valid
  # limitation. Only override the judge for a linked or explicit omission.
  object <- sub(paste0("^.*", phrase, "(?:", action, "|", reporting, ")"), "",
                span, ignore.case = TRUE, perl = TRUE)
  words <- function(text) {
    tokens <- regmatches(tolower(text), gregexpr("[a-z]{4,}", tolower(text)))[[1L]]
    sub("(?<=[a-z]{4})s$", "", tokens, perl = TRUE)
  }
  common <- intersect(words(object), words(question))
  has("\\b(?:requested|required)\\b", span) ||
    length(setdiff(common, c("that", "this", "with", "from", "were", "data", "each",
                             "both", "only", "these", "result", "which", "whether"))) > 0L
}

# Trusted host code only. A no-op must never count as a successful replay.
review_controls <- function(data, invariants, probe) {
  if (!is.list(invariants) || is.data.frame(invariants) || length(invariants) > 3L) {
    stop("Expected a list of at most three replay checks.")
  }
  if (!length(invariants)) return(list())
  labels <- names(invariants)
  if (!probe || is.null(labels) || anyNA(labels) || anyDuplicated(labels) ||
      any(!nzchar(trimws(labels))) || any(nchar(labels) > 120L) ||
      any(grepl("[[:cntrl:]]", labels)) || !all(vapply(invariants, is.function, TRUE))) {
    stop("Named input transformations require probe = TRUE.")
  }
  before <- review_hash(data)
  samples <- lapply(invariants, function(change) {
    changed <- change(data)
    if (!is.data.frame(changed) || !identical(names(changed), names(data)) ||
        !nrow(changed) || nrow(changed) > 4 * nrow(data) ||
        !identical(review_hash(data), before) ||
        identical(as.list(changed), as.list(data))) stop("Invalid or unchanged control input.")
    changed
  })
  if (anyDuplicated(vapply(samples, review_hash, ""))) stop("Duplicate control inputs.")
  samples
}

# Compare results on the changed input to the original, in addition to
# comparing the two programs. Agreement on a changed answer is insufficient.
review_invariant <- function(table, checks, tolerance) {
  base <- table
  attr(base, "sample") <- NULL
  samples <- attr(table, "sample", exact = TRUE)
  for (key in checks) {
    if (is.null(samples[[key]])) stop("Missing control replay.")
    if (!is.null(review_mismatch(samples[[key]], base, tolerance))) return(FALSE)
  }
  TRUE
}

# No worker measurements or script enter either request. There is no
# submitted table for the second measure so require two fresh calculations.
review_comparison <- function(data, task, primary, observed, unit, models, runner, ask,
                              max_tokens, samples, tolerance, checks) {
  calculate <- function(i) {
    instruction <- if (i == 1L) "Use explicit loops." else "Use split and independent summaries."
    review_reference(data, paste(task, instruction), models[[i]], runner, ask, max_tokens, samples)
  }
  first <- calculate(1L)
  second <- calculate(2L)
  if (!is.null(review_mismatch(first, second, tolerance)) ||
      !identical(as.character(first$group), as.character(primary$group)) ||
      any(first$n != primary$n) ||
      !review_invariant(first, checks, tolerance) ||
      !review_invariant(second, checks, tolerance)) {
    stop("Unconfirmed comparison calculation or mismatched groups.")
  }
  list(task = task, facts = review_facts(first, observed, unit))
}

# The comparison is a separate namespace even if both tables share a
# numeric key or a value. The judge still checks the meaning of the claim.
review_alternative <- function(span, rows) {
  leaders <- rows[rows$rank == 1, , drop = FALSE]
  if (!nrow(leaders)) return(FALSE)
  values <- regmatches(span, gregexpr("(?<![[:alnum:]_.])[+-]?[0-9]+(?:\\.[0-9]+)?",
                                     span, perl = TRUE))[[1L]]
  if (!length(values)) return(FALSE)
  digits <- ifelse(grepl(".", values, fixed = TRUE), nchar(sub("^[^.]*\\.", "", values)), 0)
  # A numeric key by itself cannot stand for both a key and a measurement.
  keys <- as.character(leaders$group)
  if (is.numeric(leaders$group)) {
    for (key in keys) {
      i <- match(key, values)
      if (is.na(i)) return(FALSE)
      values <- values[-i]
      digits <- digits[-i]
    }
  }
  all(vapply(keys, function(key) grepl(key, span, fixed = TRUE), TRUE)) &&
    all(vapply(leaders$value, function(level) {
      any(abs(as.numeric(values) - level) <= .5 * 10^(-digits) + 1e-10)
    }, TRUE))
}
