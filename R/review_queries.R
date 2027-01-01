# Resolve one typed observation to one named stratum. The review model
# never chooses a source position or supplies code in this protocol.
review_rule_index <- function(question) {
  lines <- trimws(strsplit(question, "(?<=[.!?])\\s+|[\\r\\n]+", perl = TRUE)[[1L]])
  lines <- unique(lines[nchar(lines) >= 5L])
  # Questions, formatting and instructions to interpret are not premises.
  demands <- grepl(paste0("^(explain|discuss|interpret|address|consider|write|identify|",
                          "include a[n]? (specific )?limitation|give the value|",
                          "every assertion|unit)\\b|\\?$"),
                   lines, ignore.case = TRUE, perl = TRUE)
  lines <- lines[!demands & !vapply(lines, review_instruction_only, TRUE)]
  stats::setNames(as.list(lines), if (length(lines)) paste0("r", seq_along(lines)) else character())
}

review_query_prompt <- function(records, rules) {
  paste(
    "Try to refute EACH clause of every span, including the premise of a limitation.",
    "Append findings and search objects keyed by every span ID. Each finding is one",
    "short string describing a falsification attempt and its observed result.",
    "Each search entry uses exactly ONE of these forms:",
    '{"basis":"table"} for results supported by the independent numeric table.',
    '{"basis":"rule","cite":"r1"} for a direct consequence of one indexed task rule.',
    "Select the exact applicable rule ID supplied below. The host binds the full sentence",
    "to the entire table. Do not quote, use the question itself or invent an ID.",
    "A condition need not actually have occurred. A method cannot by itself prove a",
    "particular observed omission. Do not turn an observation into a rule.",
    '{"basis":"record","key":7,"field":"x","op":"duplicate","expect":"none"}',
    "for a single observation within an explicitly named numeric group. key is the",
    "GROUP KEY, not row number. For THIS form return just the status for that span",
    'e.g. "s2":["supported"]. The host computes all addresses. No row, test or code.',
    "field is an exact non-group column. op is duplicate, missing, zero, negative,",
    "nonpositive, positive or nonnegative. expect is any if at least one row MUST",
    "match, none if NO row may match. For all x positive use nonpositive and none.",
    "Use this form for raw missingness, uniqueness, sign and repetition claims.",
    "Records are complete inputs BEFORE eligibility filtering. No arbitrary row orders.",
    "Check the predicate's polarity, key, exact column, unit and quantifier.",
    '{"basis":"unknown"} when no form establishes the claim. Unsupported rejects.',
    "If a proposed observation is false reject it; do not look for an unrelated true one.",
    "For a rule use only the status. For table cite result ROW indices as usual.",
    "Allowed rule references:", review_json(rules),
    "Require record basis for IDs in NeedsRecord. Intermediate reductions are in",
    "execution order, never assume they are grouped in row order. Source data:",
    review_json(records), sep = "\n")
}

review_query_plan <- function(x, spans, facts, data, field, rules = list()) {
  queries <- x[["search"]]
  if (!is.list(queries) || anyDuplicated(names(queries)) ||
      !setequal(names(queries), names(spans))) stop("Missing observation plan.")
  plan <- list()
  for (id in names(spans)) {
    a <- queries[[id]]
    if (!is.list(a) || anyDuplicated(names(a))) stop("Invalid observation.")
    kind <- a[["basis"]]
    if (identical(kind, "rule")) {
      if (!setequal(names(a), c("basis", "cite")) || !review_string(a$cite) ||
          !a$cite %in% names(rules)) stop("Unknown task rule.")
      x$search[[id]] <- list(basis = "rule", quote = rules[[a$cite]])
      status <- x[[id]]
      if (is.list(status) && length(status) == 1L && identical(status[[1L]], "supported")) {
        x[[id]] <- c(status, list("all"))
      }
      next
    }
    if (!identical(kind, "record")) {
      if (!identical(names(a), "basis")) stop("Unexpected observation properties.")
      next
    }
    if (!setequal(names(a), c("basis", "key", "field", "op", "expect")) ||
        !all(vapply(a[c("field", "op", "expect")], review_string, TRUE)) ||
        !a$expect %in% c("any", "none") || is.null(field) ||
        !is.numeric(a$key) || length(a$key) != 1L || !is.finite(a$key) ||
        a$key < 0 || a$key != floor(a$key) || a$key >= 1e9 ||
        !is.numeric(facts$rows$group)) stop("Invalid grouped observation.")
    key <- sprintf("%d", as.integer(a$key))
    words <- gregexpr("(?i)\\bgroup\\s+[0-9]+\\b(?!\\.[0-9])", spans[[id]], perl = TRUE)
    named <- sub(".*\\s", "", regmatches(spans[[id]], words)[[1L]], perl = TRUE)
    row <- match(a$key, facts$rows$group)
    pos <- which(as.character(data[[field]]) == key)
    if (!setequal(named, key) || is.na(row) || !length(pos)) stop("Wrong observation group.")
    col <- a$field
    if (!col %in% names(data) || col == field ||
        !grepl("^[a-zA-Z][a-zA-Z0-9_.]*$", col)) stop("Wrong observation column.")
    op <- switch(a$op, duplicate = "duplicated(d$%s)", missing = "is.na(d$%s)",
                 zero = "d$%s==0", negative = "d$%s<0", nonpositive = "d$%s<=0",
                 positive = "d$%s>0", nonnegative = "d$%s>=0", NULL)
    if (is.null(op)) stop("Unsupported observation.")
    expr <- paste0("which(", sprintf(op, col), ")")
    # Validate every field against the same closed grammar used by the runner.
    review_predicate(expr, data[pos, , drop = FALSE], field)
    verdict <- x[[id]]
    if (!is.list(verdict) || length(verdict) < 1L || !is.null(names(verdict)) ||
        length(verdict) > 2L || (length(verdict) == 2L &&
        (!is.numeric(verdict[[2L]]) || !isTRUE(verdict[[2L]] == row)))) {
      stop("Conflicting result address.")
    }
    x[[id]] <- list(verdict[[1L]], row)
    x$search[[id]] <- list(basis = "record", row = pos[1L], test = expr)
    plan[[id]] <- a
  }
  list(response = x, plan = plan)
}

# Cross-check a selector on the whole partition and a counterfactual of
# opposite truth. Check the exact first match, not merely non-emptiness.
review_query_proof <- function(a, expr, data, field, runner, index) {
  pos <- which(as.character(data[[field]]) == sprintf("%d", as.integer(a$key)))
  if (!length(pos)) stop("Empty observation group.")
  chunk <- data[pos, , drop = FALSE]
  rule <- review_predicate(expr, chunk, field)
  x <- chunk[[rule$column]]
  if (a$op != "missing" && anyNA(x)) stop("Ambiguous missing observation.")
  if (a$op == "duplicate" && length(x) < 2L) stop("Cannot plant a duplicate.")
  check <- function(values) {
    expected <- rule$test(values)
    input <- chunk
    input[[rule$column]] <- values
    query <- rep(list(list("table", 0, 0, "")), index)
    query[[index]] <- list("record", 1, 0, expr)
    found <- review_challenges(query, input, runner)[[index]][[3L]]
    if (found != (if (length(expected)) min(expected) else 0L)) stop("Observation mismatch.")
    found
  }
  hit <- check(x)
  if (hit > 0L) {
    clean <- switch(a$op, duplicate = seq_along(x), missing = rep(0, length(x)),
                    positive =, nonnegative = rep(-1, length(x)), rep(1, length(x)))
    if (check(clean) != 0L) stop("Test missed the negative control.")
  } else if (check(rule$plant(x)) != length(x)) stop("Test missed the positive control.")
  matches <- (hit > 0L) == (a$expect == "any")
  list(ok = matches, controls = 1L, row = if (!matches && hit > 0L) pos[hit] else 0L,
       witness = if (matches && hit > 0L) pos[hit] else 0L)
}
