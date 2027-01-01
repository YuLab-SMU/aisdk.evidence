# Identify obligations before the writer sees a result. Only explicit
# counts on a single original group can be computed without inferring a
# filter, join or derived variable. Unknown requests stay with both readers.
proposition_requirements <- function(question, fields, group) {
  lines <- unique(trimws(strsplit(question, "(?<=[.!?])\\s+|[\\r\\n]+", perl = TRUE)[[1L]]))
  parse_one <- function(line) {
    has <- function(x) grepl(paste0("\\b(?:", x, ")\\b"), line, ignore.case = TRUE, perl = TRUE)
    if (!has("count|how many|number of") ||
        !has("original|raw|source|unfiltered|uncollapsed|before") ||
        !has("count|how many|report|give|provide|state|find|compute|calculate") ||
        has(paste0("each|only|if|unless|whether|example|per|after|among|above|below|",
                   "at least|at most|within|in range|percent|",
                   "excluding|remaining|filtered|qualifying|selected|where|whose|",
                   "except|during|since|until|optional|instead|ratio|share|rate|",
                   "first|last|including|nonmissing|non-missing|not|no|either|both")) ||
        grepl("[;<>=/%]", line)) return(NULL)
    clean <- sub("[.?]$", "", line)
    # Reserve the sole standalone numeral for the group (allowing digits inside
    # identifier names such as gse1 or log2fc). Do not treat a threshold as an
    # expected count. A placeholder activates exact-count parsing.
    if (grepl("(?<![a-zA-Z0-9_])[0-9]", gsub("(?i)\\bgroup\\s+[0-9]+", "", clean, perl = TRUE),
              perl = TRUE)) return(NULL)
    plan <- proposition_parse(paste(clean, "1"), fields, group)
    if (is.null(plan) || plan$op == "duplicate") return(NULL)
    # Disallow stray qualifiers. Match inflections of the actual field
    # as well as the small vocabulary for raw records and count requests.
    tokens <- function(s) {
      x <- regmatches(tolower(s), gregexpr("[a-z]+[0-9]*", tolower(s), perl = TRUE))[[1L]]
      sub("([a-z]{2,})s$", "\\1", x)
    }
    allowed <- tokens(paste(plan$field, "a an the of in on for from to by with at group",
      "number count how many report give find compute calculate state provide",
      "also separately separate sentence before taking filtering screening eligibility",
      "source original raw unfiltered uncollapsed table input data rows records values",
      "are is have has contain recorded observed",
      "distinct unique missing absent blank null zero positive negative nonpositive nonnegative"))
    # A trailing pre-transformation marker describes the original scale.
    # Never drop a group, numeral or a second predicate when binding.
    wording <- sub(" +before +(taking|computing|applying|forming|calculating) +[a-z]+$",
                   "", clean, ignore.case = TRUE)
    if (length(setdiff(tokens(wording), allowed))) return(NULL)
    plan$expect <- NULL
    list(task = line, id = review_hash(line), selector = plan)
  }
  jobs <- Filter(Negate(is.null), lapply(lines, parse_one))
  if (length(jobs) > 8L) stop("Too many source count requests.")
  jobs
}

# The writer cannot run tools during finalization. Give it only the
# checked result, never executable text, row contents or a reference answer.
proposition_brief <- function(jobs, data, group, runner) {
  if (!length(jobs)) return("")
  observations <- lapply(jobs, function(job) {
    plan <- job$selector
    plan$expect <- "any"
    proof <- proposition_test(plan, data, group, runner)
    c(job$selector, list(count = proof$count))
  })
  paste("These raw counts are REQUIRED. The host checked them on the original rows.",
        "Write one short sentence per item, using its Group number, exact field,",
        "count in digits and predicate. Use each only once. Do not combine sentences.",
        "Use no extra numbers in these sentences. Do not omit counts on revision.",
        review_json(observations), sep = "\n")
}

# The final claim must independently compile to the requested selector,
# with a numeric quantifier. A presence check is not an exact count.
proposition_coverage <- function(jobs, cards) {
  lapply(jobs, function(job) {
    ok <- vapply(cards, function(card) {
      p <- card$plan
      if (is.null(p) || !is.numeric(p$expect) || is.null(card$proof)) return(FALSE)
      p$expect <- NULL
      identical(p, job$selector)
    }, TRUE)
    list(task_id = job$id, task = job$task, selector = job$selector,
         spans = as.list(names(cards)[ok]))
  })
}
