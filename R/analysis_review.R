#' Independently recompute a grouped analysis before delivery
#'
#' Make a fresh policy for one `Agent$run_isolated(review = ...)` job. No
#' expected results or prewritten claims are needed. The reference model
#' sees the question and column schema only. A host runner applies its R
#' program to a separate copy of the source. A fresh vision call reads the
#' actual image without the table. A separate text call compares every
#' sentence with the independent rows. These requests share the worker's
#' model budget and deadline. Budget for at least three artifact checks
#' and two pairs of writing and verification calls, in addition to work
#' with tools. The second pair is used only for correction. A run that
#' cannot afford the remaining checks and both pairs stops before drafting.
#'
#' @param data Original data frame, or a function reading it afresh. Supply
#'   an immutable snapshot or a trusted reader outside the worker sandbox.
#' @param question One self-contained analysis request including the prose
#'   requirements, column meanings, statistic and counting unit.
#' @param artifacts Trusted zero-argument callback. Return NULL while pending,
#'   a list with just a fixed `feedback` instruction on a correctable failure,
#'   or a list with `table` (data frame), `plot` (raw PNG) and `revision`
#'   (string identifying the inputs, script and outputs). Read current,
#'   bounded artifacts, never evaluate worker code. If reproducibility is
#'   required, check clean replay here in another disposable sandbox.
#' @param model A language model for the independent program.
#' @param runner A trusted function of code and data returning the computed
#'   data frame. Use [docker_reference()] or equivalent isolation.
#' @param unit Display unit for the plotted statistic.
#' @param group Name of the input group column, or NULL for derived groups.
#' @param columns Three worker columns for key, sample count and value.
#' @param tolerance Maximum absolute numerical error divided by the larger
#'   of one and the absolute reference value.
#' @param vision,caption,judge Models for reading the PNG, checking its caption and auditing prose.
#' @param referee Optional model for resolving numerical disagreements. On
#'   first disagreement, generate a new calculation without disclosing
#'   either answer. If the two references disagree, a third must match
#'   one of them. A worker vote alone cannot settle a disagreement.
#' @param max_tokens Output token limits for code, vision and prose.
#' @param probe If TRUE, require a raw R script in the artifact field
#'   \code{script} (at most 65536 bytes). Run this untrusted script and
#'   the independent program separately on two reordered subsets. Each
#'   omits about one tenth of rows, with disjoint omissions. Compare
#'   both pairs of tables before chart review using the same programs.
#'   Use only for analyses defined on such subsets, with a runner that
#'   safely isolates both programs. Empty reference tables block approval.
#' @param literal_title For English titles, require words of four or more
#'   letters to come from the question, unit, key field or neutral connecting
#'   words. A conservative guard against invented subjects. Set FALSE for
#'   translated titles or to allow synonyms. Semantic review still applies.
#' @details Supports up to 100 positive measurements in separate solid
#'   vertical bars on white, ordered by ascending key. Require a descriptive
#'   title, category labels, linear zero baseline and units. Evidence must
#'   fit the worker checkpoint (8192 characters). Only use non-sensitive
#'   data suitable for the selected models. The plot, aggregate evidence,
#'   prose, schema and question may leave the host. Model agreement cannot
#'   prove a method correct. The two calculations may share a misconception.
#'   Unsupported designs and ambiguous reviews can block delivery.
#' @return An aisdk delivery review. Keep it live for read-only confirmation.
#'   The approved audit links span indices to independent row numbers
#'   and a digest of this revision. Row numbers follow ascending group key.
#'   For recognized English requests to state a limitation, the logical
#'   \code{caveat} column marks the supporting span. A missing or ungrounded
#'   citation prevents approval. Implicit requests and indirect qualifications
#'   can be misclassified.
#' @export
analysis_review <- function(data, question, artifacts, model, runner, unit, group = "group",
                            columns = c("group", "n", "value"), tolerance = 1e-7,
                            vision = model, judge = model, caption = judge,
                            max_tokens = c(3000L, 1400L, 1800L), referee = model,
                            probe = FALSE, literal_title = TRUE) {
  if (!all(c("delivery_review", "verify_prose") %in% getNamespaceExports("aisdk")) ||
      !"checkpoint_calls" %in% names(formals(getExportedValue("aisdk", "delivery_review")))) {
    stop("Update aisdk to a version with delivery_review() and verify_prose().")
  }
  if (!is.logical(probe) || length(probe) != 1L || is.na(probe) ||
      !is.logical(literal_title) || length(literal_title) != 1L || is.na(literal_title) ||
      !is.function(artifacts) || !is.function(runner) || !review_string(question) ||
      !review_string(unit) || !is.character(columns) || length(columns) != 3L ||
      anyDuplicated(columns) || anyNA(columns) || any(!nzchar(columns)) ||
      !is.numeric(tolerance) || length(tolerance) != 1L || !is.finite(tolerance) ||
      tolerance < 0 || !is.numeric(max_tokens) || length(max_tokens) != 3L ||
      any(!is.finite(max_tokens) | max_tokens <= 0 | max_tokens != floor(max_tokens))) {
    stop("Invalid analysis review settings.")
  }
  force(model)
  force(vision)
  force(judge)
  force(caption)
  force(referee)
  source_data <- if (is.function(data)) data else function() data
  raw <- source_data()
  if (!is.data.frame(raw) || !nrow(raw) || anyDuplicated(names(raw)) ||
      (!is.null(group) && (!review_string(group) || !group %in% names(raw)))) {
    stop("Supply a nonempty source with a known group column or set group = NULL.")
  }
  original <- review_hash(raw)
  samples <- if (probe) list(review_sample(raw), review_sample(raw, alternate = TRUE))
  groups <- if (!is.null(group)) unique(as.character(raw[[group]]))
  observed <- if (!is.null(group)) sum(!is.na(groups)) else NA_integer_
  cache <- new.env(parent = emptyenv())
  checkpoint <- function(ask) {
    if (!identical(review_hash(source_data()), original)) stop("Source changed.")
    item <- artifacts()
    if (is.null(item) || identical(names(item), "feedback")) return(item)
    if (!is.list(item) || !review_string(item[["revision"]]) ||
        !is.raw(item[["plot"]]) || length(item[["plot"]]) > 2000000L) {
      stop("Missing artifact revision or invalid PNG.")
    }
    actual <- tryCatch(review_table(item[["table"]], columns), error = function(e) NULL)
    if (is.null(actual)) return(list(feedback = "Check the key, count and value columns for missing, duplicate or invalid entries."))
    script_id <- NULL
    if (probe) {
      script <- item[["script"]]
      if (!is.raw(script) || !length(script) || length(script) > 65536L) {
        stop("Missing or oversized script for subset replay.")
      }
      script_id <- review_hash(script)
      if (!identical(script_id, cache$script_id)) {
        if (is.null(ask)) return(NULL)
        cache$approved <- NULL
        cache$subset <- tryCatch({
          code <- rawToChar(script)
          if (!review_string(code)) stop("Invalid source.")
          lapply(samples, function(x) review_table(runner(code, x), columns))
        }, error = function(e) NULL)
        cache$script_id <- script_id
      }
      if (is.null(cache$subset)) {
        return(list(feedback = paste("Your script failed to return a valid table on a reordered subset.",
          "Handle gaps and ineligible subgroups. Use explicit numeric vectors after filtering.")))
      }
      attr(actual, "sample") <- cache$subset
    }
    if (is.null(cache$target)) {
      if (is.null(ask)) return(NULL)
      resolve <- function(reader, instruction) {
        review_reference(raw, paste(question, instruction), reader, runner, ask, max_tokens[1L], samples)
      }
      target <- resolve(model, "")
      cache$calculations <- 1L
      if (!is.null(review_mismatch(actual, target, tolerance))) {
        second <- resolve(referee, paste("Build eligible records explicitly before summarizing.",
                                         "Check the unit counted and every eligibility boundary."))
        cache$calculations <- 2L
        if (!is.null(review_mismatch(second, target, tolerance))) {
          third <- resolve(referee, paste("Implement from first principles with explicit loops.",
                                          "Verify each filter and the units of intermediate results."))
          cache$calculations <- 3L
          if (is.null(review_mismatch(third, second, tolerance))) {
            target <- second
          } else if (!is.null(review_mismatch(third, target, tolerance))) {
            stop("Independent calculations disagree.")
          }
        }
      }
      if (any(target$value <= 0) || (!is.null(group) && !all(as.character(target$group) %in% groups))) {
        stop("Reference outside the supported design.")
      }
      cache$facts <- review_facts(target, observed, unit)
      cache$target <- target
      # Place facts for a subject together. Reorder only the writer's
      # display. Evidence IDs and the judge's table stay in key order.
      display <- cache$facts
      display$rows <- display$rows[order(display$rows$rank), , drop = FALSE]
      cache$display <- review_json(display)
    }
    difference <- review_mismatch(actual, cache$target, tolerance)
    if (!is.null(difference)) return(list(feedback = difference))
    revision <- review_hash(list(original, question, cache$facts, item[["revision"]], script_id,
                                 item[["table"]], item[["plot"]]))
    if (!identical(revision, cache$revision)) {
      if (is.null(ask)) return(NULL)
      cache$approved <- NULL
      issue <- review_visual(item[["plot"]], cache$target, question, unit, vision,
                             ask, max_tokens[2L], caption, columns[[1L]], literal_title)
      cache$evidence <- if (is.null(issue)) {
        paste("The host verified the table and rendered chart by independent calculation.",
              "All file work is finished. Answer only what was asked, in short sentences.",
              "Use full precision to rank. Round only at display with required trailing zeros.",
              "Use behind_leader for gaps in gap_unit. Include every requested item.",
              "If asked for a limitation, add one short separate sentence naming a specific",
              "selection or calculation rule from the request and what it limits the comparison to.",
              "State only that scope. Give no examples or implied assumptions. Keep each",
              "count at its own aggregation level. Do not infer adequacy, exclusions or causes.",
              "Use the exact group keys alone. Do not supply unprovided names for codes.",
              "Plain prose only. No data dump, optional totals, ranges or extra comparisons.",
              "Keep the requested statistic. Bind each count to its own row and counting unit.",
              "Rows follow rank, with ties preserved. Use n and value from the SAME object.",
              cache$display, "Revision", revision, sep = "\n")
      } else list(feedback = issue)
      cache$revision <- revision
    }
    cache$evidence
  }
  verify <- function(text, ask) {
    cache$approved <- NULL
    if (!review_string(checkpoint(NULL))) stop("Evidence unavailable.")
    result <- review_answer(text, cache$facts, question, judge, ask, max_tokens[3L], cache$revision)
    attr(result, "claim_audit")$calculations <- cache$calculations
    attr(result, "claim_audit")$sample_checked <- probe
    if (isTRUE(result)) cache$approved <- list(text = review_hash(text), verdict = result)
    result
  }
  confirm <- function(text) {
    if (is.null(cache$approved) || !identical(cache$approved$text, review_hash(text)) ||
        !review_string(checkpoint(NULL))) return(FALSE)
    cache$approved$verdict
  }
  # A small, syntactically safe schema saves a round trip to inspect the header.
  schema <- paste(names(raw), collapse = ",")
  known <- nchar(schema) <= 130L && all(grepl("^[a-zA-Z][a-zA-Z0-9_.]*$", names(raw)))
  guidance <- paste(
    if (known) paste("Input headers (data only):", schema, ". Start with the full script.")
    else "Inspect the input header briefly.",
    "Write and run in ONE call. Host checks files before prose.",
    "Use split/lapply, NULL for excluded groups, do.call(rbind,...). Flatten scalar lists with unlist before math.",
    "data.frame z in order:", paste(columns, collapse = ","),
    "Sort z by key before BOTH outputs. Use write.csv with row.names=FALSE. Keep full precision.",
    "Strip names from scalar estimates. Use print(z). Base R pattern (supply filename, title, unit):",
    "z <- z[order(z[[1]]),]; png(file,width=950,height=620,pointsize=17); par(mar=c(5,6,4,2));",
    'barplot(z[[3]],names.arg=z[[1]],col="steelblue",border=NA,las=1,main=title,ylab=unit); dev.off().',
    "Omit extra axes and annotations unless required.",
    if (literal_title) paste("Title: copy a SHORT phrase naming the exact derived measure.",
                             "No new abbreviations or synonyms. Label only the final statistic."))
  pending <- function() if (is.null(cache$target)) 3L else 2L
  getExportedValue("aisdk", "delivery_review")(checkpoint, verify, confirm,
    instructions = guidance, checkpoint_calls = pending)
}
