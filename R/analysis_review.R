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
#' with tools. The second pair allows a correction. With a supporting
#' aisdk version, a specific artifact defect may use that pair for a last
#' repair. The required report and final verification stay reserved.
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
#' @param comparison Optional self-contained question specifying an
#'   alternative calculation with the same group keys, sample counts
#'   and unit. Supply the method, never the answer. Two separate reference
#'   calls must agree. Budget two additional checks within the existing
#'   limit. The report must identify the alternative leader and value
#'   in one sentence beginning with the word Alternative.
#' @param invariants Up to three named, trusted host functions of the input
#'   that return changed data frames with the same columns. Requires
#'   \code{probe = TRUE}. Use short, non-sensitive descriptions as names.
#'   Each transformation must preserve every reported count and value.
#'   All programs must demonstrate this on separate copies. Never
#'   supply model-generated functions or accept them from a worker.
#' @param inspect_source Explicitly send all original records, per-key
#'   counts, nonmissing cardinalities, intermediate observations and
#'   subset results to the prose judge for per-span counterexample checks.
#'   Defaults to FALSE. Only opt in for data suitable for disclosure.
#'   Source review rejects unsupported column types, more than 500 rows,
#'   20 columns or 24000 encoded bytes. Supply a runner that executes
#'   untrusted R in a fresh offline sandbox. A generated challenge can
#'   reject a claim but cannot grant approval. On a three-way reference
#'   split this mode allows one additional independent tie-break within
#'   the existing shared request cap. Two references must agree across
#'   all probes. The worker never breaks a tie. With probe enabled,
#'   additionally remove one record from each of up to four groups
#'   with three or more records and compare both programs on each input.
#'   The audit distinguishes source rows linked by key, tested predicates,
#'   successful planted controls, and group probes shared by the report.
#'   Only scalar comparisons, missingness and duplicate tests within
#'   cited keys are supported for direct record assertions. Other tests
#'   cannot justify release. A second reader (referee) receives the task,
#'   draft, evidence summaries and proposed challenges for a semantic veto.
#'   Reserve two calls for verification within the original limit.
#' @param record_queries Experimental typed observation protocol. Requires
#'   \code{inspect_source = TRUE} and a group column. For a single explicit
#'   nonnegative integer group key below a billion, ask for a column,
#'   predicate and quantifier. The host resolves positions, checks raw
#'   records and changes the tested column to require an opposite outcome
#'   in the sandbox. Supports missingness, duplicates and comparisons
#'   with zero. The audit stores the observation and witness separately.
#'   Broad, ambiguous or unsupported assertions can still be refused.
#'   The second reader retains its veto. Disabled by default.
#' @param propositions Opt in to host-compiled English source assertions
#'   and evidence-addressed review. Requires record_queries, numeric
#'   group keys and a separate reviewer context. Supports one explicit
#'   group and field per raw assertion, with a count, presence or absence
#'   predicate. For example, "In group 7, cost has 3 distinct values."
#'   Excludes comparison and invariant reports. At most 32 spans. Both
#'   readers must agree to release. An unsubstantiated objection leaves
#'   the report unverified. Stored judgments can quote parts of the text.
#'   Explicit original-group count requests in the supported grammar
#'   (at most eight) are computed before drafting. A separate, independently
#'   verified exact count is required for each requested selector. Coverage
#'   records can include the matching task sentence. Other requests still
#'   require both readers and may be misunderstood.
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
#'   With subset replay, matching count words in a literal chart label
#'   prompt an extra scope check during caption review. This heuristic
#'   cannot catch all dynamically constructed labels or replace a review
#'   of charts rendered on other data.
#'   Unsupported designs and ambiguous reviews can block delivery.
#'   Comparison and replay requirements must be registered by the host.
#'   Checks for explicit admissions of missing work and the additional
#'   report structure assume English prose. Keep the principal measurement
#'   and extra calculation in separate sentences. The audit includes
#'   \code{alternative} and \code{replay} span flags when enabled.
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
                            probe = FALSE, literal_title = TRUE,
                            comparison = NULL, invariants = list(), inspect_source = FALSE,
                            record_queries = FALSE, propositions = FALSE) {
  if (!all(c("delivery_review", "verify_prose") %in% getNamespaceExports("aisdk")) ||
      !"checkpoint_calls" %in% names(formals(getExportedValue("aisdk", "delivery_review")))) {
    stop("Update aisdk to a version with delivery_review() and verify_prose().")
  }
  if (!is.logical(probe) || length(probe) != 1L || is.na(probe) ||
      !is.logical(inspect_source) || length(inspect_source) != 1L || is.na(inspect_source) ||
      !is.logical(record_queries) || length(record_queries) != 1L || is.na(record_queries) ||
      !is.logical(propositions) || length(propositions) != 1L || is.na(propositions) ||
      (propositions && (!record_queries || !is.null(comparison) || length(invariants) > 0L)) ||
      (record_queries && (!inspect_source || is.null(group))) ||
      !is.logical(literal_title) || length(literal_title) != 1L || is.na(literal_title) ||
      !is.function(artifacts) || !is.function(runner) || !review_string(question) ||
      !review_string(unit) || !is.character(columns) || length(columns) != 3L ||
      anyDuplicated(columns) || anyNA(columns) || any(!nzchar(columns)) ||
      !is.numeric(tolerance) || length(tolerance) != 1L || !is.finite(tolerance) ||
      tolerance < 0 || !is.numeric(max_tokens) || length(max_tokens) != 3L ||
      any(!is.finite(max_tokens) | max_tokens <= 0 | max_tokens != floor(max_tokens))) {
    stop("Invalid analysis review settings.")
  }
  if (!is.null(comparison) && (!review_string(comparison) || nchar(comparison) > 1500L)) {
    stop("Supply a short, self-contained comparison question.")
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
  if (propositions && !is.numeric(raw[[group]])) stop("Propositions require numeric keys.")
  if (inspect_source) review_records(raw, data.frame(group = character()), group)
  original <- review_hash(raw)
  controls <- review_controls(raw, invariants, probe)
  if (!identical(review_hash(source_data()), original)) stop("Source changed.")
  checks <- names(controls)
  control_id <- if (length(checks)) review_hash(controls)
  samples <- if (probe) c(list(review_sample(raw), review_sample(raw, alternate = TRUE)), controls)
  ablate <- if (probe && inspect_source) review_ablate(raw, group)
  if (length(ablate)) {
    samples <- c(samples, unname(lapply(ablate, function(i) raw[-i, , drop = FALSE])))
  }
  groups <- if (!is.null(group)) unique(as.character(raw[[group]]))
  observed <- if (!is.null(group)) sum(!is.na(groups)) else NA_integer_
  cache <- new.env(parent = emptyenv())
  jobs <- if (propositions) proposition_requirements(question, names(raw), group)
  display_facts <- function(display) {
    # Keep evidence IDs in key order. Sort only the writer's view by rank.
    display$rows <- display$rows[order(display$rows$rank), , drop = FALSE]
    display$rows <- review_display_rows(display$rows, question)
    display$rows$row <- NULL
    display$weakest_n <- NULL
    names(display)[names(display) == "qualified"] <- "qualified_groups"
    names(display)[names(display) == "observed"] <- "observed_groups"
    if (!is.null(display$comparison)) {
      alt <- display$comparison$facts$rows
      # The additional contract requests leaders only. The judge keeps
      # every row. Do not invite uncited secondary rankings in the draft.
      display$comparison$facts <- review_display_rows(alt[alt$rank == 1, c("group", "value", "rank")], question)
    }
    review_json(display)
  }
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
          "Collect each eligible key AND its result in one row. Drop NULL rows before binding.")))
      }
      attr(actual, "sample") <- cache$subset
    }
    if (!review_invariant(actual, checks, tolerance)) {
      return(list(feedback = "A required input transformation changed your table. Correct the calculation."))
    }
    if (is.null(cache$target)) {
      if (is.null(ask)) return(NULL)
      resolve <- function(reader, instruction) {
        # Re-entering this live review after interruption must not discard
        # completed independent runs or ask a different question in their place.
        key <- review_hash(instruction)
        if (is.null(cache$attempts[[key]])) {
          value <- review_reference(raw, paste(question, instruction), reader, runner, ask,
                                    max_tokens[1L], samples, capture = inspect_source,
                                    positive = TRUE, allowed_groups = groups)
          cache$attempts[[key]] <- value
        }
        cache$attempts[[key]]
      }
      target <- resolve(model, "")
      cache$calculations <- 1L
      if (!is.null(review_mismatch(actual, target, tolerance))) {
        second <- resolve(referee, paste("Build eligible records explicitly before summarizing.",
                                         "Check the unit counted and every eligibility boundary."))
        cache$calculations <- 2L
        if (!is.null(review_mismatch(second, target, tolerance))) {
          # Alternate back to model on the third calculation for cross-model
          # diversity and lower latency before falling back to referee.
          third <- resolve(model, paste("Implement from first principles with explicit loops.",
                                        "Verify each filter and the units of intermediate results."))
          cache$calculations <- 3L
          if (is.null(review_mismatch(third, second, tolerance))) {
            target <- second
          } else if (!is.null(review_mismatch(third, target, tolerance))) {
            if (!inspect_source) stop("Independent calculations disagree.")
            # A fresh context sees the schema, never any candidate values.
            # Require a unique match, including the independently replayed subsets.
            audit <- resolve(referee, paste(
              "Three implementations disagree. Derive the exact bounds and eligible set first.",
              "Use a different decomposition. Do not stop scanning at the first invalid observation.",
              "Preserve input units and check the scale of the final statistic."))
            cache$calculations <- 4L
            target <- review_consensus(audit, list(target, second, third), tolerance)
          }
        }
      }
      if (any(target$value <= 0) || (!is.null(group) && !all(as.character(target$group) %in% groups))) {
        stop("Reference outside the supported design.")
      }
      if (!review_invariant(target, checks, tolerance)) stop("Reference violates an invariant.")
      cache$facts <- review_facts(target, observed, unit)
      if (length(checks)) cache$facts$verified_replays <- checks
      if (inspect_source) cache$records <- review_records(raw, target, group)
      if (propositions) {
        cache$properties <- review_compute_properties(
          raw, attr(target, "code", exact = TRUE), target, group, runner, tolerance, columns
        )
      }
      cache$target <- target
      cache$attempts <- NULL
    }
    difference <- review_mismatch(actual, cache$target, tolerance)
    if (!is.null(difference)) return(list(feedback = difference))
    if (inspect_source) {
      cache$detected <- review_controls_detected(actual, cache$target, tolerance)
      for (i in seq_along(ablate)) {
        at <- 2L + length(checks) + i
        cache$detected <- cache$detected + review_controls_detected(
          cache$subset[[at]], attr(cache$target, "sample")[[at]], tolerance)
      }
    }
    fingerprint <- function() review_hash(list(original, question, control_id, cache$facts, cache$records,
      item[["revision"]], script_id, item[["table"]], item[["plot"]]))
    revision <- fingerprint()
    if (!identical(revision, cache$revision)) {
      if (is.null(ask)) return(NULL)
      cache$approved <- NULL
      if (!identical(cache$reading_for, revision)) {
        cache$reading <- new.env(parent = emptyenv())
        cache$reading_for <- revision
      }
      reclassify <- if (inspect_source) function() {
        if (is.null(cache$operation_check)) {
          fresh <- review_reference(raw, paste(question,
            "Compute independently. Label the mathematical statistic even when implemented manually."),
            referee, runner, ask, max_tokens[1L], samples)
          cache$calculations <- cache$calculations + 1L
          if (!is.null(review_mismatch(fresh, cache$target, tolerance))) {
            stop("Independent operation check disagrees.")
          }
          cache$operation_check <- attr(fresh, "operation", exact = TRUE) %||% "unknown"
        }
        cache$operation_check
      }
      issue <- review_visual(item[["plot"]], cache$target, question, unit, vision,
                             ask, max_tokens[2L], caption, columns[[1L]], literal_title,
                             if (probe) item[["script"]], c(observed, nrow(raw)), cache$reading,
                             reclassify, properties = if (propositions) cache$properties)
      if (is.null(issue) && !is.null(comparison) && is.null(cache$facts$comparison)) {
        cache$facts$comparison <- review_comparison(raw, comparison, cache$target, observed, unit,
          list(model, referee), runner, ask, max_tokens[1L], samples, tolerance, checks)
        cache$calculations <- cache$calculations + 2L
        revision <- fingerprint()
      }
      if (is.null(issue) && length(jobs) && is.null(cache$observation_brief)) {
        cache$observation_brief <- proposition_brief(jobs, raw, group, runner)
      }
      cache$evidence <- if (is.null(issue)) {
        paste("The host verified the table and rendered chart by independent calculation.",
              "Files finished. Return short plain prose with exactly the requested findings.",
              "Use each ranked row as a unit. Keep its group key, n, measurement and rank together.",
              "Use keys only. No aliases. Put each requested result in a short standalone sentence.",
              "Read gaps from behind_leader in gap_unit. Copy formatted numbers exactly. Keep trailing zeros.",
              "Omit all unrequested rows and calculations. No preface, headings or equations.",
              "If asked for a limitation, label it explicitly. State in one sentence how a specific",
              "rule limits the scope and what the result cannot tell us. Distinguish exclusion",
              "from display versus exclusion from a calculation. Avoid causal claims.",
              if (inspect_source) paste(
                review_interpretation(question),
                "Answer each requested interpretation directly. Separate it from the limitation.",
                "For the limitation use the exact scope in the task and a consequence outside that scope.",
                "State what the rule does and what it cannot establish. Use short words from the task.",
                "Do not turn a cutoff into a claim about the entire group or a different outcome.",
                "Avoid explanations about why the input has its observed values.",
                "Name a specific unobserved quantity outside the scope, avoiding absolute statements.",
                "Give conditional rules as conditions, not events. Do not assert actual omissions,",
                "necessity, impossibility or a change of denominator unless verified at that level.",
                "Keep the input record, intermediate unit and final statistic distinct.",
                "State exactly what the output measures. Do not attribute properties to an",
                "unmeasured quantity. Check whether the same observations permit the opposite.",
                "Keep explicit group keys beside their results. Omit unrequested rank numbers.",
                "Limit factual numbers to the requested output. Omit unrequested comparisons."
              ) else "",
              if (!is.null(comparison)) paste("Put the second result in one sentence beginning with the prefix Alternative:",
                "State its method, winning group and value from comparison.facts, and whether the leader changes.",
                "Report only the alternative leaders here. No other groups or headings.") else "",
              if (length(checks)) paste("The host reran your script on the verified_replays.",
                "Describe what was changed and state the unchanged result. Claim no other actions.") else "",
              if (propositions) paste(
                "Separate observations from interpretation. If a raw count is requested,",
                "compute it on original input before filtering. Give each in its own sentence",
                "with Group and numeric key, exact column name, count in digits and predicate.",
                "Use precise terms such as missing, distinct, positive or zero values.",
                "Never add unrequested raw claims. Use plain English without Markdown.",
                if (!is.null(cache$properties) && isTRUE(cache$properties$structure$all_rows_equal_n) &&
                    length(cache$properties$structure$exhaustive_splits) > 0L)
                  sprintf("Host partition check: all %d original rows are included across groups (0 rows excluded by group assignment). Do not claim the grouping rule excludes input rows; state what the statistic cannot establish.",
                          cache$properties$structure$total_rows) else "",
                if (!is.null(cache$properties) && length(cache$properties$structure$crosstabs))
                  "Host structure check: discrete input columns crossed with group have multiple levels inside each group; do not equate a group key with one level." else ""),
              display_facts(cache$facts), "Revision", revision,
              if (length(jobs)) cache$observation_brief,
              if (length(checks)) paste(
                "MANDATORY final sentence. Report the host's actual check(s):",
                paste(names(invariants), collapse = ", "),
                "and explicitly say the result stayed unchanged. This is separate from the limitation",
                "and the alternative. Count it in the length limit."
              ) else "", sep = "\n")
      } else list(feedback = issue)
      cache$revision <- revision
    }
    cache$evidence
  }
  verify <- function(text, ask) {
    cache$approved <- NULL
    if (!review_string(checkpoint(NULL))) stop("Evidence unavailable.")
    result <- review_answer(text, cache$facts, question, judge, ask, max_tokens[3L], cache$revision,
                            cache$records, if (inspect_source) raw, if (inspect_source) runner,
                            if (inspect_source) referee, record_queries, propositions,
                            properties = if (propositions) cache$properties,
                            code = if (propositions) attr(cache$target, "code", exact = TRUE))
    attr(result, "claim_audit")$calculations <- cache$calculations
    attr(result, "claim_audit")$sample_checked <- probe
    if (inspect_source) {
      audit <- attr(result, "claim_audit")
      audit$gate_controls <- cache$detected
      audit$group_probes <- length(ablate)
      audit$probe_id <- review_hash(list(original, ablate, cache$subset))
      attr(result, "claim_audit") <- audit
    }
    if (length(checks)) attr(result, "claim_audit")$replay_count <- length(checks)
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
  numeric_key <- !is.null(group) && is.numeric(raw[[group]])
  guidance <- paste(
    if (known) paste("Input headers (data only):", schema) else "Inspect the input header briefly.",
    "Write AND run the script in ONE call. Files first.",
    "Emit eligible key and result together.",
    "Use data.frame for mixed types. Drop NULLs. Check ties.",
    "Data frame z:", paste(columns, collapse = ","),
    if (numeric_key) "Preserve the numeric key type. z[[1]] <- as.numeric(as.character(z[[1]]));",
    "z <- z[order(z[[1]]),]; write.csv(z,file,row.names=FALSE); print(z). Keep full precision.",
    "png(file,width=1050,height=650,pointsize=17); par(mar=c(5,6,4,2));",
    'barplot(z[[3]],names.arg=z[[1]],col="steelblue",border=NA,las=1,main=title,ylab=axis); dev.off().',
    "Value axis: FINAL statistic with units, one short line.",
    "Separate labels from ticks.",
    "No fixed data or assertions of observed numbers in scripts.",
    if (probe) "Omit sample/group counts and number words (e.g. 'two') from titles and axes.",
    if (literal_title) "Title: short phrase in task words naming the DERIVED outcome (not just raw inputs). No new words.")
  pending <- function() {
    2L + as.integer(is.null(cache$target)) +
      2L * as.integer(!is.null(comparison) && is.null(cache$facts$comparison))
  }
  getExportedValue("aisdk", "delivery_review")(checkpoint, verify, confirm,
    reserve = if (inspect_source) 2L else 1L, instructions = guidance, checkpoint_calls = pending)
}
