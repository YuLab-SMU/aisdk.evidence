# Mechanical citation-grounding expectation for aisdk agent evals.

#' Expect Grounded Citations
#'
#' Test that an agent response is *mechanically* grounded in a capR evidence
#' digest: the response must validate against the digest contract
#' ([capR::cap_validate_response()]), and each claim must cite at least one
#' evidence field id, all of which are **selected** (disclosed) fields in the
#' digest manifest. This mirrors capR's own agent grounding logic
#' (`capr_agent_grounding`).
#'
#' A disclosed field can be cited next to an invented interpretation.
#' Supply `support` to check each full statement against its cited evidence.
#' A trusted rule can bind a source revision, units and an exact statement.
#' The caller is responsible for those rules and for keeping all report
#' assertions in the contract's `claims` array. This expectation does not
#' classify free prose outside that array.
#'
#' @param response The agent response: an R list or JSON string matching the
#'   `cap.contract_response.v1` shape (`claims`, each with `id`, `text`,
#'   `evidence`).
#' @param digest A [capR::cap_digest()] object the response must be grounded
#'   in.
#' @param min_grounded_ratio Minimum fraction of claims that must be grounded
#'   (default 1: every claim). A response with zero claims asserts nothing
#'   and counts as fully grounded (ratio 1) for the citation metric alone.
#' @param info Additional information for the failure message.
#' @param support Optional trusted, read-only function of the complete
#'   claim text, its unique cited field IDs and the digest. Only claims
#'   with disclosed citations can reach the function. When set, require
#'   at least one claim, unique nonempty IDs and TRUE for every claim
#'   regardless of `min_grounded_ratio`. Errors fail the check. Never
#'   evaluate model code in this callback.
#' @return Invisibly, a list with `passed`, `ratio`, `claims`,
#'   `grounded_claims`, `ungrounded_claim_ids`, `undisclosed_citations`, and
#'   the raw `validation` result. With `support`, also includes
#'   `supported_claims` and `unsupported_claim_ids`. The ratio continues to
#'   measure citation coverage only.
#' @examples
#' digest <- capR::cap_digest(data.frame(x = 1:5), budget = 400)
#' field_id <- vapply(
#'   Filter(function(f) isTRUE(f$selected), digest$manifest$fields),
#'   function(f) f$fieldId, character(1)
#' )[[1]]
#' response <- list(
#'   claims = list(
#'     list(id = "claim-1", text = "5 rows", evidence = list(field_id))
#'   ),
#'   evidence = list(), warnings = list(), requests = list()
#' )
#' try(expect_grounded_citations(response, digest))
#' @export
expect_grounded_citations <- function(response,
                                      digest,
                                      min_grounded_ratio = 1,
                                      info = NULL,
                                      support = NULL) {
  if (!is.null(support) && !is.function(support)) {
    rlang::abort("`support` must be a function or NULL.")
  }
  if (!inherits(digest, "cap_digest")) {
    rlang::abort("`digest` must be a `cap_digest` from capR::cap_digest().")
  }

  info_text <- if (!is.null(info)) paste0("\nInfo: ", info) else ""

  # cap_validate_response() normalizes both R lists and JSON strings.
  validation <- tryCatch(
    capR::cap_validate_response(digest, response),
    error = function(e) e
  )

  fail <- function(message, result) {
    if (requireNamespace("testthat", quietly = TRUE)) {
      testthat::expect(FALSE, message)
    } else {
      stop(message)
    }
    invisible(result)
  }

  if (inherits(validation, "error")) {
    return(fail(
      sprintf(
        "Response failed capR contract validation.\nError: %s%s",
        conditionMessage(validation), info_text
      ),
      list(passed = FALSE, ratio = NA_real_, validation = validation)
    ))
  }

  if (!isTRUE(validation$ok)) {
    error_lines <- vapply(
      validation$errors %||% list(),
      function(err) {
        sprintf(
          "- [%s] %s%s",
          err$code %||% "error",
          err$message %||% "",
          if (!is.null(err$fieldId)) sprintf(" (fieldId: %s)", err$fieldId) else ""
        )
      },
      character(1)
    )
    return(fail(
      sprintf(
        "Response failed capR contract validation (digest %s).\n%s%s",
        validation$digestId %||% "<unknown>",
        paste(error_lines, collapse = "\n"),
        info_text
      ),
      list(passed = FALSE, ratio = NA_real_, validation = validation)
    ))
  }

  # Mechanical grounding, mirroring capR:::capr_agent_grounding(): a claim is
  # grounded iff it cites >= 1 evidence id and every cited id is a *selected*
  # field in the digest manifest.
  claims <- validation$normalizedResponse$claims %||% list()
  citations <- citation_rows(claims, digest)
  grounded <- citations$grounded
  disclosed <- citations$disclosed
  claim_evidence <- citations$claim_evidence
  ungrounded_ids <- vapply(
    which(!grounded),
    function(i) claims[[i]]$id %||% sprintf("claim-index-%d", i),
    character(1)
  )
  undisclosed <- setdiff(
    unique(unlist(claim_evidence, use.names = FALSE)),
    disclosed
  )

  total <- length(claims)
  ratio <- if (total == 0L) 1 else sum(grounded) / total
  passed <- ratio >= min_grounded_ratio

  message <- sprintf(
    paste0(
      "Ungrounded citations.\nGrounded: %d/%d claims (ratio %.2f, required ",
      ">= %.2f)\nUngrounded claim ids: %s\nUndisclosed cited field ids: %s%s"
    ),
    sum(grounded), total, ratio, min_grounded_ratio,
    if (length(ungrounded_ids)) paste(ungrounded_ids, collapse = ", ") else "(none)",
    if (length(undisclosed)) paste(undisclosed, collapse = ", ") else "(none)",
    info_text
  )

  extra <- list()
  if (!is.null(support)) {
    checked <- assess_claim_support(claims, citations, digest, support)
    supported <- checked$supported
    ids <- checked$ids
    passed <- passed && total > 0L && all(supported)
    extra <- list(supported_claims = as.integer(sum(supported)),
                  unsupported_claim_ids = unname(ids[!supported]))
    if (!passed) {
      message <- sprintf(
        "Claim support failed. Supported %d of %d. Check claim positions %s.%s",
        sum(supported), total,
        if (total) paste(which(!supported), collapse = ", ") else "(empty report)",
        info_text
      )
    }
  }

  if (requireNamespace("testthat", quietly = TRUE)) {
    testthat::expect(passed, message)
  } else if (!passed) {
    stop(message)
  }

  invisible(c(list(
    passed = passed,
    ratio = ratio,
    claims = total,
    grounded_claims = as.integer(sum(grounded)),
    ungrounded_claim_ids = as.character(ungrounded_ids),
    undisclosed_citations = as.character(undisclosed),
    validation = validation
  ), extra))
}
