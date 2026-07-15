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
#' This is the citation-based counterpart of `aisdk`'s LLM-judge
#' [aisdk::expect_no_hallucination()]: instead of asking a model whether the
#' response is supported by ground truth, it checks — deterministically and
#' offline — that every claim cites evidence the digest actually disclosed.
#' Use both: the judge catches unfaithful prose, the citation check catches
#' claims that cite nothing or cite undisclosed fields.
#'
#' @param response The agent response: an R list or JSON string matching the
#'   `cap.contract_response.v1` shape (`claims`, each with `id`, `text`,
#'   `evidence`).
#' @param digest A [capR::cap_digest()] object the response must be grounded
#'   in.
#' @param min_grounded_ratio Minimum fraction of claims that must be grounded
#'   (default 1: every claim). A response with zero claims asserts nothing
#'   and counts as fully grounded (ratio 1).
#' @param info Additional information for the failure message.
#' @return Invisibly, a list with `passed`, `ratio`, `claims`,
#'   `grounded_claims`, `ungrounded_claim_ids`, `undisclosed_citations`, and
#'   the raw `validation` result.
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
                                      info = NULL) {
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
  disclosed <- vapply(
    Filter(function(f) isTRUE(f$selected), digest$manifest$fields %||% list()),
    function(f) f$fieldId,
    character(1)
  )

  claim_evidence <- lapply(claims, function(claim) {
    unique(as.character(unlist(claim$evidence, use.names = FALSE)))
  })
  grounded <- vapply(
    seq_along(claims),
    function(i) {
      evidence <- claim_evidence[[i]]
      length(evidence) > 0L && all(evidence %in% disclosed)
    },
    logical(1)
  )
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

  if (requireNamespace("testthat", quietly = TRUE)) {
    testthat::expect(passed, message)
  } else if (!passed) {
    stop(message)
  }

  invisible(list(
    passed = passed,
    ratio = ratio,
    claims = total,
    grounded_claims = as.integer(sum(grounded)),
    ungrounded_claim_ids = as.character(ungrounded_ids),
    undisclosed_citations = as.character(undisclosed),
    validation = validation
  ))
}
