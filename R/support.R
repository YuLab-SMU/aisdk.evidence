# Separate field disclosure from the evidential support for a proposition.
citation_rows <- function(claims, digest) {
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
  list(disclosed = disclosed, claim_evidence = claim_evidence, grounded = grounded)
}

assess_claim_support <- function(claims, citations, digest, support) {
  grounded <- citations$grounded
  claim_evidence <- citations$claim_evidence
  scalar <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))
  ids <- vapply(claims, function(x) if (scalar(x$id)) trimws(x$id) else "", "")
  repeated <- duplicated(ids) | duplicated(ids, fromLast = TRUE)
  supported <- vapply(seq_along(claims), function(i) {
    text <- claims[[i]]$text
    if (!grounded[i] || !nzchar(ids[i]) || repeated[i] || !scalar(text)) return(FALSE)
    tryCatch(isTRUE(support(text, claim_evidence[[i]], digest)), error = function(e) FALSE)
  }, TRUE)
  list(ids = ids, supported = supported)
}

# Keep the original tool and session private to this closure. Only approved
# submissions reach capR. Never log a synthetic claim to represent a rejection.
guard_submissions <- function(submit, session, support) {
  force(submit)
  force(session)
  force(support)
  state <- new.env(parent = emptyenv())
  state$attempts <- 0L
  reject <- function(code) {
    sprintf(paste0('{"ok":false,"outcome":"invalid_response",',
                   '"schema":"capr.agent_tool_result.v1","tool":"capr_submit_claims",',
                   '"validationErrors":[{"code":"%s"}]}'), code)
  }
  aisdk::tool(
    submit$name,
    paste("Submit all claims with disclosed field IDs. The host checks every full statement.",
          "Remove unsupported explanations. An empty submission cannot pass."),
    parameters = submit$parameters,
    execute = function(claims) {
      if (state$attempts >= session$max_turns) return(reject("submission_limit"))
      state$attempts <- state$attempts + 1L
      digest <- session$digest
      ok <- tryCatch({
        response <- list(claims = claims, evidence = list(), warnings = list(), requests = list())
        validated <- capR::cap_validate_response(digest, response)
        rows <- validated$normalizedResponse$claims
        if (!isTRUE(validated$ok) || !length(rows) || length(rows) != length(claims)) {
          FALSE
        } else {
          checked <- assess_claim_support(rows, citation_rows(rows, digest), digest, support)
          all(checked$supported) && identical(session$digest, digest)
        }
      }, error = function(e) FALSE)
      if (!isTRUE(ok)) return(reject("unsupported_claims"))
      submit$run(list(claims = claims))
    },
    layer = submit$layer, meta = submit$meta
  )
}
