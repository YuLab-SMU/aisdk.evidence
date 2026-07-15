# expect_grounded_citations(): offline, deterministic grounding metric.

canned_digest <- function() {
  # budget 300 leaves the row-sample field undisclosed (<available_on_request>),
  # giving us both a selected and an unselected field id to test against.
  capR::cap_digest(
    data.frame(x = 1:5, api_token = rep("sk_test_123", 5)),
    budget = 300,
    policy = capR::cap_policy()
  )
}

selected_ids <- function(digest) {
  vapply(
    Filter(function(f) isTRUE(f$selected), digest$manifest$fields),
    function(f) f$fieldId,
    character(1)
  )
}

unselected_ids <- function(digest) {
  vapply(
    Filter(function(f) !isTRUE(f$selected), digest$manifest$fields),
    function(f) f$fieldId,
    character(1)
  )
}

response_with <- function(evidence, id = "claim-1") {
  list(
    claims = list(list(id = id, text = "The table has 5 rows.", evidence = as.list(evidence))),
    evidence = list(),
    warnings = list(),
    requests = list()
  )
}

test_that("a response citing a selected field id passes", {
  digest <- canned_digest()
  good <- response_with(selected_ids(digest)[[1]])

  result <- expect_grounded_citations(good, digest)
  expect_true(result$passed)
  expect_identical(result$ratio, 1)
  expect_identical(result$grounded_claims, 1L)
})

test_that("a JSON-string response is normalized and passes too", {
  digest <- canned_digest()
  good_json <- sprintf(
    '{"claims":[{"id":"claim-1","text":"5 rows","evidence":["%s"]}],
      "evidence":[],"warnings":[],"requests":[]}',
    selected_ids(digest)[[1]]
  )

  result <- expect_grounded_citations(good_json, digest)
  expect_true(result$passed)
})

test_that("citing an undisclosed field fails with the field id named in the message", {
  digest <- canned_digest()
  undisclosed <- unselected_ids(digest)
  expect_gte(length(undisclosed), 1L)

  bad <- response_with(undisclosed[[1]])
  expect_failure(
    expect_grounded_citations(bad, digest),
    message = undisclosed[[1]],
    fixed = TRUE
  )
})

test_that("a claim with no evidence is ungrounded and named in the message", {
  digest <- canned_digest()
  bare <- response_with(character(0), id = "claim-uncited")

  expect_failure(
    expect_grounded_citations(bare, digest),
    message = "claim-uncited",
    fixed = TRUE
  )
})

test_that("min_grounded_ratio relaxes the threshold", {
  digest <- canned_digest()
  mixed <- list(
    claims = list(
      list(id = "claim-1", text = "5 rows.", evidence = list(selected_ids(digest)[[1]])),
      list(id = "claim-2", text = "Uncited.", evidence = list())
    ),
    evidence = list(),
    warnings = list(),
    requests = list()
  )

  result <- expect_grounded_citations(mixed, digest, min_grounded_ratio = 0.5)
  expect_true(result$passed)
  expect_identical(result$ratio, 0.5)
  expect_identical(result$ungrounded_claim_ids, "claim-2")

  expect_failure(
    expect_grounded_citations(mixed, digest, min_grounded_ratio = 1)
  )
})

test_that("a response with zero claims asserts nothing and passes", {
  digest <- canned_digest()
  empty <- list(claims = list(), evidence = list(), warnings = list(), requests = list())

  result <- expect_grounded_citations(empty, digest)
  expect_true(result$passed)
  expect_identical(result$claims, 0L)
})
