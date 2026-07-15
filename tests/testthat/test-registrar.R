# .onLoad seams: registrar option (exactly once) + evidence-routed description.

count_evidence_registrars <- function() {
  registrars <- getOption("aisdk.semantic_registry_registrars", list())
  if (!is.list(registrars)) registrars <- list(registrars)
  sum(vapply(
    registrars,
    function(f) isTRUE(attr(f, "aisdk_evidence_registrar")),
    logical(1)
  ))
}

test_that("registrar is present in the option exactly once", {
  expect_identical(count_evidence_registrars(), 1L)
})

test_that("reloading (.onLoad again) does not double-append the registrar", {
  old <- getOption("aisdk.semantic_registry_registrars")
  withr::defer(options(aisdk.semantic_registry_registrars = old))

  aisdk.evidence:::.onLoad(NULL, "aisdk.evidence")
  aisdk.evidence:::.onLoad(NULL, "aisdk.evidence")

  expect_identical(count_evidence_registrars(), 1L)
})

test_that("skill root is appended to aisdk.skill_roots exactly once", {
  skills_dir <- system.file("skills", package = "aisdk.evidence")
  expect_true(nzchar(skills_dir))

  old <- getOption("aisdk.skill_roots")
  withr::defer(options(aisdk.skill_roots = old))

  aisdk.evidence:::.onLoad(NULL, "aisdk.evidence")
  aisdk.evidence:::.onLoad(NULL, "aisdk.evidence")

  roots <- getOption("aisdk.skill_roots", character(0))
  expect_identical(sum(roots == skills_dir), 1L)
})

test_that("describe_semantic_object routes data frames through the evidence adapter and never leaks values", {
  secret <- "sk_test_123"
  df <- data.frame(x = 1:5, api_token = rep(secret, 5))

  desc <- aisdk::describe_semantic_object(df, name = "df")

  expect_identical(desc$adapter, "capr-evidence")
  expect_identical(desc$schema$kind, "capr_digest")
  expect_true(length(desc$schema$disclosed_fields) >= 1)

  # The secret value must never appear anywhere in the structured payload
  # nor in the rendered summary/inspection strings.
  flat <- paste(deparse(desc), collapse = "\n")
  expect_false(grepl(secret, flat, fixed = TRUE))

  summary_text <- aisdk::semantic_render_summary(df, name = "df")
  expect_false(grepl(secret, summary_text, fixed = TRUE))
  expect_match(summary_text, "capR Evidence Digest", fixed = TRUE)
  expect_match(summary_text, "masked", fixed = TRUE)

  inspection_text <- aisdk::semantic_render_inspection(df, name = "df")
  expect_false(grepl(secret, inspection_text, fixed = TRUE))
})

test_that("bounded lengths hold even for large objects", {
  big <- data.frame(
    id = seq_len(1000),
    payload = replicate(1000, paste(sample(letters, 40, TRUE), collapse = "")),
    api_key = rep("sk_live_9999", 1000),
    stringsAsFactors = FALSE
  )

  summary_text <- aisdk::semantic_render_summary(big, name = "big")
  inspection_text <- aisdk::semantic_render_inspection(big, name = "big")
  desc <- aisdk::describe_semantic_object(big, name = "big")

  # A raw print of `big` would be tens of thousands of characters; the
  # digest-backed renders stay bounded by the token budget.
  expect_lt(nchar(summary_text), 4000L)
  expect_lt(nchar(inspection_text), 4000L)
  expect_lt(nchar(paste(deparse(desc$preview), collapse = "")), 8000L)
  expect_false(grepl("sk_live_9999", summary_text, fixed = TRUE))
  expect_false(grepl("sk_live_9999", inspection_text, fixed = TRUE))
})
