# Fail-closed validate_action + digest-backed callbacks.

test_that("write/execute/expensive/unknown actions are denied, bounded reads allowed", {
  df <- data.frame(x = 1:3)

  # Through the real aisdk seam (the one inspect_r_object() etc. use).
  denied <- aisdk::validate_semantic_action(df, action = "execute")
  expect_identical(denied$status, "deny")
  expect_identical(denied$adapter, "capr-evidence")
  expect_identical(denied$category, "execute")
  expect_match(denied$reason, "capR policy", fixed = TRUE)

  written <- aisdk::validate_semantic_action(df, action = "write_csv")
  expect_identical(written$status, "deny")
  expect_identical(written$category, "write")

  expensive <- aisdk::validate_semantic_action(df, action = "full_scan")
  expect_identical(expensive$status, "deny")
  expect_identical(expensive$category, "expensive")
  expect_true(isTRUE(expensive$expensive))

  # Fail closed: unknown actions are denied too.
  unknown <- aisdk::validate_semantic_action(df, action = "frobnicate")
  expect_identical(unknown$status, "deny")
  expect_identical(unknown$category, "unknown")
  expect_match(unknown$reason, "fail-closed", fixed = TRUE)

  # Bounded reads stay allowed — including the action aisdk core validates
  # before every object inspection.
  allowed <- aisdk::validate_semantic_action(df, action = "inspect_object")
  expect_identical(allowed$status, "allow")
  expect_identical(allowed$category, "read")

  expect_identical(
    aisdk::validate_semantic_action(df, action = "peek")$status,
    "allow"
  )
})

test_that("inspect_r_object end-to-end: allowed, bounded, and digest-backed", {
  envir <- new.env()
  assign("df", data.frame(x = 1:5, api_token = rep("sk_test_123", 5)), envir = envir)

  out <- aisdk::inspect_r_object("df", detail = "summary", envir = envir)
  expect_type(out, "character")
  expect_match(out, "capR Evidence Digest", fixed = TRUE)
  expect_false(grepl("sk_test_123", out, fixed = TRUE))
})

test_that("slice discloses the request path, never rows", {
  df <- data.frame(x = 1:50, y = replicate(50, paste(sample(letters, 20, TRUE), collapse = "")))
  adapter <- evidence_semantic_adapter()

  sliced <- adapter$slice(df)
  expect_type(sliced, "character")
  expect_match(sliced, "available on request|nothing further to request")
  # None of the actual y values leak through slice.
  expect_false(any(vapply(df$y, function(v) grepl(v, sliced, fixed = TRUE), logical(1))))
})

test_that("estimate_cost maps the digest manifest budget and per-field estimatedCost", {
  df <- data.frame(x = 1:5)
  adapter <- evidence_semantic_adapter()

  cost <- adapter$estimate_cost(df)
  expect_true(is.numeric(cost$tokens) || is.integer(cost$tokens))
  expect_true(length(cost$field_estimated_cost) >= 1)
  expect_true(all(nzchar(names(cost$field_estimated_cost))))
})

test_that("provenance surfaces the capR sidecar (adapter id/version, fingerprint algorithm)", {
  df <- data.frame(x = 1:5)
  adapter <- evidence_semantic_adapter()

  prov <- adapter$provenance(df)
  expect_identical(prov$package, "aisdk.evidence")
  expect_identical(prov$capr_adapter_id, "org.capr.table")
  expect_true(nzchar(prov$capr_adapter_version))
  expect_match(prov$fingerprint_algorithm, "sha256")
})

test_that("digests are computed once per object (identity-keyed cache)", {
  aisdk.evidence:::evidence_clear_digest_cache()
  df <- data.frame(x = 1:5)

  d1 <- aisdk.evidence:::evidence_digest_for(df)
  d2 <- aisdk.evidence:::evidence_digest_for(df)
  expect_identical(d1, d2)
  expect_length(
    ls(aisdk.evidence:::.evidence_digest_cache, all.names = TRUE), 1L
  )

  # A structurally different object gets its own digest entry.
  other <- data.frame(a = letters[1:3], b = 3:1, c = runif(3))
  d3 <- aisdk.evidence:::evidence_digest_for(other)
  expect_false(identical(d1$fingerprint, d3$fingerprint))
  expect_length(
    ls(aisdk.evidence:::.evidence_digest_cache, all.names = TRUE), 2L
  )
})
