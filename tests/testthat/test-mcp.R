# MCP exposure (Suggests-guarded; runs when aisdk.mcp is installed locally).

test_that("evidence_mcp_server registers the capr tools and digest resource without listening", {
  skip_if_not_installed("aisdk.mcp")

  df <- data.frame(x = 1:5, api_token = rep("sk_test_123", 5))
  server <- evidence_mcp_server(
    df,
    question = "How many rows?",
    budget = 400,
    name = "capr-evidence-test"
  )

  expect_s3_class(server, "McpServer")
  expect_identical(server$name, "capr-evidence-test")

  # The four capR agent tools are registered.
  expect_setequal(
    names(server$tools),
    c(
      "capr_read_digest", "capr_request_fields",
      "capr_submit_claims", "capr_session_status"
    )
  )

  # The session rides along for host-side transcript inspection.
  session <- attr(server, "capr_session")
  expect_s3_class(session, "capr_agent_session")

  # Exactly one digest resource, addressed by digest id, whose read_fn
  # serves the session's current digest text.
  expect_length(server$resources, 1L)
  uri <- names(server$resources)[[1]]
  expect_identical(uri, paste0("capr://digest/", session$digest$manifest$digestId))

  resource <- server$resources[[uri]]
  expect_identical(resource$mimeType, "text/plain")
  text <- resource$read_fn()
  expect_identical(text, session$digest$text)
  expect_match(text, "cap digest", fixed = TRUE)
  expect_false(grepl("sk_test_123", text, fixed = TRUE))
})
