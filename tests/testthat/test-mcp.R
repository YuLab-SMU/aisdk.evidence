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

test_that("evidence_serve_input is fail-closed about input formats", {
  df <- data.frame(x = 1:3)
  expect_identical(evidence_serve_input(df), df)

  csv <- tempfile(fileext = ".csv")
  on.exit(unlink(csv), add = TRUE)
  utils::write.csv(df, csv, row.names = FALSE)
  loaded <- evidence_serve_input(csv)
  expect_s3_class(loaded, "data.frame")
  expect_identical(loaded$x, df$x)

  rds <- tempfile(fileext = ".rds")
  on.exit(unlink(rds), add = TRUE)
  saveRDS(df, rds)
  expect_error(evidence_serve_input(rds), "Refusing to evaluate")
  expect_error(
    evidence_serve_input(tempfile(fileext = ".csv")),
    "CSV file not found"
  )
  expect_error(evidence_serve_input(42L), "data frame or a path")
  expect_error(evidence_serve_input(NULL), "data frame or a path")
})

test_that("evidence_mcp_serve rejects bad input before any server exists", {
  expect_error(evidence_mcp_serve(list(a = 1)), "data frame or a path")
  expect_error(
    evidence_mcp_serve("script.R"),
    "Refusing to evaluate"
  )
})

test_that("a served session answers MCP messages end to end", {
  skip_if_not_installed("aisdk.mcp")

  csv <- tempfile(fileext = ".csv")
  on.exit(unlink(csv), add = TRUE)
  utils::write.csv(
    data.frame(x = 1:5, api_token = rep("sk_test_123", 5)),
    csv,
    row.names = FALSE
  )

  server <- evidence_mcp_server(
    evidence_serve_input(csv),
    question = "How many rows?",
    budget = 400
  )

  init <- server$process_message(jsonlite::toJSON(
    list(
      jsonrpc = "2.0", id = 1L, method = "initialize",
      params = list(
        protocolVersion = "2024-11-05",
        capabilities = structure(list(), names = character(0)),
        clientInfo = list(name = "codex-test", version = "0")
      )
    ),
    auto_unbox = TRUE
  ))
  expect_identical(init$id, 1L)
  expect_null(init$error)

  server$process_message(jsonlite::toJSON(
    list(jsonrpc = "2.0", method = "notifications/initialized"),
    auto_unbox = TRUE
  ))

  listed <- server$process_message(jsonlite::toJSON(
    list(jsonrpc = "2.0", id = 2L, method = "tools/list"),
    auto_unbox = TRUE
  ))
  tool_names <- vapply(listed$result$tools, `[[`, character(1), "name")
  expect_setequal(
    tool_names,
    c(
      "capr_read_digest", "capr_request_fields",
      "capr_submit_claims", "capr_session_status"
    )
  )

  called <- server$process_message(jsonlite::toJSON(
    list(
      jsonrpc = "2.0", id = 3L, method = "tools/call",
      params = list(
        name = "capr_read_digest",
        arguments = structure(list(), names = character(0))
      )
    ),
    auto_unbox = TRUE
  ))
  expect_null(called$error)
  digest_text <- called$result$content[[1]]$text
  expect_match(digest_text, "cap digest", fixed = TRUE)
  expect_false(grepl("sk_test_123", digest_text, fixed = TRUE))
})

test_that("MCP checks the whole statement against current disclosed fields before submission", {
  skip_if_not_installed("aisdk.mcp")
  skip_if_not_installed("jsonlite")
  source <- data.frame(x = 1:5)
  expect_error(evidence_mcp_server(source, support = TRUE), "function")
  server <- evidence_mcp_server(source, max_turns = 3, support = function(text, ids, digest) {
    if (text == "unchecked") stop("private failure details")
    identical(text, "5 rows") && identical(ids, "f1:table@shape#base") &&
      identical(digest, attr(server, "capr_session")$digest)
  })
  session <- attr(server, "capr_session")
  send <- function(text) {
    claim <- list(id = "size", text = text, evidence = list("f1:table@shape#base"))
    request <- list(jsonrpc = "2.0", id = 1, method = "tools/call",
                    params = list(name = "capr_submit_claims",
                                  arguments = list(claims = list(claim))))
    reply <- server$process_message(jsonlite::toJSON(request, auto_unbox = TRUE))
    jsonlite::fromJSON(reply$result$content[[1L]]$text)
  }
  for (text in c("5 rows because 3 went missing", "unchecked")) {
    result <- send(text)
    expect_false(result$ok)
    expect_identical(result$validationErrors$code, "unsupported_claims")
    expect_false(grepl("private|missing", jsonlite::toJSON(result, auto_unbox = TRUE)))
    expect_length(session$turns, 0L)
  }
  expect_true(send("5 rows")$ok)
  expect_identical(send("5 rows")$validationErrors$code, "submission_limit")
  expect_length(session$turns, 1L)
})
