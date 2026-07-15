# MCP exposure of capR evidence sessions (Suggests-guarded on aisdk.mcp).

#' Expose a capR Evidence Session as an MCP Server
#'
#' Wraps an object in a [capR::cap_agent_session()] and exposes it through an
#' `aisdk.mcp` MCP server: the four capR agent tools (`capr_read_digest`,
#' `capr_request_fields`, `capr_submit_claims`, `capr_session_status`) are
#' registered as MCP tools, and the session's bounded digest text is published
#' as a `capr://digest/<digest id>` resource. Any MCP client (or another
#' `aisdk` agent via `aisdk.mcp`'s client) can then read the digest, request
#' gated follow-up fields, and submit citable claims — while the host keeps
#' the policy gate and the transcript.
#'
#' Requires the suggested package `aisdk.mcp`.
#'
#' @param x Object to disclose through the evidence session (e.g. a data
#'   frame).
#' @param question Optional question passed to [capR::cap_agent_session()].
#' @param budget Token budget for the session digest.
#' @param policy A [capR::cap_policy()] governing disclosure.
#' @param name MCP server name.
#' @param version MCP server version string.
#' @param ... Additional arguments passed to [capR::cap_agent_session()]
#'   (e.g. `max_turns`, `adapter`, `registry`).
#' @return An `aisdk.mcp::McpServer`, **not yet listening** — the caller
#'   decides when (and whether) to call `server$listen()`. The underlying
#'   `capr_agent_session` is attached as `attr(server, "capr_session")` so the
#'   host can inspect the transcript (e.g. with
#'   [capR::cap_agent_transcript()]). The digest resource's `read_fn` always
#'   serves the session's *current* digest text, so gate-approved follow-up
#'   disclosures are reflected.
#' @examples
#' \donttest{
#' if (requireNamespace("aisdk.mcp", quietly = TRUE)) {
#'   server <- evidence_mcp_server(
#'     data.frame(x = 1:5, api_token = "sk_test_123"),
#'     question = "How many rows?",
#'     budget = 400
#'   )
#'   names(server$tools)
#'   session <- attr(server, "capr_session")
#'   # server$listen() # blocking; caller decides
#' }
#' }
#' @export
evidence_mcp_server <- function(x,
                                question = NULL,
                                budget = 800,
                                policy = capR::cap_policy(),
                                name = "capr-evidence",
                                version = "0.1.0",
                                ...) {
  if (!aisdk::ensure_companion_package(
    "mcp",
    reason = "to expose capR evidence sessions as MCP tools"
  )) {
    rlang::abort(c(
      "evidence_mcp_server() requires the companion package {aisdk.mcp}.",
      i = paste0("Install it with ", aisdk::companion_install_hint("mcp"), ".")
    ))
  }

  session <- capR::cap_agent_session(
    x,
    question = question,
    budget = budget,
    policy = policy,
    ...
  )

  server <- aisdk.mcp::create_mcp_server(name = name, version = version)

  for (tool in capR::cap_aisdk_tools(session)) {
    server$add_tool(tool)
  }

  digest_id <- session$digest$manifest$digestId %||% "unknown"
  server$add_resource(
    uri = paste0("capr://digest/", digest_id),
    name = paste0(name, "-digest"),
    description = sprintf(
      paste0(
        "Bounded, policy-gated capR evidence digest %s. The digest text is ",
        "the only authorized evidence about the session's source object."
      ),
      digest_id
    ),
    mime_type = "text/plain",
    read_fn = function() session$digest$text
  )

  attr(server, "capr_session") <- session
  server
}
