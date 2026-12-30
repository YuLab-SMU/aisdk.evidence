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
#' @param support Optional trusted function of each full claim text, cited IDs
#'   and current digest, as in [expect_grounded_citations()]. Only submissions
#'   passing this check reach capR and its transcript. All submissions,
#'   including rejections, count toward a separate submission limit equal to
#'   the session's max_turns. Other capR limits still apply. Clients cannot
#'   supply rules. This covers submitted claims only. Check the actual answer
#'   again before publishing it.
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
                                ..., support = NULL) {
  if (!is.null(support) && !is.function(support)) {
    rlang::abort("`support` must be a function or NULL.")
  }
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
    if (!is.null(support) && identical(tool$name, "capr_submit_claims")) {
      tool <- guard_submissions(tool, session, support)
    }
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

# Fail-closed input normalization for the one-shot server entry point,
# mirroring the capR CLI's posture: a data frame or a .csv path, never
# arbitrary R sources.
evidence_serve_input <- function(input) {
  if (is.data.frame(input)) {
    return(input)
  }
  if (is.character(input) && length(input) == 1L && !is.na(input)) {
    if (!grepl("\\.csv$", input, ignore.case = TRUE)) {
      rlang::abort(c(
        "`input` must be a data frame or a path to a .csv file.",
        x = "Refusing to evaluate or deserialize arbitrary R input.",
        i = "Load other formats yourself and pass the data frame."
      ))
    }
    if (!file.exists(input)) {
      rlang::abort(sprintf("CSV file not found: %s", input))
    }
    return(utils::read.csv(
      input,
      check.names = FALSE,
      stringsAsFactors = FALSE
    ))
  }
  rlang::abort("`input` must be a data frame or a path to a .csv file.")
}

#' Serve a capR Evidence Session over MCP stdio (Blocking)
#'
#' One-shot entry point for MCP clients that launch stdio servers from a
#' command line — OpenAI Codex, Claude Code, Claude Desktop, or any other
#' MCP host. Builds an [evidence_mcp_server()] over `input` and immediately
#' starts the blocking stdio loop, so the whole server fits in one
#' `Rscript -e` invocation. Server logs go to stderr; stdout carries only
#' JSON-RPC.
#'
#' Input is fail-closed like the capR CLI: a data frame or a `.csv` path.
#' Other formats must be loaded by the host first — this entry point never
#' evaluates or deserializes arbitrary R input.
#'
#' @section Connecting OpenAI Codex:
#' Register once (or edit `~/.codex/config.toml`):
#'
#' ```sh
#' codex mcp add capr-evidence -- Rscript -e \
#'   "aisdk.evidence::evidence_mcp_serve('data/orders.csv')"
#' ```
#'
#' ```toml
#' [mcp_servers.capr_evidence]
#' command = "Rscript"
#' args = ["-e", "aisdk.evidence::evidence_mcp_serve('data/orders.csv')"]
#' ```
#'
#' Then verify with `/mcp` inside a Codex session. Pair it with an
#' `AGENTS.md` note telling Codex to answer data questions only through the
#' `capr_*` tools (see the README for a ready-made snippet).
#'
#' @section Connecting Claude Code:
#' ```sh
#' claude mcp add capr-evidence -- Rscript -e \
#'   "aisdk.evidence::evidence_mcp_serve('data/orders.csv')"
#' ```
#'
#' @param input A data frame, or a path to a `.csv` file read with
#'   `utils::read.csv(check.names = FALSE)`.
#' @inheritParams evidence_mcp_server
#' @param ... Additional arguments passed to [evidence_mcp_server()] and on
#'   to [capR::cap_agent_session()].
#' @return Invisibly, the underlying `capr_agent_session` after the client
#'   disconnects — its [capR::cap_agent_transcript()] records everything the
#'   model saw and requested.
#' @examples
#' \dontrun{
#' # As launched by an MCP client config:
#' aisdk.evidence::evidence_mcp_serve("data/orders.csv")
#' }
#' @export
evidence_mcp_serve <- function(input,
                               question = NULL,
                               budget = 800,
                               policy = capR::cap_policy(),
                               name = "capr-evidence",
                               version = "0.1.0",
                               ...) {
  x <- evidence_serve_input(input)
  server <- evidence_mcp_server(
    x,
    question = question,
    budget = budget,
    policy = policy,
    name = name,
    version = version,
    ...
  )
  server$listen()
  invisible(attr(server, "capr_session"))
}
