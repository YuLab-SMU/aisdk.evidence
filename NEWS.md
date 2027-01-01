# aisdk.evidence (development version)

* With source inspection enabled, the experimental option
  `analysis_review(record_queries = TRUE, ...)` asks the judge for a single
  group key, field, predicate and quantifier. The host binds source positions
  and verifies opposite outcomes in isolation. Rule references resolve to
  exact task sentences. This mode is off by default.
  A veto preserves the result of a valid observation plan. The audit field
  `observation_holds` records whether the measured predicate holds, with
  `NA` for unverified predicates. A successful check cannot reverse a veto.

* `analysis_review()` budgets for independent calculation, plot review,
  drafting and one verified correction. It supplies a bounded schema and
  checks explicit sample counts, simple rank statements, unsupported
  premises and unusually small plot labels before release.
* `analysis_review()` compares grouped results with a separately generated
  R calculation, checks a rendered bar chart and audits free prose before
  delivery. `docker_reference()` executes reference programs in a disposable
  offline container. This workflow is separate from capR disclosure controls.

# aisdk.evidence 0.1.0

* First release. Bridges the `capR` evidence runtime into the `aisdk`
  toolkit:
  * `evidence_semantic_adapter()`: a semantic adapter for data frames whose
    identity/schema/summary/preview callbacks are backed by bounded, redacted
    `capR::cap_digest()` evidence packs, with a fail-closed
    `validate_action()` policy gate. Registered with the core semantic
    registry on load via the `aisdk.semantic_registry_registrars` option.
  * `evidence_mcp_server()`: exposes a `capR::cap_agent_session()` as MCP
    tools (`capr_read_digest`, `capr_request_fields`, `capr_submit_claims`,
    `capr_session_status`) and a `capr://digest/<id>` resource through
    `aisdk.mcp` (suggested).
  * `evidence_mcp_serve()`: the blocking one-shot stdio entry point for MCP
    client configs — OpenAI Codex (`codex mcp add` / `config.toml`), Claude
    Code, Claude Desktop. Fail-closed input (data frame or `.csv` path
    only; never evaluates arbitrary R); returns the session invisibly on
    disconnect for transcript inspection.
  * A bundled `capr-evidence` skill teaching agents the digest / request /
    cite / submit-claims workflow; registered with the core skill roots on
    load.
  * `expect_grounded_citations()`: a mechanical, citation-based grounding
    expectation for agent evals, the deterministic counterpart of `aisdk`'s
    LLM-judge `expect_no_hallucination()`.
