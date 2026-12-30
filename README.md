# aisdk.evidence

`capR` evidence packs, policy gates, and citations for the
[`aisdk`](https://github.com/YuLab-SMU/aisdk) toolkit.

`aisdk` hardens the host and bounds context by **tokens**;
[`capR`](https://github.com/xiayh0107/capR) bounds disclosure by **policy**
and makes claims **citable**. `aisdk.evidence` mounts capR into the aisdk
family so the two runtimes close each other's gaps:

| Gap in aisdk alone | What capR brings | What aisdk.evidence wires up |
|---|---|---|
| Context is bounded by tokens only: object cards and `inspect_r_object()` previews print raw head rows — including secrets — as long as they fit the budget | `cap_digest()`: a bounded, redacted, fingerprinted evidence pack; sensitive values are masked by the digest's own renderers | A semantic adapter (priority above the built-in default) so every data frame entering an aisdk session context is described through its digest, never its raw values |
| `validate_action()` is allow-by-default: adapters without an opinion allow everything | `cap_policy()` + `cap_gate()`: explicit, fail-closed disclosure policy | The adapter's `validate_action()` allows bounded reads and **denies** write/execute/expensive/unknown actions with a reason naming the capR policy gate |
| Claims are checked by an LLM judge (`expect_no_hallucination()`), which is probabilistic and needs a provider | `cap_validate_response()` + manifest field ids: claims carry machine-checkable citations | `expect_grounded_citations()`: a deterministic, offline grounding metric alongside the judge |

Plus two mounting points: capR agent sessions become **MCP tools/resources**
via `aisdk.mcp`, and agents can **learn the evidence workflow as a skill**.

## Installation

```r
# install.packages("pak")
pak::pak("YuLab-SMU/aisdk.evidence")
```


## Features

### 1. Bounded, redacted context for data objects

On load, the package registers `evidence_semantic_adapter()` with aisdk's
semantic registry (via the `aisdk.semantic_registry_registrars` option).
Anywhere aisdk describes a data frame, disclosure goes through capR:

```r
library(aisdk)
library(aisdk.evidence)

df <- data.frame(x = 1:5, api_token = "sk_test_123")
desc <- describe_semantic_object(df)
desc$adapter                  # "capr-evidence"
cat(semantic_render_summary(df, name = "df"))
# -> bounded digest text; api_token values arrive "[masked: sensitive name]",
#    the raw "sk_test_123" never enters the context.
```

### 2. Fail-closed action gate

```r
validate_semantic_action(df, action = "execute")$status  # "deny"
validate_semantic_action(df, action = "inspect_object")$status  # "allow"
# Unknown actions are denied too — the allow-by-default gap is closed.
```

### 3. capR sessions as MCP servers

```r
server <- evidence_mcp_server(df, question = "How many rows?", budget = 400)
names(server$tools)
# "capr_read_digest" "capr_request_fields" "capr_submit_claims" "capr_session_status"
session <- attr(server, "capr_session")  # host-side transcript access
# server$listen()  # blocking; the caller decides when to serve
```

#### Connect OpenAI Codex

`evidence_mcp_serve()` is the one-shot blocking entry point made for MCP
client configs (fail-closed input: a data frame or a `.csv` path — it never
evaluates arbitrary R). Register it once:

```sh
codex mcp add capr-evidence -- Rscript -e \
  "aisdk.evidence::evidence_mcp_serve('data/orders.csv')"
```

or in `~/.codex/config.toml` (project-scoped `.codex/config.toml` works in
trusted projects):

```toml
[mcp_servers.capr_evidence]
command = "Rscript"
args = ["-e", "aisdk.evidence::evidence_mcp_serve('data/orders.csv')"]
```

Verify with `/mcp` inside a Codex session, then add this to the project's
`AGENTS.md` so Codex uses the tools the way the gate expects:

```markdown
## Data access
Answer data questions ONLY through the capr-evidence MCP tools. Read the
digest first (capr_read_digest); it is the only authorized evidence. Cite
exact field ids in every claim. Request additional fields only if they are
listed under <available_on_request>, via capr_request_fields — denials are
final, never retry them. Validate claims with capr_submit_claims before
answering.
```

#### Connect Claude Code / Claude Desktop

```sh
claude mcp add capr-evidence -- Rscript -e \
  "aisdk.evidence::evidence_mcp_serve('data/orders.csv')"
```

### 4. The evidence workflow as a skill

The bundled `capr-evidence` skill (registered with `aisdk.skill_roots` on
load) teaches agents: digest text is the only evidence, cite exact field
ids, request only `<available_on_request>` ids, never retry denials, and
validate claims with `capr_submit_claims` before answering.

```r
create_auto_skill_registry()$get_skill("capr-evidence")
```

### 5. Check citations and the statements they support

```r
digest <- capR::cap_digest(data.frame(x = 1:5), budget = 400)
response <- list(claims = list(list(
  id = "claim-1", text = "5 rows",
  evidence = list("f1:table@shape#base")
)), evidence = list(), warnings = list(), requests = list())

expect_grounded_citations(response, digest)  # check disclosed IDs

data <- data.frame(x = 1:5)
support <- function(text, ids, source) {
  identical(ids, "f1:table@shape#base") &&
    identical(text, sprintf("%d rows", nrow(data)))
}
expect_grounded_citations(response, digest, support = support)
server <- evidence_mcp_server(data, budget = 400, support = support)
```

Use a trusted rule tied to the same source revision as the digest. In this
example the shape field supports the row count. An explanation for missing
rows needs separate evidence. The optional rule applies to every submitted
claim and rejects extra assertions in the same sentence. An agent could
still change its wording after submission. Verify the final answer at the
publication boundary as well.

## Family conventions

Part of the aisdk family: `main` keeps `Remotes:` for development; CRAN
snapshots are cut to a `cran` branch (see the family `AGENTS.md`). This
package never modifies aisdk core or other satellites — it only registers
into the extension seams core already exposes.

## Review an analysis before delivery

For a grouped analysis, provide a question, a trusted original data reader
and a callback that collects the current outputs. The callback returns
`NULL` until the outputs exist. Afterwards it supplies a data frame with
columns `group`, `n`, `value`, raw PNG bytes and a revision identifying the
inputs, script and outputs. Enforce any required clean replay there.
The worker should have access only to its own disposable workspace.

```r
policy <- analysis_review(
  data = read_original, question = request, artifacts = read_current_outputs,
  runner = docker_reference(local_image_id), model = independent_model,
  vision = vision_model, caption = caption_model, judge = text_model,
  unit = "km"
)
result <- analyst$run_isolated(
  request, allowed_tools = "terminal", review = policy,
  max_turns = 12, max_tool_calls = 28, max_tokens = 3200, timeout = 300,
  recover = TRUE
)
if (identical(result$task_state$status, "completed")) {
  print(result$task_state$details$claim_audit)
  cat(result$text)
}
```

Use a fresh policy per task. The model generating a new R calculation sees
the schema and question. Its code runs on the source in a separate offline
container. A host comparison covers every key, count and value. For solid
positive bars on white, pixel checks compare heights and baseline. The
vision model transcribes the chart without the expected rows. A separate
request checks the caption. The worker can revise rejected artifacts while
tools are open. Once checks pass, it writes its own conclusion without
tools. Every span needs supporting row IDs and the report must address the
question. Invalid or outdated approvals prevent release.

These checks can miss shared reasoning errors or misread a chart. Review
costs count toward the same budget. Use only data suitable for the models
and a trusted sandbox image. This opt-in workflow sends the task, schema,
aggregates, chart and prose to models and does not apply capR redaction.
See `?analysis_review` for the supported design and limits.

The policy needs a version of aisdk with the `checkpoint_calls` argument
to `delivery_review()`. With a 12-call limit the initial allocation leaves
five calls for work, three for reference code and the two chart checks,
and four for writing, approval, correction and a final check. A second
reference or repeated image check consumes work capacity. Finishing early
saves calls. If the next checks cannot fit, work stops without publishing
an unchecked answer. The task details include `report_reserve`, `draft_call`
and `first_review_call` when reached.

A short source schema can save a header inspection. Only simple column
names are included in the worker hint. The English-language checks for
counts, rank and unstated premises complement semantic review. They do
not parse all prose or establish causal or statistical significance.
