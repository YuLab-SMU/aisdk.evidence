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

<!-- TODO: DESCRIPTION currently pins Remotes: xiayh0107/capR@agent/agentic-strategy-seams.
     Repoint it at xiayh0107/capR (main) once that branch merges. -->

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

### 4. The evidence workflow as a skill

The bundled `capr-evidence` skill (registered with `aisdk.skill_roots` on
load) teaches agents: digest text is the only evidence, cite exact field
ids, request only `<available_on_request>` ids, never retry denials, and
validate claims with `capr_submit_claims` before answering.

```r
create_auto_skill_registry()$get_skill("capr-evidence")
```

### 5. Mechanical grounding for evals

```r
digest <- capR::cap_digest(data.frame(x = 1:5), budget = 400)
response <- list(claims = list(list(
  id = "claim-1", text = "5 rows",
  evidence = list("f1:table@shape#base")
)), evidence = list(), warnings = list(), requests = list())

expect_grounded_citations(response, digest)  # deterministic, offline
```

## Family conventions

Part of the aisdk family: `main` keeps `Remotes:` for development; CRAN
snapshots are cut to a `cran` branch (see the family `AGENTS.md`). This
package never modifies aisdk core or other satellites — it only registers
into the extension seams core already exposes.
