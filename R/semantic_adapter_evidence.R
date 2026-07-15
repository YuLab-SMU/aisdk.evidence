# Evidence-backed semantic adapter -------------------------------------------
#
# The highest-leverage seam between aisdk and capR: every aisdk surface that
# describes, previews, or summarizes a data frame (context object cards,
# `inspect_r_object()`, semantic renders) is routed through a bounded,
# redacted capR digest instead of raw values. Disclosure goes through capR,
# not around it.

# Bounded digest-once cache. Keyed by object address; the cache holds a
# strong reference to the object, so R's copy-on-modify guarantees a hit at
# the same address is the same, unmodified object (any modification through
# another binding forces a copy at a new address). `identical()` guards the
# rare address-reuse case after the cached binding is evicted.
.evidence_digest_cache <- new.env(parent = emptyenv())

.evidence_cache_limit <- 32L

#' Compute (or Reuse) the capR Digest for an Object
#'
#' Digest-once helper backing every adapter callback. Digests are cached per
#' object identity and budget in a bounded environment cache, so one context
#' build does not recompute the digest for each callback.
#'
#' @param x Object to digest (typically a data frame).
#' @param budget Token budget for the digest. Defaults to the
#'   `aisdk.evidence.budget` option (400 tokens), deliberately small: the
#'   digest is a bounded card, not a dump.
#' @param policy A `capR::cap_policy()`. Defaults to the standard policy.
#' @return A `cap_digest` object.
#' @keywords internal
evidence_digest_for <- function(x, budget = NULL, policy = NULL) {
  budget <- as.integer(budget %||% getOption("aisdk.evidence.budget", 400L))
  if (!length(budget) || is.na(budget) || budget <= 0L) {
    budget <- 400L
  }
  key <- paste0(rlang::obj_address(x), "|", budget)

  hit <- .evidence_digest_cache[[key]]
  if (!is.null(hit) && identical(hit$obj, x)) {
    return(hit$digest)
  }

  digest <- capR::cap_digest(
    x,
    budget = budget,
    policy = policy %||% capR::cap_policy()
  )

  keys <- ls(.evidence_digest_cache, all.names = TRUE)
  if (length(keys) >= .evidence_cache_limit) {
    rm(list = keys, envir = .evidence_digest_cache)
  }
  assign(key, list(obj = x, digest = digest), envir = .evidence_digest_cache)

  digest
}

#' @keywords internal
evidence_clear_digest_cache <- function() {
  rm(
    list = ls(.evidence_digest_cache, all.names = TRUE),
    envir = .evidence_digest_cache
  )
  invisible(NULL)
}

#' @keywords internal
evidence_selected_field_ids <- function(digest) {
  fields <- digest$manifest$fields %||% list()
  vapply(
    Filter(function(f) isTRUE(f$selected), fields),
    function(f) f$fieldId,
    character(1)
  )
}

#' @keywords internal
evidence_deferred_field_ids <- function(digest) {
  fields <- digest$manifest$fields %||% list()
  vapply(
    Filter(function(f) !isTRUE(f$selected), fields),
    function(f) f$fieldId,
    character(1)
  )
}

#' @keywords internal
evidence_available_on_request_message <- function(digest) {
  deferred <- evidence_deferred_field_ids(digest)
  if (!length(deferred)) {
    return(paste0(
      "Row-level detail is not disclosed inline. All fields of this capR ",
      "digest are already disclosed; there is nothing further to request."
    ))
  }
  paste0(
    "Row-level detail is not disclosed inline. It is available on request ",
    "through the capR policy gate: request field id(s) ",
    paste(sprintf("'%s'", deferred), collapse = ", "),
    " (see <available_on_request> in the digest text, e.g. via the ",
    "capr_request_fields tool)."
  )
}

# Fail-closed action policy ---------------------------------------------------

#' @keywords internal
.evidence_action_allow <- c(
  # aisdk core validates "inspect_object" before every object inspection
  # (aisdk/R/r_context_tools.R); the rest are bounded read/inspect verbs.
  "inspect_object", "inspect", "describe", "summary", "summarize",
  "peek", "preview", "slice", "read", "context_card", "digest", "glimpse"
)

#' @keywords internal
.evidence_action_deny <- list(
  write = c(
    "write", "assign", "mutate", "modify", "set", "update", "delete",
    "remove", "insert", "append", "overwrite", "save"
  ),
  execute = c(
    "execute", "exec", "eval", "run", "call", "source", "system", "shell"
  ),
  expensive = c(
    "full_scan", "materialize", "export", "download", "upload", "dump",
    "print_all", "collect"
  )
)

#' @keywords internal
evidence_validate_action <- function(obj, action) {
  action_chr <- as.character(action %||% "")
  action_chr <- if (length(action_chr) && !is.na(action_chr[[1]])) {
    tolower(trimws(action_chr[[1]]))
  } else {
    ""
  }

  if (nzchar(action_chr) && action_chr %in% .evidence_action_allow) {
    return(list(
      status = "allow",
      reason = paste0(
        "Bounded read: disclosure happens through the capR digest ",
        "(policy-gated, redacted), never raw values."
      ),
      category = "read",
      expensive = FALSE
    ))
  }

  for (category in names(.evidence_action_deny)) {
    verbs <- .evidence_action_deny[[category]]
    matched <- action_chr %in% verbs |
      any(vapply(verbs, function(v) startsWith(action_chr, paste0(v, "_")), logical(1)))
    if (isTRUE(any(matched))) {
      return(list(
        status = "deny",
        reason = sprintf(
          paste0(
            "Denied by the capR policy gate: '%s' is a %s-category action. ",
            "Evidence-managed objects only support bounded reads; use ",
            "capR::cap_gate()/cap_authorize_execution() for anything else."
          ),
          action_chr, category
        ),
        category = category,
        expensive = identical(category, "expensive")
      ))
    }
  }

  # Fail closed: unknown actions are denied. This intentionally replaces the
  # allow-by-default behaviour of aisdk's built-in adapters.
  list(
    status = "deny",
    reason = sprintf(
      paste0(
        "Denied by the capR policy gate: unrecognized action '%s' on an ",
        "evidence-managed object (fail-closed). Allowed bounded reads: %s."
      ),
      action_chr, paste(.evidence_action_allow, collapse = ", ")
    ),
    category = "unknown",
    expensive = FALSE
  )
}

# The adapter ------------------------------------------------------------------

#' Evidence-Backed Semantic Adapter for Data Frames
#'
#' Build the `capR`-backed semantic adapter that `aisdk.evidence` registers
#' with the core `aisdk` semantic registry on load. It supports data frames
#' (including inheriting classes such as `tbl_df`) and wins over `aisdk`'s
#' built-in generic adapter by priority, so any `aisdk` surface that describes
#' or previews a data frame — context object cards, `inspect_r_object()`,
#' `describe_semantic_object()` — sees a bounded, redacted, citable
#' [capR::cap_digest()] instead of raw cell values.
#'
#' @details
#' Callback behaviour:
#' * `describe_identity()` / `describe_schema()` / `render_summary()` /
#'   `render_inspection()` derive from the digest manifest and digest text.
#'   Values beyond what the digest's own renderers disclose (which mask
#'   sensitive columns) never appear.
#' * `peek()` returns the bounded digest text; `slice()` returns the digest's
#'   "available on request" message instead of rows, so row-level disclosure
#'   goes through the capR gate, not around it.
#' * `estimate_cost()` maps the digest manifest budget and per-field
#'   `estimatedCost` entries.
#' * `provenance()` surfaces the capR resolution sidecar (adapter id/version,
#'   fingerprint algorithm).
#' * `validate_action()` is fail-closed: bounded read/inspect actions are
#'   allowed; write-, execute-, and expensive-category actions — and any
#'   unknown action — are denied with a reason naming the capR policy gate.
#'   This closes the allow-by-default gap of the built-in adapters.
#'
#' Digests are computed once per object (bounded identity-keyed cache), with
#' budget `getOption("aisdk.evidence.budget", 400L)`.
#'
#' @param priority Numeric dispatch priority. The default (100) is above
#'   `aisdk`'s built-in generic adapter (-1000), so this adapter wins for
#'   data frames.
#' @return A `SemanticAdapter` object (see [aisdk::create_semantic_adapter()]).
#' @examples
#' adapter <- evidence_semantic_adapter()
#' adapter$supports(data.frame(x = 1))
#' adapter$validate_action(data.frame(x = 1), "execute")$status
#' @export
evidence_semantic_adapter <- function(priority = 100) {
  aisdk::create_semantic_adapter(
    name = "capr-evidence",
    supports = function(obj) is.data.frame(obj),
    capabilities = c(
      "identity", "schema", "semantics", "preview", "budget_estimate",
      "safety_checks", "provenance", "citations"
    ),
    priority = priority,
    describe_identity = function(obj) {
      digest <- evidence_digest_for(obj)
      manifest <- digest$manifest
      list(
        class = class(obj),
        typeof = typeof(obj),
        digest_id = manifest$digestId,
        source_label = manifest$source$label,
        source_type = manifest$source$sourceType,
        fingerprint = digest$fingerprint
      )
    },
    describe_schema = function(obj) {
      digest <- evidence_digest_for(obj)
      list(
        kind = "capr_digest",
        source_type = digest$manifest$source$sourceType,
        rows = nrow(obj),
        columns = ncol(obj),
        column_names = names(obj),
        disclosed_fields = evidence_selected_field_ids(digest),
        available_on_request = evidence_deferred_field_ids(digest)
      )
    },
    describe_semantics = function(obj) {
      digest <- evidence_digest_for(obj)
      budget <- digest$manifest$budget %||% list()
      list(
        summary = sprintf(
          paste0(
            "capR evidence digest %s: %d field(s) disclosed under policy, ",
            "%d available on request; budget %s/%s tokens. Digest text is ",
            "the only authorized evidence; cite field ids."
          ),
          digest$manifest$digestId %||% "<unknown>",
          length(evidence_selected_field_ids(digest)),
          length(evidence_deferred_field_ids(digest)),
          budget$used %||% "?", budget$requested %||% "?"
        )
      )
    },
    peek = function(obj, budget = NULL) {
      # Bounded digest field renderings (shape/columns); sensitive values are
      # masked by capR's own renderers. `budget` is aisdk's token hint.
      digest <- evidence_digest_for(obj, budget = budget)
      digest$text
    },
    slice = function(obj, ...) {
      # No rows, by design: row-level detail must be requested through the
      # capR gate (<available_on_request>), not sliced around it.
      digest <- evidence_digest_for(obj)
      evidence_available_on_request_message(digest)
    },
    list_accessors = function(obj) {
      c("capR::cap_digest", "capR::cap_agent_session", "capR::cap_gate")
    },
    estimate_cost = function(obj) {
      digest <- evidence_digest_for(obj)
      budget <- digest$manifest$budget %||% list()
      fields <- digest$manifest$fields %||% list()
      per_field <- vapply(
        fields,
        function(f) as.numeric(f$estimatedCost %||% NA_real_),
        numeric(1)
      )
      names(per_field) <- vapply(fields, function(f) f$fieldId, character(1))
      list(
        tokens = budget$estimated,
        tokens_used = budget$used,
        tokens_requested = budget$requested,
        tokenizer = budget$tokenizer,
        field_estimated_cost = as.list(per_field),
        compute = "local_cheap",
        io = "none"
      )
    },
    provenance = function(obj) {
      digest <- evidence_digest_for(obj)
      sidecar <- digest$provenance %||% list()
      list(
        adapter = "capr-evidence",
        package = "aisdk.evidence",
        capr_adapter_id = sidecar$adapter_id,
        capr_adapter_version = sidecar$adapter_version,
        fingerprint_algorithm = sidecar$fingerprint_algorithm,
        capr_version = sidecar$capr_version,
        fingerprint = digest$fingerprint
      )
    },
    validate_action = evidence_validate_action,
    render_summary = function(obj, name = NULL) {
      digest_text <- tryCatch(
        evidence_digest_for(obj)$text,
        error = function(e) {
          sprintf(
            "capR digest unavailable (%s); no raw values are disclosed.",
            class(e)[[1]]
          )
        }
      )
      header <- sprintf(
        "**capR Evidence Digest**%s",
        if (!is.null(name)) sprintf(" for `%s`", name) else ""
      )
      paste(c(header, "", digest_text), collapse = "\n")
    },
    render_inspection = function(obj, name = NULL, head_rows = 6) {
      # `head_rows` is deliberately not honoured with raw rows: inspection
      # stays bounded to the digest text plus the request-path message.
      digest <- evidence_digest_for(obj)
      paste(
        c(
          sprintf("Variable: %s", name %||% "<unnamed>"),
          sprintf("Type: %s", paste(class(obj), collapse = ", ")),
          "",
          digest$text,
          "",
          evidence_available_on_request_message(digest)
        ),
        collapse = "\n"
      )
    }
  )
}

# Registrar --------------------------------------------------------------------

#' @keywords internal
# Exact registrar shape expected by aisdk::apply_semantic_extension_registrars:
# called as registrar(registry = registry, include_workflow_hints = <flag>).
evidence_semantic_registrar <- function(registry, include_workflow_hints = TRUE) {
  registry$register(evidence_semantic_adapter())
  invisible(registry)
}
