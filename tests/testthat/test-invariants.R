test_that("structural profile detects exhaustive splits and crossed factors", {
  d <- data.frame(
    group = c(rep(1, 4), rep(2, 4)),
    size = c(10, 20, 30, 40, 150, 160, 170, 180),
    listing = c(1, 1, 2, 2, 1, 1, 2, 2),
    score = c(1.1, 1.2, 1.3, 1.4, 2.1, 2.2, 2.3, 2.4)
  )
  target <- data.frame(group = c(1, 2), n = c(4L, 4L), value = c(1.25, 2.25))
  st <- review_structural_profile(d, target, "group")
  expect_true(st$all_rows_equal_n)
  expect_true(st$all_rows_in_qualified)
  expect_true("size" %in% names(st$exhaustive_splits))
  expect_true("listing" %in% names(st$crosstabs))
  expect_equal(st$crosstabs$listing$by_group[["1"]][["1"]], 2L)
  expect_equal(st$crosstabs$listing$by_group[["1"]][["2"]], 2L)
})

test_that("runtime perturbations discover subgroup-scale invariance and information loss", {
  # Within-branch normalized HHI: invariant to scaling branch 1 weights.
  d <- data.frame(
    group = rep(1:2, each = 6),
    branch = rep(c(1, 1, 1, 2, 2, 2), 2),
    p = c(1e-2, 1e-3, 1e-4, 1e-2, 1e-2, 1e-5,
          1e-2, 1e-2, 1e-2, 1e-3, 1e-4, 1e-2)
  )
  calc <- function(code, df) {
    do.call(rbind, lapply(split(df, df$group), function(g) {
      bs <- lapply(split(-log10(g$p), g$branch), function(w) sum((w / sum(w))^2))
      data.frame(group = g$group[1], n = length(bs), value = 100 * mean(unlist(bs)))
    }))
  }
  target <- calc("ref", d)
  props <- review_compute_properties(d, "ref", target, "group", calc)
  sub_entries <- Filter(function(e) identical(e$kind, "scale_subgroup"), props$entries)
  expect_true(length(sub_entries) >= 1L)
  expect_identical(sub_entries[[1L]]$outcome, "invariant")
  expect_gt(abs(sub_entries[[1L]]$meta$share_after - sub_entries[[1L]]$meta$share_before), 15)

  # Host contradiction check rejects inferring dominant branch or between-branch share.
  ce1 <- proposition_property_check(
    "This value indicates moderate spread rather than a single dominant branch.",
    props, "Evaluate within-branch concentration."
  )
  expect_false(is.null(ce1))
  expect_identical(ce1$property_kind, "scale_subgroup_invariant")

  ce2 <- proposition_property_check(
    "The sum of squared shares is largest when a few branches hold most of the weight.",
    props, "Evaluate within-branch concentration."
  )
  expect_false(is.null(ce2))

  # True denial of knowledge passes host property check.
  ok <- proposition_property_check(
    "This value does not measure whether a single branch holds most of the total weight.",
    props, "Evaluate within-branch concentration."
  )
  expect_null(ok)
})

test_that("runtime perturbations detect tail dependence and unshared-row dependence", {
  # Weighted half-weight threshold (depends on tail row weight).
  d_tail <- data.frame(
    group = rep(1:2, each = 5),
    centered = c(-1, -2, -3, -4, -5, 1, 2, 3, 4, 5),
    adjusted = c(0.01, 0.01, 0.01, 0.01, 0.01, 0.01, 0.01, 0.01, 0.01, 0.01)
  )
  calc_tail <- function(code, df) {
    do.call(rbind, lapply(split(df, df$group), function(g) {
      ord <- order(abs(g$centered))
      w <- -log10(g$adjusted[ord])
      val <- abs(g$centered[ord])[which(cumsum(w) >= sum(w) / 2)[1]]
      data.frame(group = g$group[1], n = nrow(g), value = val)
    }))
  }
  props_tail <- review_compute_properties(d_tail, "ref", calc_tail("ref", d_tail), "group", calc_tail)
  tail_entries <- Filter(function(e) identical(e$kind, "perturb_tail"), props_tail$entries)
  expect_true(length(tail_entries) >= 1L)
  expect_identical(tail_entries[[1L]]$outcome, "sensitive")
  ce_tail <- proposition_property_check(
    "Limitation: the half-total rule limits the comparison to the leading subset on each side.",
    props_tail, "Find half-weight magnitude."
  )
  expect_false(is.null(ce_tail))
  expect_identical(ce_tail$property_kind, "tail_sensitive")

  # Unshared rows in denominator (harmonic mean of reciprocal-position fractions).
  d_sh <- data.frame(
    group = c(rep(1, 6), rep(2, 6)),
    listing = c(1, 1, 1, 2, 2, 2, 1, 1, 1, 2, 2, 2),
    pathway = c(1, 2, 3, 1, 2, 4, 1, 2, 5, 1, 2, 6),
    position = c(1, 2, 3, 1, 2, 3, 1, 2, 3, 1, 2, 3)
  )
  calc_sh <- function(code, df) {
    do.call(rbind, lapply(split(df, df$group), function(g) {
      a <- g[g$listing == 1, ]
      b <- g[g$listing == 2, ]
      sh <- intersect(a$pathway, b$pathway)
      fa <- sum(1 / a$position[a$pathway %in% sh]) / sum(1 / a$position)
      fb <- sum(1 / b$position[b$pathway %in% sh]) / sum(1 / b$position)
      data.frame(group = g$group[1], n = length(sh), value = 200 * fa * fb / (fa + fb))
    }))
  }
  props_sh <- review_compute_properties(d_sh, "ref", calc_sh("ref", d_sh), "group", calc_sh)
  sh_entries <- Filter(function(e) identical(e$kind, "drop_unshared"), props_sh$entries)
  expect_true(length(sh_entries) >= 1L)
  expect_identical(sh_entries[[1L]]$outcome, "sensitive")
  ce_sh <- proposition_property_check(
    "Limitation: restricting the comparison to shared pathways limits its scope to those keys.",
    props_sh, "Compare two shortlists."
  )
  expect_false(is.null(ce_sh))
  expect_identical(ce_sh$property_kind, "unshared_sensitive")
})

test_that("unprompted compiler catches group-factor conflation, represented counts, and thresholds", {
  d <- data.frame(
    group = c(1, 1, 1, 2, 2, 2),
    listing = c(1, 2, 1, 1, 2, 2),
    branch = c(1, 2, 3, 1, 2, 2),
    members = c(1, 3, 4, 2, 5, 6)
  )
  st <- review_structural_profile(d, data.frame(group = 1:2, n = 3L, value = c(1, 2)), "group")

  # Group-factor conflation: "group 2 (negative, listing 2)" -> ne 2 expect none -> FALSE!
  p_conf <- proposition_compile_span("For group 2 (negative, listing 2), value is 2.00.",
                                     names(d), "group", d, st)
  expect_false(is.null(p_conf))
  expect_identical(p_conf$key, 2)
  expect_identical(p_conf$field, "listing")
  expect_identical(p_conf$op, "ne")
  expect_identical(p_conf$bound, 2)
  expect_identical(p_conf$expect, "none")

  runner <- function(code, frame) {
    env <- new.env(parent = globalenv())
    tmp <- tempfile()
    dir.create(tmp)
    on.exit(unlink(tmp, recursive = TRUE))
    old <- getwd()
    on.exit(setwd(old), add = TRUE)
    setwd(tmp)
    utils::write.csv(frame, "input.csv", row.names = FALSE)
    eval(parse(text = code), envir = env)
    utils::read.csv("result.csv", check.names = FALSE)
  }
  proof_conf <- proposition_test(p_conf, d, "group", runner)
  expect_false(proof_conf$holds)
  expect_equal(proof_conf$count, 1L)
  expect_equal(proof_conf$first, 4L)

  # Represented branches in unprompted prose
  p_br <- proposition_compile_span("Group 1 represents 3 ontology branches and has value 32.18%.",
                                   names(d), "group", d, st)
  expect_false(is.null(p_br))
  expect_identical(p_br$field, "branch")
  expect_identical(p_br$op, "distinct")
  expect_identical(p_br$expect, 3)
  expect_true(proposition_test(p_br, d, "group", runner)$holds)

  # Numeric threshold assertion
  p_thr <- proposition_compile_span("Group 1 has 1 row with members below 2.",
                                    names(d), "group", d, st)
  expect_false(is.null(p_thr))
  expect_identical(p_thr$op, "lt")
  expect_identical(p_thr$bound, 2)
  expect_identical(p_thr$expect, 1)
  expect_true(proposition_test(p_thr, d, "group", runner)$holds)

  # Table-wide raw universal assertion
  p_all <- proposition_compile_span("All original members values are positive.",
                                    names(d), "group", d, st)
  expect_false(is.null(p_all))
  expect_identical(p_all$key, "all")
  expect_identical(p_all$op, "nonpositive")
  expect_identical(p_all$expect, "none")
  expect_true(proposition_test(p_all, d, "group", runner)$holds)
})

test_that("proposition_judgment recovers unambiguous disjoint-set citation/verdict swaps", {
  s <- "Display at four decimal places does not establish exact zero."
  j <- proposition_judgment(list("r1", "ok", "valid rounding limitation"), s, c("T", "r1", "p1"))
  expect_identical(j$code, "supported")
  expect_identical(j$cite, "r1")
  # Unknown citation still fails even when swapped
  bad <- proposition_judgment(list("s5", "ok", "bad cite"), s, c("T", "r1", "p1"))
  expect_identical(bad$code, "uncertain")
  # Property citation p1 is accepted
  jp <- proposition_judgment(list("ok", "p1", "matches invariance property"), s, c("T", "r1", "p1"))
  expect_identical(jp$code, "supported")
  expect_identical(jp$cite, "p1")
})

test_that("reader-proposed raw-record and counterfactual probes execute in sandbox", {
  skip_if_not("verify_prose" %in% getNamespaceExports("aisdk"))
  raw <- data.frame(group = c(1, 1, 1, 2, 2, 2), up = c(0, 2, 3, 1, 2, 3))
  tab <- data.frame(group = c(1, 2), n = c(3L, 3L), value = c(1.5, 2.0))
  records <- review_records(raw, tab, "group")
  runner <- function(code, frame) {
    env <- new.env(parent = globalenv())
    tmp <- tempfile()
    dir.create(tmp)
    on.exit(unlink(tmp, recursive = TRUE))
    old <- getwd()
    on.exit(setwd(old), add = TRUE)
    setwd(tmp)
    utils::write.csv(frame, "input.csv", row.names = FALSE)
    eval(parse(text = code), envir = env)
    utils::read.csv("result.csv", check.names = FALSE)
  }
  # Reader proposes a raw probe on an unprompted sentence that falsely claims no zeros
  ask <- function(model, messages, max_tokens) {
    '{"s1":["ok","T","table value matches"],"s2":["ok","r1","claims no zeros"],"coverage":["ok","Q","complete"],"probes":{"s2":{"type":"record","key":1,"field":"up","op":"zero","expect":"none"}}}'
  }
  verdict <- review_answer(
    "Group 2 led at 2.00 units. The first group avoids vanishing up counts entirely.",
    review_facts(tab, 2L, "units"),
    "Compare means by group.", "reader1", ask, 400L, "rev1",
    records, raw, runner, "reader2", TRUE, TRUE
  )
  expect_false(isTRUE(verdict))
  audit <- attr(verdict, "claim_audit")
  expect_identical(audit$decision[2L], "counterexample")
  expect_identical(audit$basis[2L], "record")
  expect_identical(audit$observed_count[2L], 1L)
  expect_identical(audit$counter_row[2L], 1L)
  expect_equal(audit$planted[2L], 1L)
})

test_that("reference domain validation retries nonpositive outputs instead of poisoning consensus", {
  raw <- data.frame(group = c(1, 1, 2, 2), x = c(1, 2, 3, 4))
  calls <- 0L
  ask <- function(model, messages, max_tokens) {
    calls <<- calls + 1L
    if (calls == 1L) "neg_script" else "pos_script"
  }
  runner <- function(code, data) {
    if (code == "neg_script") {
      data.frame(group = c(1, 2), n = c(2L, 2L), value = c(10, -5))
    } else {
      data.frame(group = c(1, 2), n = c(2L, 2L), value = c(10, 5))
    }
  }
  ref <- review_reference(raw, "Compute positive magnitude.", "m", runner, ask, 200L,
                          positive = TRUE, allowed_groups = c("1", "2"))
  expect_equal(calls, 2L)
  expect_equal(ref$value, c(10, 5))
  expect_identical(attr(ref, "code"), "pos_script")
})

test_that("plural -zes column names parse cleanly and vacuous partition limitations are caught", {
  p <- proposition_parse("In group 2 all recorded sizes are positive.", c("group", "size", "hits"), "group")
  expect_false(is.null(p))
  expect_identical(p$field, "size")
  expect_identical(p$op, "nonpositive")
  expect_identical(p$expect, "none")

  # Conditional eligibility where all observed groups happen to qualify is NOT an exhaustive numeric split
  raw_cond <- data.frame(group = rep(1:2, each = 4), hits = c(1, 5, 2, 6, 3, 7, 4, 8), annotated = rep(10, 8))
  tab_cond <- data.frame(group = 1:2, n = c(4L, 4L), value = c(1.0, 2.0))
  props_cond <- review_compute_properties(raw_cond, NULL, tab_cond, "group", NULL)
  expect_identical(props_cond$entries[[1L]]$outcome, "observed_all")
  expect_match(props_cond$entries[[1L]]$summary, "OBSERVED INCLUSION")
  expect_null(proposition_property_check(
    "Limitation: the minimum of three terms restricts the calculation to qualifying groups.",
    props_cond, "Keep groups with at least three terms."
  ))

  # Exhaustive contiguous split (< 10 vs >= 10) catches vacuous scope limitations
  raw_split <- data.frame(group = c(1, 1, 2, 2), baseline = c(2, 8, 12, 25), comparison = c(4, 12, 20, 30))
  tab_split <- data.frame(group = 1:2, n = c(2L, 2L), value = c(0.5, 0.3))
  props_split <- review_compute_properties(raw_split, NULL, tab_split, "group", NULL)
  expect_identical(props_split$entries[[1L]]$outcome, "exhaustive")
  hit_vac <- proposition_property_check(
    "Limitation: The baseline-mean rule limits the comparison to Group 1 means below 10 and Group 2 means of at least 10, so it cannot establish the result for groups outside that scope.",
    props_split, "Group 1 has baseline below 10 and group 2 has baseline at least 10."
  )
  expect_false(is.null(hit_vac))
  expect_identical(hit_vac$property_kind, "partition_exhaustive")

  # Subgroup-scale invariance catches "concentration of evidence across ontology branches" in titles too
  props_sub <- list(
    structure = list(all_rows_equal_n = FALSE, exhaustive_splits = list()),
    entries = list(list(
      id = "p4", kind = "scale_subgroup", outcome = "invariant",
      meta = list(sub_col = "branch", share_before = 27, share_after = 78),
      receipt = "abc"
    ))
  )
  hit_title <- proposition_property_check(
    "Concentration of evidence across ontology branches. Branch concentration index (percent)",
    props_sub, "Within each ontology branch compute concentration."
  )
  expect_false(is.null(hit_title))
  expect_identical(hit_title$property_kind, "scale_subgroup_invariant")
  expect_null(proposition_property_check(
    "Concentration of evidence within each ontology branch. Mean concentration (percent)",
    props_sub, "Within each ontology branch compute concentration."
  ))

  # proposition_requirements handles digit-containing identifiers (gse1) and 'rows have ...'
  reqs <- proposition_requirements(
    "Separately count how many original group 2 rows have negative gse1 values before eligibility screening.",
    c("group", "position", "gse1", "gse2"), "group"
  )
  expect_length(reqs, 1L)
  expect_identical(reqs[[1L]]$selector$field, "gse1")
  expect_identical(reqs[[1L]]$selector$op, "negative")
  expect_equal(reqs[[1L]]$selector$key, 2)
})
