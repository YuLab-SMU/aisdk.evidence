test_that("typed observations bind keys independently of both row orders", {
  d <- data.frame(zone = c(45, 3, 45, 3), y = c(9, 11, 9, 12))
  facts <- review_facts(data.frame(group = c(3, 45), n = 2, value = 1:2), 2L, "km")
  obs <- list(basis = "record", key = 45, field = "y", op = "duplicate", expect = "any")
  plan <- function(a = obs, phrase = "Group 45 has a repeated y.", verdict = list("supported"))
    review_query_plan(list(search = list(s1 = a), s1 = verdict),
                      c(s1 = phrase), facts, d, "zone")
  x <- plan()
  expect_identical(x$response$s1, list("supported", 2L))
  expect_identical(x$response$search$s1$row, 1L)
  expect_identical(x$response$search$s1$test, "which(duplicated(d$y))")
  for (s in c("Group 3", "Group 45.1", "Group 45 or group 3", "Group 450", "No key"))
    expect_error(plan(phrase = s), "Wrong observation group")
  expect_error(plan(verdict = list("supported", 1)), "Conflicting")
  for (change in list(list(key = 3), list(key = "45"), list(key = 45.5),
                      list(field = "zone"), list(field = "missing"), list(row = 1),
                      list(test = "which(d$y > 0)"), list(op = "arbitrary"),
                      list(field = "x); return(1)"), list(expect = "sometimes"))) {
    expect_error(plan(utils::modifyList(obs, change)))
  }
  expect_error(plan(c(obs, list(op = "missing"))))
})

test_that("presence, absence, mismatch and a lying runner cannot be confused", {
  d <- data.frame(group = c(11, 2, 11, 2), count = c(9, 5, 9, 9))
  exact <- function(code, data) {
    expect_length(unique(data$group), 1L)
    i <- which(duplicated(data$count))
    data.frame(group = 2, n = nrow(data), value = if (length(i)) min(i) else 0L)
  }
  run <- function(key, expect, f = exact)
    review_query_proof(list(key = key, op = "duplicate", expect = expect),
                       "which(duplicated(d$count))", d, "group", f, 2L)
  expect_identical(run(11, "any"), list(ok = TRUE, controls = 1L, row = 0L, witness = 3L))
  expect_identical(run(2, "none"), list(ok = TRUE, controls = 1L, row = 0L, witness = 0L))
  expect_false(run(2, "any")$ok)
  expect_identical(run(11, "none")$row, 3L)
  for (key in c(2, 11)) {
    for (fixed in 0:2) {
      expect_error(run(key, "none", function(code, data)
        data.frame(group = 2, n = nrow(data), value = fixed)), "mismatch")
    }
  }
  expect_identical(d$count, c(9, 5, 9, 9))
})

test_that("typed proofs require a second independent semantic veto", {
  skip_if_not("verify_prose" %in% getNamespaceExports("aisdk"))
  raw <- data.frame(group = c(15, 7, 15, 7), level = c(-1, 4, 1, 6))
  target <- data.frame(group = c(7, 15), n = 2L, value = c(5, 1))
  facts <- review_facts(target, 2, "m")
  run <- function(expect, veto = "ok") {
    question <- "Check observations within the stated group."
    ask <- function(model, ...) {
      if (model == "peer") return(review_json(list(s1 = list(veto, "check the field sign"))))
      review_json(list(s1 = list("supported"), coverage = "supported",
        findings = list(s1 = "checked first negative level"),
        search = list(s1 = list(basis = "record", key = 15, field = "level",
                                op = "negative", expect = expect))))
    }
    runner <- function(code, data) {
      expect_true(all(data$group == 15))
      i <- which(data$level < 0)
      data.frame(group = 1, n = nrow(data), value = if (length(i)) min(i) else 0)
    }
    review_answer("Group 15 contains a negative level.", facts, question, "draft",
                  ask, 250, "v", review_records(raw, target, "group"), raw,
                  runner, "peer", record_queries = TRUE)
  }
  a <- run("any")
  expect_true(isTRUE(a))
  proof <- attr(a, "claim_audit")
  expect_identical(proof$witness_row, c(1L, 0L))
  expect_identical(proof$planted, c(1L, 0L))
  expect_false(isTRUE(run("none")))
  expect_false(isTRUE(run("any", "unsupported")))
})

test_that("an indexed premise always expands to a literal task sentence", {
  q <- paste("Take the mean of matched records.", "Use weights of 0.75 each.",
             "Explain the ranking.", "Which group leads?", "Include one specific limitation.")
  index <- review_rule_index(q)
  expect_identical(index, list(r1 = "Take the mean of matched records.", r2 = "Use weights of 0.75 each."))
  expect_length(review_rule_index("Explain the ranking."), 0L)
  resolve <- function(k) {
    review_query_plan(list(search = list(s1 = list(basis = "rule", cite = k)),
                           s1 = list("supported")), c(s1 = "Each weight is 0.75."),
                      NULL, NULL, NULL, index)$response
  }
  expect_identical(resolve("r2")$search$s1$quote, index$r2)
  expect_identical(resolve("r1")$s1, list("supported", "all"))
  for (k in list("r", "r3", 1, list("r1"), "r1 ")){
    expect_error(resolve(k), "Unknown task rule")
  }
})

test_that("empty, partial and ambiguous plans fail closed", {
  bad <- function(flag, group, inspect) analysis_review(data.frame(group = 1:2), "audit",
      function() NULL, NULL, function(...) NULL, "m", group = group,
      inspect_source = inspect, record_queries = flag)
  expect_error(bad(TRUE, NULL, TRUE), "settings")
  expect_error(bad(TRUE, "group", FALSE), "settings")
  expect_error(bad(NA, "group", TRUE), "settings")
  expect_error(review_query_plan(list(), c(s1 = "x"), NULL, NULL, NULL))
  partial <- list(search = list(s1 = list(basis = "table", row = 1)))
  expect_error(review_query_plan(partial, c(s1 = "x"), NULL, NULL, NULL))
  d <- data.frame(group = c(3, 3), x = c(2, NA))
  expect_error(review_query_proof(list(key = 3, op = "duplicate", expect = "any"),
                "which(duplicated(d$x))", d, "group", NULL, 1L), "missing")
})

test_that("unrelated nulls do not affect a group-local scalar comparison", {
  d <- data.frame(k = c(10, 20, 10), x = c(2, NA, 3))
  facts <- review_facts(data.frame(group = c(10, 20), n = c(2, 1), value = 1:2), 2L, "m")
  a <- list(basis = "record", key = 10, field = "x", op = "nonpositive", expect = "none")
  resolve <- function(data) review_query_plan(list(search = list(s1 = a), s1 = list("supported")),
                   c(s1 = "Group 10 has positive readings."), facts, data, "k")
  expect_identical(resolve(d)$response$search$s1$test, "which(d$x<=0)")
  d$x[1] <- NA_real_
  expect_error(resolve(d), "Ambiguous")
})

test_that("a veto does not count as running an observation or suppress the control", {
  skip_if_not("verify_prose" %in% getNamespaceExports("aisdk"))
  d <- data.frame(k = c(11, 90, 11, 90), x = c(0, 2, 3, 5))
  target <- data.frame(group = c(90, 11), n = 2, value = c(7, 3))
  facts <- review_facts(target, 2L, "kg")
  veto <- function(key, broken = FALSE) {
    calls <- runs <- 0L
    ask <- function(model, ...) {
      calls <<- calls + 1L
      review_json(list(s1 = list("unsupported"), coverage = "supported",
        findings = list(s1 = "negative assessment before any measurement"),
        search = list(s1 = list(basis = "record", key = key, field = "x",
                                op = "zero", expect = "any"))))
    }
    runner <- function(code, data) {
      runs <<- runs + 1L
      expect_true(all(data$k == key))
      hit <- which(data$x == 0)
      data.frame(group = 1, n = nrow(data), value = if (broken || !length(hit)) 0L else hit[1L])
    }
    res <- review_answer(sprintf("Group %s includes a zero.", key), facts,
                         "Compare these groups.", "a", ask, 500, "rev",
                         review_records(d, target, "k"), d, runner, "b", TRUE)
    expect_false(isTRUE(res))
    expect_identical(calls, 1L)
    expect_identical(runs, 2L)
    audit <- attr(res, "claim_audit")
    expect_identical(audit$status[1L], "unsupported")
    audit[1L, ]
  }
  yes <- veto(11)
  expect_true(yes$observation_holds)
  expect_identical(yes$witness_row, 1L)
  no <- veto(90)
  expect_false(no$observation_holds)
  expect_identical(no$planted, 1L)
  missing <- veto(90, TRUE)
  expect_true(is.na(missing$observation_holds))
  expect_identical(missing$planted, 0L)
  expect_equal(missing$source_row, 0)
})
