test_that("direct observations bind to the original noun, group and polarity", {
  fields <- c("zone", "cost", "cost_rate", "area_code", "price")
  plan <- function(s) proposition_parse(s, fields, "zone")
  a <- plan("In group 21, cost has 3 distinct values.")
  expect_identical(a$field, "cost")
  expect_identical(a$key, 21)
  expect_identical(a$op, "distinct")
  expect_identical(a$expect, 3)
  expect_identical(plan("Group 7 has no repeated area codes.")$expect, "none")
  expect_identical(plan("In group 7 all prices are positive.")$op, "nonpositive")
  expect_identical(plan("In group 7 at least one cost is nonpositive.")$expect, "any")
  expect_identical(plan("Group 7 has a repeated cost rate.")$field, "cost_rate")
  for (s in c("Group 21.7 has 2 zero prices.", "In group 21 and group 3 costs repeat.",
              "If group 7 has zero prices, ...", "Group 3 has no negative cost or price.",
              "Group 2 has 2 zero prices and some negative prices.",
              "Group 2 has a repeated unrelated value.", "Group 5 may have negative prices.")) {
    expect_null(plan(s))
  }
})

test_that("invalid or naked objections are unresolved and never become approval", {
  x <- "These values differ."
  read <- function(z) proposition_judgment(z, x, c("T", "r1"))
  expect_identical(read(list("scope", "T", "not implied"))$code, "uncertain")
  expect_identical(read(list("scope", "r5", "wrong proof", "values"))$code, "uncertain")
  expect_identical(read(list("scope", "r1", "wrong proof", "missing"))$code, "uncertain")
  expect_identical(read(list("scope", "r1", "wrong proof", "values"))$code, "scope")
  expect_identical(read(list("ok", "T", "agrees with values"))$code, "supported")
  expect_identical(read(list("ok", "T", ""))$code, "uncertain")
})

test_that("full row contents, matches and anti-controls are required", {
  d <- data.frame(k = c(9, 4, 9, 4, 9), cost = c(0, 11, 2, 20, 0))
  a <- proposition_parse("In group 9, cost has 2 zero values.", names(d), "k")
  exact <- function(code, data) {
    expect_equal(data$x[data$batch == 1], c(0, 2, 0))
    data.frame(batch = c(1, 1, 1, 2), idx = c(0, 1, 3, 0))
  }
  receipt <- proposition_test(a, d, "k", exact)
  expect_true(receipt$holds)
  expect_identical(receipt$first, 1L)
  expect_identical(receipt$count, 2L)
  a$expect <- 1
  expect_false(proposition_test(a, d, "k", exact)$holds)
  for (idx in list(c(0, 1, 2, 0), c(0, 1, 3, 1), c(0, 0, 0, 0))) {
    expect_error(proposition_test(a, d, "k",
      function(code, data) data.frame(batch = c(1, 1, 1, 2), idx = idx)), "disagrees")
  }
  a$key <- 3
  expect_error(proposition_test(a, d, "k", exact), "Empty")
})

test_that("host counterexamples, missing receipts and reader dissent stay distinct", {
  skip_if_not("verify_prose" %in% getNamespaceExports("aisdk"))
  raw <- data.frame(k = c(8, 2, 8, 2), x = c(1, 0, 3, 1))
  table <- data.frame(group = c(2, 8), n = 2L, value = c(0.5, 2))
  records <- review_records(raw, table, "k")
  calls <- 0L
  run <- function(number = 1, response = '["ok","O","one zero in this group"]', data = raw) {
    calls <<- 0L
    ask <- function(model, messages, max_tokens) {
      calls <<- calls + 1L
      paste0('{"s1":', if (model == "peer") response else '["ok","O","one zero in this group"]',
             ',"coverage":["ok","Q","the answer covers the count"]}')
    }
    runner <- function(code, data) {
      expect_identical(data$x[data$batch == 1], c(0, 1))
      data.frame(batch = c(1, 1, 2), idx = c(0, 1, 0))
    }
    review_answer(sprintf("In group 2, x has %d zero values.", number),
                  review_facts(table, 2, "m"), "Give the count.", "primary",
                  ask, 200, "rev", records, data, runner, "peer", TRUE, TRUE)
  }
  x <- run()
  expect_true(isTRUE(x))
  expect_equal(calls, 2L)
  expect_equal(attr(x, "claim_audit")$source_row[1L], 2)
  bad <- run(2)
  expect_false(isTRUE(bad))
  expect_identical(calls, 0L)
  expect_equal(attr(bad, "claim_audit")$decision[1L], "counterexample")
  ungrounded <- run(response = '["value","O","wrong count","fabricated quote"]')
  expect_false(isTRUE(ungrounded))
  expect_equal(attr(ungrounded, "claim_audit")$decision[1L], "unverified")
  dissent <- run(response = '["subject","O","different subject","zero values"]')
  expect_false(isTRUE(dissent))
  expect_equal(attr(dissent, "claim_audit")$decision[1L], "disagreement")
  expect_error(run(data = raw[4:1, ]), "stale")
  expect_error(run(data = data.frame(k = raw$k, other = raw$x)), "stale")
})
