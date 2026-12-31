test_that("an explicit admission of missing work overrides a positive coverage vote", {
  facts <- review_facts(data.frame(group = 1:2, n = 3, value = c(10, 15)), 2, "km")
  assess <- function(text) review_answer(text, facts, "Report both estimates and verify on a copy.",
    NULL, function(...) '{"s1":["supported","all"],"coverage":"supported"}', 500, "v1")
  expect_false(isTRUE(assess("I did not run the requested check.")))
  expect_false(isTRUE(assess("I cannot state the other estimate.")))
  expect_true(isTRUE(assess("The comparison cannot establish a cause.")))
  expect_true(isTRUE(assess("I cannot determine whether weather caused the change.")))
  expect_true(isTRUE(assess("I did not run optional simulations.")))
})

test_that("control inputs are real changes supplied by a trusted host", {
  raw <- data.frame(group = c(20, 10), score = c(8, 7))
  rev_rows <- function(x) x[2:1, ]
  expect_error(review_controls(raw, list(check = rev_rows), FALSE), "probe")
  expect_error(review_controls(raw, list(rev_rows), TRUE), "Named")
  expect_error(review_controls(raw, list(check = identity), TRUE), "unchanged")
  expect_error(review_controls(raw, list(check = function(x) x[1]), TRUE), "Invalid")
  expect_error(review_controls(raw, list(a = rev_rows, b = rev_rows), TRUE), "Duplicate")
  expect_equal(review_controls(raw, list(reverse = rev_rows), TRUE)$reverse, raw[2:1, ])
})

test_that("an alternative cannot borrow the approved main result or its row numbers", {
  first <- data.frame(group = 1:2, n = 3L, value = c(10, 15))
  second <- transform(first, value = c(20.38, 18))
  facts <- review_facts(first, 2, "km")
  facts$comparison <- list(task = "Compute totals in km.", facts = review_facts(second, 2, "km"))
  run <- function(note, row = 1) {
    ask <- function(...) if (!nzchar(note)) '{"s1":["supported",2],"coverage":"supported"}' else
      sprintf('{"s1":["supported",2],"s2":["supported",%d],"coverage":"supported"}', row)
    review_answer(paste("Group 2 led at 15 km.", note), facts, "Report both leaders.",
                  NULL, ask, 400L, "v1")
  }
  expect_false(isTRUE(run("")))
  expect_false(review_alternative("Alternative group 1 led.",
    data.frame(group = 1, rank = 1, value = 1)))
  expect_false(isTRUE(run("Alternative group 2 led at 15 km.", 2)))
  expect_false(isTRUE(run("Alternative group 1 led at 20.38 km.", 2)))
  expect_false(isTRUE(run("Alternative group 1 led at 15 km.")))
  correct <- run("Alternative group 1 led at 20.38 km.")
  expect_true(isTRUE(correct))
  expect_identical(attr(correct, "claim_audit")$alternative, c(FALSE, TRUE, FALSE))
})

test_that("two independent comparison programs must agree even on new data", {
  table <- data.frame(group = 1:2, n = 10L, value = c(8, 12))
  series <- data.frame(group = rep(1:2, each = 10), n = 1)
  attempt <- function(wrong) {
    runner <- function(code, x) {
      if (code == "two" && nrow(x) < 20 && wrong) table$value[1] <- 1
      table
    }
    review_comparison(series, "Compute a mean", table, 2, "km", list("one","two"),
      runner, function(model, ...) model, 500L, list(series[1:19, ]), 1e-7, NULL)
  }
  expect_error(attempt(TRUE), "Unconfirmed")
  expect_equal(attempt(FALSE)$facts$rows$value, table$value)
})

test_that("two agreeing programs can both violate a required invariant", {
  base <- data.frame(group = 1:2, n = 5L, value = c(20, 50))
  x <- structure(base, sample = list(reverse = transform(base, value = c(50, 20))))
  expect_null(review_mismatch(x, x, 0))
  expect_false(review_invariant(x, "reverse", 0))
  expect_error(review_invariant(x, "unknown", 0), "Missing")
  attr(x, "sample")$reverse <- base
  expect_true(review_invariant(x, "reverse", 0))
})

test_that("only a cited replay result can cover a registered check", {
  facts <- review_facts(data.frame(group = 1:2, n = 3L, value = c(10, 15)), 2, "km")
  facts$verified_replays <- "Reverse rows"
  verify <- function(text, id) {
    response <- sprintf('{"s1":["supported",2],"s2":["supported","all"],
      "replay":"%s","coverage":"supported"}', id)
    review_answer(paste("Group 2 led at 15 km.", text), facts, "Report and test on reversed rows.",
                  NULL, function(...) response, 400L, "v2")
  }
  expect_false(isTRUE(verify("A copy was prepared.", "s2")))
  expect_false(isTRUE(verify("The results were unchanged after reversing rows.", "s1")))
  verdict <- verify("The results were unchanged after reversing rows.", "s2")
  expect_true(isTRUE(verdict))
  expect_identical(attr(verdict, "claim_audit")$replay, c(FALSE, TRUE, FALSE))
})

test_that("a final item in a list can ask for a limitation", {
  expect_true(review_requests_caveat(
    "Report the winner, its sample size, the difference in minutes, and a limitation."))
  expect_true(review_requests_caveat(
    "Give the full estimate for each of the months and one specific caveat."))
  expect_false(review_requests_caveat(
    "Report every total and one optional caveat."))
  expect_false(review_requests_caveat(
    "Give the estimated quantity for each region, but do not include a caveat."))
})

test_that("the full set of alternative leaders is required at ties", {
  tab <- data.frame(group = 1:2, n = 3L, value = c(8, 12))
  f <- review_facts(tab, 2, "km")
  f$comparison <- list(task = "Compute totals in km.",
                       facts = review_facts(transform(tab, value = 20), 2, "km"))
  ask <- function(...) '{"s1":["supported",2],"s2":["supported",1],"coverage":"supported"}'
  result <- review_answer("Group 2 led at 12 km. Alternative group 1 led at 20 km.",
    f, "Report leaders in km.", NULL, ask, 500L, "v3")
  expect_false(isTRUE(result))
})
