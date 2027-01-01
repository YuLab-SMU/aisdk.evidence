test_that("source requests are bounded and do not infer a subset", {
  jobs <- function(q) proposition_requirements(q, c("site", "tax", "balance", "price"), "site")
  task <- "Report how many distinct prices are in the original group 8 records."
  count <- "Give the number of negative balance values in raw group 3."
  req <- jobs(paste(task, count))
  expect_length(req, 2L)
  expect_identical(req[[1L]]$selector, list(key = 8, field = "price", op = "distinct"))
  expect_identical(req[[2L]]$selector, list(key = 3, field = "balance", op = "negative"))
  expect_identical(req[[1L]]$id, review_hash(task))
  for (s in c("Count zero prices in the selected group 8 rows.",
              "Count zero prices for the first 5 original group 8 rows.",
              "Report the number of distinct prices in original group 1 and group 2.",
              "Count missing tax values for the raw group 8 rows with positive prices.",
              "Give the number of negative prices in group 1 before 2020.",
              "Report missing tax in original group 1 if any.",
              "Count distinct original group 1 balances with overdue accounts.")) {
    expect_length(jobs(s), 0L)
  }
  q <- paste(sprintf("Report the number of missing prices in raw group %s.", 1:9), collapse = " ")
  expect_error(jobs(q), "Too many")
})

test_that("source counts must be delivered even if both reviewers would pass an omission", {
  skip_if_not("verify_prose" %in% getNamespaceExports("aisdk"))
  data <- data.frame(site = c(7, 5, 7, 5), price = c(1, 0, 0, 2))
  ref <- data.frame(group = c(5, 7), n = 2L, value = c(0.8, 0.5))
  question <- "Count zero price values in the original group 5 records."
  runner <- function(code, data) {
    x <- data$x[data$batch == 1]
    data.frame(batch = c(1, 1, 2), idx = c(0, which(x == 0), 0))
  }
  jobs <- proposition_requirements(question, names(data), "site")
  expect_match(proposition_brief(jobs, data, "site", runner), '"count":1', fixed = TRUE)
  calls <- 0L
  ask <- function(...) {
    calls <<- calls + 1L
    '{"s1":["ok","O","count matches"],"coverage":["ok","Q","delivered"]}'
  }
  run <- function(s) {
    calls <<- 0L
    review_answer(s, review_facts(ref, 2, "m"), question, "a", ask, 200, "rev",
                  review_records(data, ref, "site"), data, runner, "b", TRUE, TRUE)
  }
  for (s in c("Group 5 has n 2.", "Group 7 has 1 zero price.",
              "Group 5 has a zero price.")) {
    x <- run(s)
    expect_false(isTRUE(x))
    expect_equal(calls, 0L)
    audit <- attr(x, "claim_audit")
    expect_equal(audit$decision[2L], "missing_observation")
    expect_match(audit$obligations[2L], review_hash(question), fixed = TRUE)
  }
  wrong <- run("Group 5 has 2 zero prices.")
  expect_equal(attr(wrong, "claim_audit")$decision[1L], "counterexample")
  expect_equal(calls, 0L)
  x <- run("Group 5 has 1 zero price.")
  expect_true(isTRUE(x))
  expect_equal(calls, 2L)
  expect_match(attr(x, "claim_audit")$obligations[2L], "s1", fixed = TRUE)
})
