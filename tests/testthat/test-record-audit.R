test_that("record challenges cover all spans and cannot veto a counterexample", {
  d <- data.frame(group = c(8, 8, 9), key = c(1, 1, 3), amount = c(1, 3, 9))
  t <- data.frame(group = c(8, 9), n = c(2, 1), value = c(2, 9))
  g <- review_records(d, t, "group")
  expect_equal(g$profile$distinct_key, c(1, 1))
  expect_length(g$records, 3)
  expect_error(review_records(d[rep(1:3, 500), ], t, NULL), "limit")
  ask <- function(..., answer) answer
  run <- function(check) {
    code <- paste0('{"s1":["supported",1],"s2":["supported","all"],',
      '"coverage":"supported","search":', check, '}')
    review_answer("Group 8 averaged 2 km. No key recurred.",
      review_facts(t, 2, "km"), "Report the average in km.", NULL,
      function(model, messages, max_tokens) {
        expect_match(messages[[1]]$content, "distinct_key")
        code
      }, 100, "v1", g)
  }
  v <- run('{"s1":["table",0,0],"s2":["record",1,2]}')
  expect_false(isTRUE(v))
  expect_equal(attr(v,"claim_audit")$counter_row, c(0,2,0))
  expect_error(run('{"s1":["table",0,0]}'))
  expect_error(run('{"s1":["table",0,0],"s2":["record",0,0]}'))
  expect_error(run('{"s1":["table",0,0],"s2":["record",1,4]}'))
  expect_error(run('{"s1":["table",0,0],"s1":["table",0,0],"s2":["record",1,0]}'))
  expect_error(run('{"s1":["table",0,0],"s2":["record",true,0]}'))
})

test_that("an explicit scaling of a summary cannot silently conflict with its tag", {
  expect_true(review_tag_conflict("value = 10 * sum((v / m)^2))", "other"))
  expect_false(review_tag_conflict("value = 10 * sum(v)/sum(w)", "other"))
  expect_false(review_tag_conflict("value = 10 * sum((v / m)^2))", "sum"))
})

test_that("challenges check the actual execution and reject a malformed result", {
  raw <- data.frame(k = c(4, -1))
  query <- list(s1 = list("table", 0, 0, ""), s2 = list("record", 1, 0, "which(d$k<0)"))
  result <- review_challenges(query, raw, function(code, data) {
    expect_identical(data, raw)
    expect_match(code, "which(d$k<0)", fixed = TRUE)
    data.frame(group = 2, n = 2, value = 2)
  })
  expect_equal(result$s2[[3]], 2)
  for (bad in list(c(1, 2, 0), c(2, 1, 0), c(2, 2, 3), c(2, 2, -1))) {
    expect_error(review_challenges(query, raw, function(...) {
      data.frame(group = bad[1], n = bad[2], value = bad[3])
    }))
  }
  expect_null(review_operands("hello"))
  expect_null(review_operands("3,2,1,5,3,6,6"))
  expect_identical(review_operands("3,2,1,5,0,6,6")$op, "sum")
})

test_that("only independent agreement including every probe resolves a split", {
  item <- function(x, y) {
    tab <- data.frame(group=1, n=2, value=x)
    attr(tab, "sample") <- list(data.frame(group=1,n=1,value=y))
    tab
  }
  choices <- list(item(1,2), item(2,3), item(3,4))
  expect_identical(review_consensus(item(2,3), choices, 1e-7), choices[[2]])
  expect_error(review_consensus(item(2,4), choices, 1e-7), "disagree")
  expect_error(review_consensus(item(2,3), rep(choices[2], 2), 1e-7), "disagree")
})

test_that("source opt-in uses keyed checks even if the response reordered the spans", {
  expect_false(formals(analysis_review)$inspect_source)
  d <- data.frame(group=c(4,4), key=c(1,1), amount=c(1,3))
  t <- data.frame(group=4, n=2, value=2)
  run <- function(counter) {
    response <- paste0('{"s1":["supported",1],"s2":["supported",1],"coverage":"supported",',
      '"search":{"s2":{"basis":"record","row":1,"test":"which(duplicated(d$key))"},',
      '"s1":{"basis":"table"}},"findings":{"s1":"ok","s2":"ok"}}')
    review_answer("Group 4 averaged 2 km. No key recurred.",
      review_facts(t, 1, "km"), "Report the average in km.", NULL,
      function(...) response, 100, "revision", review_records(d, t, "group"), d,
      function(code, data) {
        expect_identical(data, d)
        expect_match(code, "which(duplicated(d$key))", fixed=TRUE)
        if (is.null(counter)) stop("Offline replay failed.")
        data.frame(group=2, n=2, value=counter)
      })
  }
  veto <- run(2)
  audit <- attr(veto, "claim_audit")
  expect_false(isTRUE(veto))
  expect_equal(audit$counter_row, c(0,2,0))
  expect_equal(audit$basis, c("table", "record", ""))
  expect_equal(nchar(audit$test_id), c(0,64,0))
  expect_false(isTRUE(run(NULL)))
})

test_that("a rule needs a literal premise, an observation needs a falsification test", {
  check <- function(...) review_search(list(s1=list(...)), "s1", 5L, TRUE, "Report a mean by region.")
  expect_error(check(basis="rule", quote="by city"), "literal")
  expect_error(check(basis="rule"), "literal")
  expect_error(check(basis="record", row=2), "executable")
  expect_error(check(basis="record", row=2, test="integer(0)"), "executable")
  expect_equal(check(basis="record", row=2, test="which(d$key>1)")$s1[[2L]], 2)
  expect_equal(check(basis="rule", quote="a mean by region")$s1[[1L]], "rule")
  expect_true(review_observed_claim("Cases were excluded, but others might be missing."))
  expect_false(review_observed_claim("If cases were excluded the mean could change."))
  expect_false(review_observed_claim("Values below the cutoff would be removed."))
})

test_that("the reviewer checks requests for interpretation separately from scope", {
  expect_identical(review_interpretation("Rank the scores."), "")
  msg <- review_interpretation("Rank the scores. Explain the sign. Discuss the units. Report totals.")
  expect_match(msg, "Explain the sign")
  expect_match(msg, "Discuss the units")
  expect_false(grepl("Report totals", msg))
  expect_true(review_observed_claim("It excludes records of former subscribers."))
  expect_true(review_observed_claim("The results do not cover customers with late fees."))
})
