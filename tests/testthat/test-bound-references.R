test_that("only an explicit unambiguous key in a legend can name a group", {
  rows <- data.frame(group = c(12, 14), n = 5, value = c(17, 28), rank = 2:1)
  q <- "Compare warehouses (12 North, 14 South). Report the largest."
  expect_null(review_roles("Group 14 (South) led.", rows, q))
  expect_identical(review_roles("Group 14 (North) led.", rows, q), "subject")
  expect_identical(review_roles("Group 14 (South) led.", rows, "We have 14 South stores."), "subject")
  expect_identical(review_roles("Group 14 (South) led.", rows, paste(q, "(12 North, 14 East)")), "subject")
  expect_identical(review_roles("Group 14 (South) led.", rows[1, ], q), "subject")
})

test_that("a reviewer quoting a full unique caveat can only cite that exact span", {
  f <- review_facts(data.frame(group = 1:2, n = 5, value = c(17, 28)), 2, "kg")
  note <- "Only these shipments were counted, so this cannot establish long-term demand."
  assess <- function(ref, code = "supported") {
    review_answer(paste("Group 2 led at 28 kg.", note), f, "Include one limitation.",
                  NULL, function(...) review_json(list(s1 = list("supported", 2),
                    s2 = list(code, "all"), caveat = ref, coverage = "supported")), 500, "a")
  }
  expect_true(isTRUE(assess(note)))
  expect_false(isTRUE(assess(substr(note, 1, 36))))
  expect_false(isTRUE(assess(note, "unsupported")))
  expect_false(isTRUE(assess("Group 2 led at 28 kg.")))
})

test_that("requested fixed precision is supplied without losing underlying ranks", {
  x <- review_facts(data.frame(group = 1:2, n = 4, value = c(4.196, 4.204)), 2, "kg")
  out <- review_display_rows(x$rows, "Give both to two decimal places.")
  expect_identical(out$value, c("4.20", "4.20"))
  expect_identical(out$behind_leader, c("0.01", "0.00"))
  expect_identical(out, review_display_rows(x$rows, "Use two decimals. Both to two decimal places."))
  expect_equal(out$rank, c(2, 1))
  expect_identical(review_display_rows(x$rows, "Report values."), x$rows)
  expect_identical(review_display_rows(x$rows, "Use 3 decimals for A and 2 decimals for B."), x$rows)
})

test_that("an unclassified exp of a mean log needs a specific reference tag", {
  code <- "data.frame(value = exp(sum(w * log(x)) / sum(w)))"
  expect_true(review_tag_conflict(code, "other"))
  expect_false(review_tag_conflict(code, "mean"))
  expect_false(review_tag_conflict("value = exp(sum(w * log(x)) / sum(v))", "other"))
  expect_false(review_tag_conflict("value = exp(mean(log(x)) + 1)", "other"))
  expect_false(review_tag_conflict("value = exp(sum(w * log(x)))", "other"))
})

test_that("a bare positive vote has to be linked by the original reviewer", {
  seen <- new.env()
  seen$k <- 0L
  reply <- function(...) {
    seen$k <- seen$k + 1L
    if (seen$k == 1L) return('{"s1":["supported"],"coverage":"supported"}')
    '{"s1":["supported",1],"coverage":"supported"}'
  }
  f <- review_facts(data.frame(group = 8, n = 3, value = 18), 1, "kg")
  ok <- review_answer("Group 8 led at 18 kg.", f, "Rank groups.", NULL, reply, 100, "v")
  expect_true(isTRUE(ok))
  expect_identical(seen$k, 2L)
  bare <- function(...) '{"s1":["supported"],"coverage":"supported"}'
  expect_false(isTRUE(review_answer("Group 8 led at 18 kg.", f, "Rank groups.", NULL, bare, 100, "v")))
})
