test_that("testing is confined to the cited group and actual row positions", {
  d <- data.frame(group = c(7, 8, 7, 8), key = c(1, 1, 1, 2))
  check <- function(x, keys = 8, witness = 2, test = "which(duplicated(d$key))",
                    run = function(code, data) {
                      expect_equal(length(unique(data$group)), 1L)
                      bad <- which(duplicated(data$key))
                      data.frame(group = 1, n = nrow(data), value = if (length(bad)) min(bad) else 0)
                    }) review_challenge_proof(test, x, "group", keys, witness, run)
  expect_equal(check(d), list(row = 0, controls = 1))
  expect_equal(check(d, 7, 1)$row, 3)
  expect_error(check(d, witness = 1), "scope")
  expect_error(check(d, run = function(code, data) data.frame(group=1,n=2,value=0)), "planted")
  for (test in c("which(d$key != d$key)", "which(duplicated(d$group))",
                 "which(d$key > 0 & FALSE)", "which(duplicated(d$key)); 0")) {
    expect_error(check(d, test = test))
  }
  expect_equal(d$key, c(1, 1, 1, 2))
})

test_that("partition probes neither pool groups nor carry an assumed outcome", {
  d <- data.frame(g = rep(2:4, each=3), x = 1:9)
  omit <- review_ablate(d, "g")
  expect_equal(unname(unlist(omit)), c(2L,5L,8L))
  a <- data.frame(group = 1:2, n = 4, value = c(2, 3))
  expect_equal(review_controls_detected(a, a, 1e-7), 6)
  b <- a
  attr(b,"sample") <- list(a)
  x <- b
  attr(x,"sample")[[1L]]$value <- rev(a$value)
  expect_match(review_mismatch(x, b, 1e-7), "subset")
})

test_that("numeric roles do not depend on adjacency, rounding does not change gaps", {
  x <- review_facts(data.frame(group = 2:3, n = c(5,6), value = c(.675,1.17)), 2, "m")
  fields <- review_display_rows(x$rows, "Use two decimal places.")
  expect_identical(fields$behind_leader[1], "0.50")
  for (s in c("Group 3 has n 6 and a value of 1.17 at rank 1.", "3 has rank 1.")) {
    expect_true(review_numbers(s,x,2,""))
    expect_false(review_numbers(sub("rank 1","rank 2",s),x,2,""))
  }
  expect_true(review_rounded("0.49", x$rows$behind_leader))
  expect_false(review_rounded("0.51", x$rows$behind_leader))
})

test_that("only a missing outer delimiter can be reconstructed before full validation", {
  expect_equal(review_parse('{"s":{"key":1}', TRUE)$s$key, 1)
  expect_error(review_parse('{"s":{"key":1}'))
  for (s in c('{"s":{"key":1', '{"s":{},"s":{}', '{"s":{}}{}', '{"s":[1]', 'prose {}')) {
    expect_error(review_parse(s, TRUE))
  }
})

test_that("a very short column needs the right ink, baseline AND printed values", {
  png <- function(height=2L) {
    im <- array(1, c(1000, 600, 3))
    if (height > 0L) im[(901-height):900, 100:199, 1:2] <- 0
    im[101:900, 400:499, 1:2] <- 0
    png::writePNG(im)
  }
  tab <- data.frame(group = 1:2, n = 3, value=c(.25,100))
  run <- function(h, labels) review_visual(png(h), tab, "Mean distance", "m", "read",
    function(model, ...) if (model=="read") review_json(list(title="Mean distance",
      labels=list(1,2), heights=list(.25,100), axis="Mean (m)", operation="mean",
      issue="ok", printed=labels, counts=list())) else
      '{"issue":"ok","operation":"mean","measure":"distance","extra":"none"}', 500, "caption")
  expect_null(run(2,list("0.25","100")))
  expect_match(run(0,list("0.25","100")), "resolution")
  expect_match(run(5,list("0.25","100")), "resolution")
  expect_match(run(2,list()), "Short bars")
  expect_match(run(2,list("0.28","100")), "printed")
})

test_that("a request for commentary is not evidence for that commentary", {
  expect_true(review_instruction_only("Give a brief conclusion."))
  expect_false(review_instruction_only("Report only trips over 5 miles."))
  expect_error(review_search(list(s1 = list(basis="rule", quote="Include a limitation")),
    "s1", 5, TRUE, "Include a limitation"), "literal")
})
