audit_plot <- function(a = 100, b = 200, edge = FALSE) {
  im <- array(1, c(300L, 300L, 3L))
  im[(251 - a):250, 35:105, 1:2] <- .3
  im[(251 - b):250, 160:230, 1:2] <- .3
  if (edge) im[1, 1, ] <- 0
  png::writePNG(im)
}

audit_fixture <- function(bias = 0) {
  skip_if_not("delivery_review" %in% getNamespaceExports("aisdk"))
  env <- new.env(parent = emptyenv())
  env$raw <- data.frame(group = c(10, 20, 10), score = c(137, 200, 63))
  env$art <- list(table = data.frame(group = c(20, 10), n = c(1, 2), value = c(200, 100)),
                  plot = audit_plot(), revision = "v1")
  env$programs <- 0L
  env$requests <- list()
  env$labels <- '{"operation":"mean","title":"Mean","axis":"km","labels":["10","20"],"heights":[100,200],"printed":[],"counts":[],"issue":"ok"}'
  env$caption <- '{"operation":"mean","measure":"mean","extra":"none","issue":"ok"}'
  env$prose <- '{"s1":["supported",2],"s2":["supported",1,2],"coverage":"supported"}'
  env$answer <- "Group 20 led at 200 km. The gap was 100 km."
  env$ask <- function(model, messages, max_tokens) {
    env$requests <- c(env$requests, list(messages))
    switch(model, code = "compute", image = env$labels, title = env$caption, text = env$prose)
  }
  run <- function(code, data) {
    env$programs <- env$programs + 1L
    stopifnot(code == "compute", identical(data, env$raw))
    x <- split(data$score, data$group)
    offset <- bias[min(env$programs, length(bias))]
    data.frame(group = as.numeric(names(x)), n = lengths(x), value = vapply(x, mean, 1) + offset)
  }
  env$policy <- analysis_review(function() env$raw, "Compare mean scores in km.",
    function() env$art, "code", run, "km", vision = "image", judge = "text", caption = "title")
  env
}

test_that("an independent computation sees only schema and runs once across artifact fixes", {
  x <- audit_fixture()
  read <- x$policy$checkpoint
  expect_null(read(NULL))
  art <- x$art
  x$art <- NULL
  expect_null(read(x$ask))
  x$art <- art
  x$art$table$value[1] <- 180
  expect_match(read(x$ask)$feedback, "measurements")
  expect_length(x$requests, 2)
  prompt <- x$requests[[1]][[1]]$content
  expect_match(prompt, "score")
  expect_false(grepl("137|180|200|v1", prompt))
  x$art$table$n[1] <- 4
  expect_match(read(x$ask)$feedback, "Counts")
  x$art$table$group[1] <- 30
  expect_match(read(x$ask)$feedback, "keys")
  x$art <- art
  x$art$plot <- audit_plot(200, 100)
  expect_match(read(x$ask)$feedback, "heights")
  x$art$plot <- audit_plot(edge = TRUE)
  expect_match(read(x$ask)$feedback, "margin")
  x$art <- art
  note <- read(x$ask)
  expect_match(note, "behind_leader")
  expect_identical(read(NULL), note)
  expect_equal(x$programs, 2L)
  expect_length(x$requests, 4L)
  expect_false(grepl("200", x$requests[[3]][[1]]$content[[1]]$text))
  expect_false(x$policy$confirm(x$answer))
  result <- x$policy$verify(x$answer, x$ask)
  expect_true(isTRUE(result))
  expect_identical(x$policy$confirm(x$answer), result)
  expect_identical(attr(result, "claim_audit")$rows, c("2", "1,2", ""))
  expect_false(x$policy$confirm(paste(x$answer, "Extra.")))
  x$art$plot <- audit_plot(101, 200)
  expect_false(x$policy$confirm(x$answer))
  x$art <- art
  x$art$revision <- "v2"
  expect_false(x$policy$confirm(x$answer))
  expect_false(identical(read(x$ask), note))
  expect_false(x$policy$confirm(x$answer))
  x$raw$score[1] <- 0
  expect_error(read(NULL), "Source changed")
})

test_that("matching geometry alone cannot approve a chart", {
  x <- audit_fixture()
  x$labels <- sub('"10","20"', '"20","10"', x$labels)
  expect_match(x$policy$checkpoint(x$ask)$feedback, "label")
  x <- audit_fixture()
  x$labels <- sub('100,200', '50,100', x$labels)
  expect_match(x$policy$checkpoint(x$ask)$feedback, "linear scale")
  x <- audit_fixture()
  x$caption <- '{"measure":"magnitude","extra":"direction","issue":"title"}'
  expect_match(x$policy$checkpoint(x$ask)$feedback, "title")
  x$caption <- '{"operation":"mean","measure":"mean","extra":"none","issue":"ok"}'
  expect_match(x$policy$checkpoint(x$ask)$feedback, "title")
  expect_length(x$requests, 3L)
  expect_error(review_pixels(raw(60), 1), "PNG")
  expect_error(docker_reference("untrusted:latest"), "pinned")
  expect_error(docker_reference(paste0("sha256:", strrep("0", 64)), 0), "timeout")
})

test_that("prose needs complete coverage and independent support for every span", {
  x <- audit_fixture()
  expect_type(x$policy$checkpoint(x$ask), "character")
  check <- function(text = x$answer) x$policy$verify(text, x$ask)
  expect_false(isTRUE(check(sub("200", "210", x$answer))))
  expect_false(isTRUE(check(sub("100", "119", x$answer))))
  expect_false(isTRUE(check(sub("200", "-200", x$answer))))
  x$prose <- '{"s1":["supported",2],"s2":["cause"],"coverage":"supported"}'
  expect_false(isTRUE(check("Group 20 led at 200 km. Training caused the gap.")))
  x$prose <- '{"s1":["supported",2],"s2":["supported",1,2],"coverage":"missing"}'
  expect_false(isTRUE(check()))
  x$prose <- '{"s1":["supported",2],"s2":["supported"],"coverage":"supported"}'
  expect_false(isTRUE(check()))
  x$prose <- '{"s1":["supported",2],"coverage":"supported"}'
  expect_error(check(), "Incomplete")
  x$prose <- '{"s1":["supported",3],"s2":["cause"],"coverage":"supported"}'
  expect_error(check(), "Unknown evidence")
  x$prose <- '{"s1":["supported",2],"s2":["cause"],"coverage":"supported"}{}'
  expect_error(check())
  expect_false(x$policy$confirm(x$answer))
})

test_that("unusable calculations and invalid JSON have bounded independent retries", {
  n <- 0L
  run <- function(...) {
    n <<- n + 1L
    stop("private error")
  }
  ask <- function(model, messages, max_tokens) {
    expect_false(grepl("private error", messages[[1]]$content))
    "compute"
  }
  expect_error(review_reference(data.frame(x = 1), "Mean", "code", run, ask, 10), "unavailable")
  expect_equal(n, 2L)
  retry <- function(model, messages, max_tokens) {
    if (length(messages) == 1L) return('{"issue":"ok"}{"issue":"title"}')
    '{"issue":"title"}'
  }
  expect_identical(review_object(retry, "reader", "read", 75)$issue, "title")
})

test_that("the reviewer can replace a malformed row reference once, without retrying a rejection", {
  x <- audit_fixture()
  expect_type(x$policy$checkpoint(x$ask), "character")
  n <- 0L
  ask <- function(model, messages, max_tokens) {
    n <<- n + 1L
    if (n == 1L) return('{"s1":["supported",3],"s2":["supported",2],"coverage":"supported"}')
    '{"s1":["supported",2],"s2":["supported","all"],"coverage":"supported"}'
  }
  result <- x$policy$verify(x$answer, ask)
  expect_true(isTRUE(result))
  expect_identical(n, 2L)
  expect_identical(attr(result, "claim_audit")$rows[2], "1,2")
  x$prose <- '{"s1":["cause"],"s2":["supported",1,2],"coverage":"supported"}'
  before <- length(x$requests)
  expect_false(isTRUE(x$policy$verify(x$answer, x$ask)))
  expect_length(x$requests, before + 1L)
})

test_that("a difference of percentages has a distinct unit", {
  target <- data.frame(group = c("one", "two"), n = c(15L, 24L), value = c(11.4, 19.52))
  for (unit in c("percent", "%", "Percentage")) {
    facts <- review_facts(target, 2L, unit)
    expect_identical(facts$gap_unit, "percentage points")
    expect_false(review_gap_units("8.12 percent", facts, 1:2))
    expect_false(review_gap_units("8.12%", facts, 1:2))
    expect_true(review_gap_units("19.52%, up by 8.12 percentage points", facts, 1:2))
  }
  expect_identical(review_facts(target, 2L, "km")$gap_unit, "km")
})

test_that("the chart cannot label a correct bar with an incorrect measurement or count", {
  expect_true(review_annotations(list("8.1", "4.32"), c(8.06, 4.319)))
  expect_false(review_annotations(list("8.10", "4.32"), c(8.06, 4.319)))
  expect_false(review_annotations(list("8.10"), c(8.10, 4.319)))
  expect_false(review_annotations(list("4", "3"), c(4, 3.4), counts = TRUE))
  x <- audit_fixture()
  x$labels <- sub('"counts":[]', '"counts":["1","2"]', x$labels, fixed = TRUE)
  expect_match(x$policy$checkpoint(x$ask)$feedback, "sample sizes")
})

test_that("a disputed calculation requires independent agreement without revealing either answer", {
  x <- audit_fixture(c(40, 0, 0))
  expect_type(x$policy$checkpoint(x$ask), "character")
  expect_equal(x$programs, 3L)
  for (i in 1:3) expect_false(grepl("137|200|240", x$requests[[i]][[1]]$content))
  v <- x$policy$verify(x$answer, x$ask)
  expect_true(isTRUE(v))
  expect_true(all(attr(v, "claim_audit")$calculations == 3L))
  x <- audit_fixture(c(40, 0, 60))
  expect_error(x$policy$checkpoint(x$ask), "disagree")
  expect_false(x$policy$confirm(x$answer))
  x <- audit_fixture(c(40, 0, 40))
  expect_match(x$policy$checkpoint(x$ask)$feedback, "measurements")
  expect_null(tryCatch(x$policy$verify(x$answer, x$ask), error = function(e) NULL))
})

test_that("a reviewer must repair partial citations and cannot override a rejected claim", {
  x <- audit_fixture()
  expect_type(x$policy$checkpoint(x$ask), "character")
  n <- 0L
  ask <- function(model, messages, max_tokens) {
    n <<- n + 1L
    if (n == 1L) return('{"s1":["supported",2],"s2":["supported",2],"coverage":"supported"}')
    expect_match(messages[[2L]]$content, "s2")
    '{"s1":["supported",2],"s2":["supported",2,1],"coverage":"supported"}'
  }
  result <- x$policy$verify(x$answer, ask)
  expect_true(isTRUE(result))
  expect_equal(n, 2L)
  expect_identical(attr(result, "claim_audit")$rows[2], "2,1")
  x$prose <- '{"s1":["supported",2],"s2":["supported",2],"coverage":"supported"}'
  expect_error(x$policy$verify(x$answer, x$ask), "supporting rows")
  expect_false(x$policy$confirm(x$answer))
  x$prose <- '{"s1":["cause"],"s2":["supported",2],"coverage":"supported"}'
  before <- length(x$requests)
  expect_false(isTRUE(x$policy$verify(x$answer, x$ask)))
  expect_length(x$requests, before + 1L)
})

test_that("optional field prefixes preserve key identity and chart order", {
  expect_true(review_labels(c("Season 10", "Season 20"), c(10, 20), "season"))
  expect_true(review_labels(c("Series: A", "Series: b"), c("A", "b"), "Series"))
  expect_false(review_labels(c("Series: A", "Series: B"), c("A", "b"), "Series"))
  expect_false(review_labels(c("Season 20", "Season 10"), c(10, 20), "season"))
  expect_false(review_labels(c("Season 10", "Other 20"), c(10, 20), "season"))
  expect_false(review_labels(c("Season10", "Season20"), c(10, 20), "season"))
  expect_false(review_labels(c("Season 10", "Season 20 units"), c(10, 20), "season"))
  x <- audit_fixture()
  x$labels <- sub('"10","20"', '"Group 10","Group 20"', x$labels)
  expect_type(x$policy$checkpoint(x$ask), "character")
})

test_that("explicit count bounds can be restated without licensing unrelated values", {
  facts <- review_facts(data.frame(group = "a", n = 40L, value = 106), 1L, "km")
  q <- "Require a minimum of twelve and at most nineteen observations. Report two decimals."
  check <- function(s) review_numbers(s, facts, 1L, q)
  expect_true(check("Eligible groups had n >= 12 and n \u2264 19."))
  expect_true(check("Retain at least 12 observations."))
  expect_false(check("The mean was 12 km."))
  expect_false(check("The mean was 2 km."))
  expect_false(check("At most 12 observations."))
  expect_false(check("At least 12.5 observations."))
  expect_false(check("At least 120 observations."))
  expect_false(check("At least 12 observations with a mean of 12 km."))
  expect_false(review_numbers("At least 12", facts, 1L, "At least twelve thousand cases."))
})

test_that("a single correction identifies both count and sign disagreements before plotting", {
  x <- audit_fixture()
  x$art$table$n[1L] <- 100
  x$art$table$value[2L] <- -100
  x$art$plot <- audit_plot(edge = TRUE)
  first <- x$policy$checkpoint(x$ask)
  expect_match(first$feedback, "Counts")
  expect_match(first$feedback, "signs differ")
  expect_length(x$requests, 2L)
  x$art$table$value[2L] <- -30
  next_feedback <- x$policy$checkpoint(x$ask)$feedback
  expect_match(next_feedback, "denominators")
  expect_false(grepl("signs differ", next_feedback))
  x$art$table$n[1L] <- 1
  x$art$table$value[2L] <- 100
  expect_match(x$policy$checkpoint(x$ask)$feedback, "margin")
  expect_false(x$policy$confirm(x$answer))
})

test_that("a probe requires the same program to agree on a fresh subset and on the source", {
  x <- audit_fixture()
  raw <- data.frame(group = rep(c(10,20), each = 25), score = rep(c(100,200), each = 25))
  sample <- review_sample(raw)
  expect_equal(nrow(sample), 45L)
  expect_identical(sample, review_sample(raw))
  other <- review_sample(raw, alternate = TRUE)
  expect_equal(nrow(other), nrow(sample))
  expect_setequal(union(rownames(sample), rownames(other)), rownames(raw))
  expect_error(review_sample(raw[1,, drop=FALSE]), "multiple")
  x$art$table <- data.frame(group = c(10,20), n = 25, value = c(100,200))
  x$calls <- character()
  run <- function(code, data) {
    x$calls <- c(x$calls, code)
    if (code == "broken") stop("Failure with sensitive details")
    if (code == "fixed_counts") return(x$art$table)
    if (code == "fragile" && identical(data, other)) stop("Incomplete key")
    if (!code %in% c("compute", "worker", "fragile")) stop("Unexpected script.")
    split <- split(data$score, data$group)
    data.frame(group = as.numeric(names(split)), n = lengths(split), value = vapply(split, mean, 1))
  }
  p <- analysis_review(raw, "Compare means in km.", function() x$art, "code", run, "km",
                       vision = "image", judge = "text", caption = "title", probe = TRUE)
  expect_error(p$checkpoint(x$ask), "script")
  x$art$script <- base::raw(65537L)
  expect_error(p$checkpoint(x$ask), "script")
  x$art$script <- charToRaw("broken")
  note <- p$checkpoint(x$ask)$feedback
  expect_match(note, "subset")
  expect_false(grepl("sensitive", note))
  expect_length(x$requests, 0L)
  x$art$script <- charToRaw("fragile")
  expect_match(p$checkpoint(x$ask)$feedback, "subset")
  expect_length(x$requests, 0L)
  x$art$script <- charToRaw("fixed_counts")
  expect_match(p$checkpoint(x$ask)$feedback, "reordered subset")
  expect_length(x$requests, 2L)
  expect_false(p$confirm(x$answer))
  expect_false(any(grepl("fixed_counts", unlist(x$requests))))
  x$art$script <- charToRaw("worker")
  evidence <- p$checkpoint(x$ask)
  expect_type(evidence, "character")
  expect_equal(sum(x$calls == "compute"), 6)
  expect_equal(sum(x$calls == "worker"), 2)
  before <- x$calls
  v <- p$verify(x$answer, x$ask)
  expect_true(isTRUE(v))
  expect_true(all(attr(v, "claim_audit")$sample_checked))
  expect_identical(p$confirm(x$answer), v)
  x$art$script <- charToRaw("altered")
  expect_false(p$confirm(x$answer))
  expect_identical(x$calls, before)
  expect_error(review_mismatch(x$art$table, structure(x$art$table, sample = sample), 1e-7), "Missing")
})

test_that("a judge cannot license new chart subjects outside a literal request", {
  task <- "Measure average fulfilled orders per store."
  expect_length(review_title_misses("Average fulfilled orders across stores", task, "units", "district"), 0L)
  expect_identical(review_title_misses("Average paid orders by store", task, "units", "district"), 2L)
  expect_identical(review_title_misses("Average order revenue", task, "units", "district"), 3L)
  x <- audit_fixture()
  x$labels <- sub('Mean', 'Mean attendance', x$labels)
  issue <- x$policy$checkpoint(x$ask)$feedback
  expect_match(issue, "literal title")
  expect_match(issue, "starting at 1.*2")
  expect_false(grepl("attendance", issue))
  expect_identical(review_title_misses("Mean cost by cost band INJECT INJECT", "Mean cost by band", "km", "key"),
                   c(5L, 6L))
  expect_length(x$requests, 2L)
  expect_false(x$policy$confirm(x$answer))
  x$caption <- '{"measure":"count","extra":"new subject","issue":"title"}'
  issue <- review_visual(x$art$plot, x$art$table[2:1, ], task, "km",
                         "image", x$ask, 300, "title", literal_title = FALSE)
  expect_match(issue, "title")
  expect_length(x$requests, 4L)
})

test_that("the artifact estimate reflects cached work and fits the instruction limit", {
  x <- audit_fixture()
  expect_equal(x$policy$checkpoint_calls(), 3L)
  expect_match(x$policy$instructions, "group,score")
  expect_type(x$policy$checkpoint(x$ask), "character")
  expect_equal(x$policy$checkpoint_calls(), 2L)
  names(x$raw)[2L] <- "untrusted\nmessage"
  p <- analysis_review(x$raw, "Compare means", function() NULL, "code",
                       function(...) NULL, "kg")
  expect_false(grepl("untrusted", p$instructions))
})

test_that("a coincidental matching number cannot certify an explicit role", {
  x <- audit_fixture()
  expect_type(x$policy$checkpoint(x$ask), "character")
  check <- function(text) {
    x$prose <- '{"s1":["supported","all"],"coverage":"supported"}'
    v <- x$policy$verify(text, x$ask)
    attr(v, "claim_audit")$status[1L]
  }
  expect_equal(check("Group 10 led at 100 km."), "direction")
  expect_equal(check("Group 20 is the highest at 200 km."), "supported")
  expect_equal(check("Group 20, n = 20."), "value")
  expect_equal(check("Group 20, n = 1."), "supported")
  expect_equal(check("The mean assumes uniform observations."), "unsupported")
  expect_equal(check("The gap is statistically significant."), "unsupported")
  expect_equal(check("The data cannot establish that the gap is statistically significant."), "supported")
  expect_true(review_premise("The model does not assume independence.", "Calculate the mean."))
  expect_true(review_premise("The model assumes equal weights.", "The model assumes equal weights."))
  expect_false(review_premise("The model assumes equal cost.", "The model assumes equal weights."))
})

test_that("very small category glyphs are checked separately from bar geometry", {
  im <- png::readPNG(audit_plot())
  im[265:268, 67:72, ] <- 0
  im[265:268, 191:196, ] <- 0
  expect_match(review_pixels(png::writePNG(im), c(100, 200)), "too small")
  im[265:278, 67:72, ] <- 0
  im[265:278, 191:196, ] <- 0
  expect_null(review_pixels(png::writePNG(im), c(100, 200)))
})

test_that("a numeric subject cannot borrow another row's support or an outside name", {
  x <- audit_fixture()
  x$prose <- '{"s1":["supported","all"],"coverage":"supported"}'
  note <- x$policy$checkpoint(x$ask)
  expect_lt(regexpr('"group":20', note)[[1L]], regexpr('"group":10', note)[[1L]])
  for (bad in c("Group 10, n=1.", "Group 20 with n 2.", "Group 10 (East).")) {
    expect_false(isTRUE(x$policy$verify(bad, x$ask)))
  }
  expect_true(isTRUE(x$policy$verify("Group 10 with n 2.", x$ask)))
  rows <- review_facts(x$art$table, 2, "km")$rows
  expect_null(review_roles("Group 10 (East).", rows, "Use group 10 (East) as stated."))
  expect_null(review_roles("Group 10 (n=2).", rows))
  expect_equal(review_roles("Group 10 (East).", rows, "Group 20 (East)"), "subject")
})

test_that("caption uncertainty does not trigger a layout change or override a visual defect", {
  x <- audit_fixture()
  x$caption <- '{"measure":"mean","extra":"new outcome","issue":"uncertain"}'
  expect_match(x$policy$checkpoint(x$ask)$feedback, "title and value axis only")
  image_prompt <- x$requests[[2]][[1]]$content[[1]]$text
  expect_match(image_prompt, "Measured outer whitespace")
  expect_match(image_prompt, "outer statistic of the VALUE AXIS")
  expect_false(grepl("137|200|v1", image_prompt))
  x <- audit_fixture()
  x$labels <- sub('"ok"', '"clipping"', x$labels)
  expect_match(x$policy$checkpoint(x$ask)$feedback, "margins")
  expect_length(x$requests, 2L)
})

test_that("collective ranges require enough distinct supporting rows within display precision", {
  z <- data.frame(group = letters[1:4], value = c(1.196, 2.401, 3.251, 3.5))
  expect_null(review_roles("Two estimates range from 1.20 to 2.40.", z))
  expect_equal(review_roles("Three estimates lie between about 1.20 and 2.40.", z), "scope")
  expect_equal(review_roles("All groups lie between 1.20 and 3.25.", z), "scope")
  expect_equal(review_roles("All values range from 1.20 to 3.50.", z[1:2, ], total = 4L), "scope")
  expect_null(review_roles("All groups have sample sizes between 7 and 24.", z))
  x <- audit_fixture()
  x$prose <- '{"s1":["supported","all"],"coverage":"supported"}'
  x$policy$checkpoint(x$ask)
  expect_false(isTRUE(x$policy$verify("The median was 100 km.", x$ask)))
  expect_true(isTRUE(x$policy$verify("The mean was 100 km.", x$ask)))
  expect_false(review_statistic("The top category averaged 14.90.", "Report medians."))
  expect_false(review_statistic("Costs averaging 23.1 EUR.", "Report P50."))
  expect_true(review_statistic("The median of 5 means was 1.", "Report the median of means."))
  expect_true(review_statistic("No median was requested for group 8.", "Report means."))
  expect_true(review_statistic("This means 3 groups qualify.", "Report medians."))
})

test_that("validated list markers and equivalent source bounds are not measurements", {
  x <- audit_fixture()
  x$prose <- paste0('{"s1":["supported","all"],"s2":["supported","all"],',
                    '"s3":["supported","all"],"s4":["supported","all"],"coverage":"supported"}')
  x$policy$checkpoint(x$ask)
  note <- "1. Mean 100 km.\n2. Mean 200 km."
  expect_true(isTRUE(x$policy$verify(note, x$ask)))
  expect_false(isTRUE(x$policy$verify(sub("100", "175", note), x$ask)))
  expect_match(review_bounds("7", "Use seven or more."), "7")
  question <- "Accept seven or more transactions in three or fewer days."
  expect_false(grepl("[0-9]", review_bounds(">=7 in <=3 days", question)))
  expect_match(review_bounds("<=7 in >=3 days", question), "7.*3")
  expect_match(review_bounds(">=7", "Twenty-seven or more."), "7")
  expect_match(review_bounds(">=7.5", question), "7.5", fixed = TRUE)
  expect_length(review_markers("1. A\n3. B", c(s1 = "1.", s2 = "A", s3 = "3.", s4 = "B")), 0)
  expect_length(review_markers("A. 1. B. 2.", c(s1 = "A.", s2 = "1.", s3 = "B.", s4 = "2.")), 0)
})

test_that("the image and specification readers agree on any named final aggregation", {
  x <- audit_fixture()
  x$labels <- sub('"operation":"mean"', '"operation":"median"', x$labels)
  x$labels <- sub('"title":"Mean"', '"title":"Median"', x$labels)
  task <- "For the scores report the mean of subgroup medians."
  read <- function() review_visual(x$art$plot, x$art$table[2:1, ], task, "km",
                                   "image", x$ask, 300, "title")
  expect_match(read(), "order of operations")
  expect_false(grepl(task, x$requests[[1]][[1]]$content[[1]]$text, fixed = TRUE))
  expect_match(x$requests[[2]][[1]]$content, "outermost")
  x$labels <- sub('"operation":"median"', '"operation":"mean"', x$labels)
  x$labels <- sub('"title":"Median"', '"title":"Mean of medians"', x$labels)
  expect_null(read())
  x$labels <- sub('"operation":"mean"', '"operation":"none"', x$labels)
  x$labels <- sub('"title":"Mean of medians"', '"title":"Subgroup scores"', x$labels)
  expect_null(read())
  x$caption <- '{"operation":false,"measure":"distance","extra":"none","issue":"ok"}'
  expect_error(read(), "operation")
})

test_that("an overall count needs its counting unit and all rows", {
  facts <- review_facts(data.frame(group = c(9, 12), value = c(16, 22), n = c(3, 5)), 2, "m")
  count <- function(span, ids = 1:2) {
    review_numbers(span, facts, ids, "Give n valid records and the maximum distance.")
  }
  expect_true(count("There were 8 valid records in total."))
  expect_true(count("Eight valid records qualified across both groups."))
  expect_false(count("Two valid records qualified across both groups."))
  expect_false(count("There were 2 valid records in total."))
  expect_false(count("There were 8 valid records in total.", 2L))
  expect_false(count("There were 8 valid records in total and 19 m."))
  expect_false(count("8 m in total."))
  expect_true(count("At least 3 valid records per group across both groups."))
})

test_that("a conflicting independent operation blocks matching caption readers", {
  x <- audit_fixture()
  target <- x$art$table[2:1, ]
  runner <- function(code, data) target
  ref <- review_reference(x$raw, "Report median of means", "reader", runner,
                          function(...) "# operation: median\nscript", 120)
  expect_identical(attr(ref, "operation"), "median")
  expect_null(review_operation("# operation: mean and other text"))
  expect_null(review_operation("code\n# operation: sum\nmore code"))
  issue <- review_visual(x$art$plot, ref, "Report median of means", "km",
                         "image", x$ask, 300, "title")
  expect_match(issue, "order of operations")
  expect_match(issue, "FINAL per-group")
  expect_false(grepl("operation: median", x$requests[[1]][[1]]$content[[1]]$text, fixed = TRUE))
  z <- review_facts(target, 2L, "km")
  q <- "Report n complete cases and the value."
  expect_false(review_numbers("Two complete cases across both arms, minimum one per arm.", z, 1:2, q))
  expect_true(review_numbers("Three complete cases across both arms, minimum one per arm.", z, 1:2, q))
})

test_that("method names must respect how the sample changed", {
  task <- "Winsorize both tails and calculate mean height."
  expect_false(review_statistic("The trimmed mean is 14 m.", task))
  expect_true(review_statistic("The observations were not trimmed.", task))
  expect_true(review_statistic("The winsorized mean was 14 m.", task))
  expect_false(review_statistic("The series was winsorised.", "Trim both tails."))
  expect_true(review_statistic("A trimmed average of 3 m.", "Replace missing heights then trim both tails."))
})

test_that("a negated caveat cannot authorize a different positive statistic", {
  q <- "Report the median cost."
  expect_false(review_statistic("Mean cost was 12, but no trend was estimated.", q))
  expect_false(review_statistic("No trend was estimated, yet the average was 12.", q))
  expect_false(review_statistic("The mean was 1,235, so variability is not known.", q))
  expect_true(review_statistic("The median was 15, but the mean was not reported.", q))
  expect_true(review_statistic("No mean, sum or count was requested.", q))
  expect_false(review_statistic("A trimmed mean was used, so extreme values are not shown.",
                               "Calculate the winsorized mean."))
})

test_that("optional metadata cannot replace a reference program or contaminate its retry", {
  header <- "# operation: sum"
  block <- "```r\ncompute\n```"
  expect_null(review_program(header))
  expect_null(review_program(""))
  expect_null(review_program(paste(block, block, sep = "\n")))
  expect_null(review_program(paste("some prose", block, sep = "\n")))
  expect_identical(review_program(paste(header, block, sep = "\n\n")), "compute\n# operation: sum")
  expect_identical(review_program(paste(block, header, sep = "\n")), "compute\n# operation: sum")
  expect_identical(review_program("compute"), "compute")
  prompts <- character()
  reader <- function(model, messages, limit) {
    prompts <<- c(prompts, messages[[1L]]$content)
    if (length(prompts) == 1L) header else block
  }
  calls <- 0L
  table <- data.frame(group = 1, n = 1L, value = 5)
  runner <- function(code, data) {
    calls <<- calls + 1L
    expect_identical(code, "compute")
    table
  }
  result <- review_reference(table, "Calculate a sum.", NULL, runner, reader, 200)
  expect_equal(result$value, 5)
  expect_identical(calls, 1L)
  expect_length(prompts, 2L)
  expect_match(prompts[1L], "# operation:")
  expect_false(grepl("# operation:", prompts[2L]))
})

test_that("both perturbations must independently agree before visual review", {
  raw <- data.frame(group = 3, n = 12, value = 9)
  target <- structure(raw, sample = list(raw, raw))
  short <- structure(raw, sample = list(raw))
  wrong <- structure(raw, sample = list(raw, transform(raw, value = 8)))
  expect_null(review_mismatch(target, target, 0))
  expect_error(review_mismatch(short, target, 0), "Missing")
  expect_match(review_mismatch(wrong, target, 0), "reordered subset")
})

test_that("a design threshold cannot certify the quality of a result", {
  q <- "Require four invoices per account before reporting total cost."
  check <- function(text) review_premise(text, q)
  expect_true(check("Only accounts with enough invoices to qualify are included."))
  expect_true(check("There may not be enough information for precise estimates."))
  expect_true(check("Meeting the cutoff does not ensure reliable results."))
  expect_false(check("This cutoff ensures reliable comparisons."))
  expect_false(check("The data are sufficient for precise cost estimates."))
  expect_false(check("This guarantees stable results, but it does not identify causes."))
  expect_false(check("The gap is statistically significant, but it does not identify causes."))
  x <- audit_fixture()
  expect_type(x$policy$checkpoint(x$ask), "character")
  suspect <- paste(x$answer, "The sample is adequate for unbiased inference.")
  x$prose <- '{"s1":["supported",2],"s2":["supported",1,2],"s3":["supported","all"],"coverage":"supported"}'
  expect_false(isTRUE(x$policy$verify(suspect, x$ask)))
  expect_false(x$policy$confirm(suspect))
})

test_that("a quoted design coefficient can be restated without licensing measured percentages", {
  facts <- review_facts(data.frame(group = 91, n = 62, value = 106), 1L, "items")
  q <- "Sample floor(0.075 times the frame size) entries."
  ok <- function(s) review_numbers(s, facts, 1L, q)
  expect_true(ok("The 7.5% sampling rule uses floor(0.075 * size)."))
  expect_true(ok("The 7.50 percent parameter means 0.075 times size."))
  expect_false(ok("The 7.51% rule uses 0.075 * size."))
  expect_false(ok("The 7.5% sampling rule was applied."))
  expect_false(ok("The observed 7.5% growth factor followed the 0.075 * size rule."))
  expect_false(ok("7.5% of respondents participated under the 0.075 * size rule."))
  expect_false(ok("The 7.5% rule uses 0.075 * size and produced a 7.5% gain."))
  expect_false(ok("The 7.5% threshold is justified by a score of 0.075."))
  expect_false(ok("The 7.5% rule uses 0.075 * size and guarantees a 93% response."))
  expect_false(ok("The 7.5% rule uses 0.75 * size."))
  expect_true(review_numbers("The 40% cutoff uses 0.4 \u00d7 the baseline.", facts, 1L,
                             "Use 0.4 times the baseline."))
  expect_false(review_numbers("The 40% cutoff uses 0.4 times revenue.", facts, 1L,
                              "The last quarterly revenue was 0.4."))
})

test_that("a parenthesized total must inherit a count unit and hold for every cited group", {
  f <- review_facts(data.frame(group = c(1, 8, 24), n = c(6, 6, 6),
                               value = c(5.2, 7.3, 9.7)), 3, "km")
  check <- function(s, ids = 1:3, question = "Give n valid visits and the mean.", facts = f) {
    review_numbers(s, facts, ids, question)
  }
  text <- "All groups, each with 6 valid visits (18 total)."
  expect_true(check(text))
  expect_true(check("Each had 6 valid visits (18 in total)."))
  expect_false(check(text, c(1, 3)))
  expect_false(check("Each had 6 valid visits (24 total)."))
  expect_false(check("Each had 8 valid visits (18 total)."))
  expect_false(check("Each had 6 clients (18 total)."))
  expect_false(check("Each had 6 unique clients (18 total).", question = "Report n unique clients."))
  expect_false(check("The result is 18 km."))
  expect_false(check(paste(text, "Each had 6 valid visits (8 total).")))
  expect_false(check(paste(text, "The distance was 18 km.")))
  f$rows$n <- c(5, 6, 7)
  expect_false(check(text, facts = f))
})

test_that("a required caveat needs a real supported span in the same judgment", {
  skip_if_not("verify_prose" %in% getNamespaceExports("aisdk"))
  q <- "Use active shops. Discuss one material limitation."
  expect_true(review_requests_caveat(q))
  expect_true(review_requests_caveat("Please provide a caveat about selection."))
  expect_false(review_requests_caveat("Do not include a limitation."))
  expect_false(review_requests_caveat("Give the price. You may mention limitations."))
  expect_false(review_requests_caveat("Name a caveat if there is one."))
  expect_false(review_requests_caveat("The table includes limitations on prices."))
  f <- review_facts(data.frame(group = c(1, 2), n = 4, value = c(18, 21)), 2, "USD")
  rate <- function(id, status = "supported", note = "This comparison covers only active shops.") {
    calls <- 0L
    ask <- function(...) {
      calls <<- calls + 1L
      obj <- list(s1 = list("supported", 2L), s2 = list(status, "all"), coverage = "supported")
      obj$caveat <- id
      review_json(obj)
    }
    verdict <- review_answer(paste("Group 2 led at 21 USD.", note), f, q, NULL, ask, 500L, "a")
    expect_equal(calls, 1L)
    verdict
  }
  result <- rate("s2")
  expect_true(isTRUE(result))
  expect_equal(attr(result, "claim_audit")$caveat, c(FALSE, TRUE, FALSE))
  for (bad in list(NULL, "missing", "s1", "s3", "coverage", 2L, list("s2", "s1"))) {
    failed <- rate(bad)
    expect_false(isTRUE(failed))
    expect_equal(utils::tail(attr(failed, "claim_audit")$status, 1), "missing")
  }
  expect_false(isTRUE(rate("s2", "cause")))
  expect_false(isTRUE(rate("s2", note = "Limitation.")))
})

test_that("eligibility claims need evidence at the asserted level", {
  facts <- review_facts(data.frame(group = c(7, 9), n = c(11, 14), value = c(3.4, 5.6)), 2, "km")
  q <- "Report n eligible routes and typical distance."
  check <- function(s, ids = 1:2, seen = 2L) {
    f <- facts
    f$observed <- seen
    review_eligibility(s, q, f, ids)
  }
  expect_false(check("A minimum of eight eligible routes was not satisfied."))
  expect_false(check("Group 7 failed to meet the requirement of at least 4 eligible routes.", 1L))
  expect_false(check("The threshold of at most sixteen eligible routes was not met."))
  expect_true(check("Group 7 fell short of the minimum of 13 eligible routes.", 1L))
  expect_true(check("The threshold of at most 12 eligible routes was not met.", 2L))
  expect_true(check("No group failed to meet the minimum of 8 eligible routes."))
  expect_true(check("The threshold of at least eight operators was not met."))
  expect_false(check("Operators with fewer than two routes were excluded.", seen = 5L))
  expect_false(check("Two ineligible groups were dropped."))
  expect_false(check("Some groups were removed by the eligibility threshold.", seen = NA_integer_))
  expect_true(check("No groups were removed by the eligibility criterion."))
  expect_true(check("Two groups were excluded by the threshold.", seen = 4L))
  expect_false(check("Two ineligible groups were dropped.", seen = 5L))
  expect_false(check("No groups were excluded by the threshold.", seen = 4L))
  expect_true(check("Operators would be excluded if they failed the requirement."))
  expect_true(check("Only routes meeting the threshold are retained."))
})

test_that("numeric keys and reversed lexical order get a specific actionable correction", {
  x <- audit_fixture()
  expect_match(x$policy$instructions, "numeric key")
  raw <- data.frame(group = c("02", "10"), score = 1:2)
  p <- analysis_review(raw, "A mean", function() NULL, "code", function(...) NULL, "km")
  expect_false(grepl("numeric key", p$instructions))
  target <- data.frame(group = c(9, 110), n = 3, value = c(100, 200))
  issue <- review_visual(audit_plot(200, 100), target, "A mean", "km", "vision",
                         function(...) stop("pixels must fail first"), 100)
  expect_match(issue, "lexicographic")
  expect_match(issue, "as.numeric")
  ordinary <- review_visual(audit_plot(150, 115), target, "A mean", "km", "vision",
                             function(...) stop("pixels must fail first"), 100)
  expect_false(grepl("lexicographic", ordinary))
})

test_that("a cross-row collision cannot license a value or a role in the same span", {
  z <- review_facts(data.frame(group = c(12, 14), n = c(17, 22), value = c(2.036, 2.046)), 2, "kg")
  check <- function(text) review_roles(text, z$rows)
  expect_equal(check("Group 12 had a value of 2.05 kg."), "value")
  expect_equal(check("The runner-up is group 12, with RMSE 2.05 kg."), "value")
  expect_equal(check("Group 14 was the runner-up."), "direction")
  expect_null(check("Group 12 had a value of 2.04 kg."))
  expect_null(check("Group 12 was the runner-up."))
  expect_null(check("Group 12, with a gap of 0.01 kg."))
  expect_null(check("Group 12 had a mean of 2.04 kg, group 14 had a mean of 2.05 kg."))
})

test_that("a retained count needs evidence at the stated level even with an approving reader", {
  z <- review_facts(data.frame(group = c(11, 12), n = c(3, 4), value = c(8, 9)), 2, "kg")
  q <- "Within each batch (group) average the site means. Report n retained sites and the mean."
  approves <- function(text) isTRUE(review_answer(text, z, q, "reader", function(...) {
    '{"s1":["supported","all"],"coverage":"supported"}'
  }, 400L, "tested"))
  expect_false(approves("Two sites were retained."))
  expect_false(approves("The analysis retained two qualifying observations."))
  expect_true(approves("Two groups were retained."))
  expect_true(approves("Seven sites were retained."))
  expect_true(approves("7 sites were retained."))
  expect_true(approves("At least two sites were retained per group."))
  expect_true(approves("Only groups with two or more sites were retained."))
  expect_false(approves("Three groups were retained."))
  expect_false(approves("Seven sites were retained and the mean was 103.9 kg."))
})

test_that("contradictory operation tags fail the computation, never override the image", {
  wrong <- paste('by_cell <- data.frame(value = quantile(y, .8))',
                 'z <- data.frame(group = i, n = length(x), value = mean(by_cell$value))',
                 'write.csv(z, "result.csv", row.names = FALSE)', '# operation: quantile', sep = "\n")
  correct <- sub("operation: quantile", "operation: mean", wrong)
  x <- audit_fixture()
  state <- new.env()
  state$calls <- 0L
  run <- function(code, data) {
    state$ran <- code
    x$art$table
  }
  ask <- function(...) {
    state$calls <- state$calls + 1L
    if (state$calls == 1L) wrong else correct
  }
  ref <- review_reference(x$raw, "Mean of cell quantiles", "reader", run, ask, 400)
  expect_equal(state$calls, 2L)
  expect_equal(attr(ref, "operation"), "mean")
  expect_identical(state$ran, correct)
  expect_error(review_reference(x$raw, "Mean of cell quantiles", "reader",
                                run, function(...) wrong, 400), "unavailable")
  expect_error(review_reference(x$raw, "Mean of cell quantiles", "reader", run,
    local({ state$calls <- 0L; function(...) {
      state$calls <- state$calls + 1L
      if (state$calls == 1L) wrong else "without metadata"
    }}), 400), "unavailable")
})

test_that("an incomplete caption object can be replaced but a substantive veto cannot", {
  x <- audit_fixture()
  state <- new.env()
  state$n <- 0L
  read <- function(model, messages, max_tokens) {
    if (model != "title") return(x$ask(model, messages, max_tokens))
    state$n <- state$n + 1L
    if (state$n == 1L) return('{"operation":"mean","measure":"mean","extra":"none"}')
    '{"operation":"mean","measure":"mean","extra":"none","issue":"title"}'
  }
  issue <- x$policy$checkpoint(read)$feedback
  expect_match(issue, "title and value axis")
  expect_equal(state$n, 2L)
  expect_false(x$policy$confirm("unchecked"))
})

test_that("long safe headers still fit the worker instruction allowance", {
  raw <- data.frame(group = 1:2, x = 1:2)
  names(raw)[2L] <- strrep("x", 124L)
  p <- analysis_review(raw, "Group the scores", function() NULL, "reader",
                       function(...) NULL, "km")
  expect_lte(nchar(p$instructions), 1024L)
})

test_that("rank numbers have to match the subject in the cited evidence", {
  z <- review_facts(data.frame(group = c(81, 95, 206), n = c(12, 8, 13),
                               value = c(74.51, 91.72, 74.51)), 3, "km")
  accepts <- function(text, citation = '2') {
    reply <- paste0('{"s1":["supported",', citation, '],"coverage":"supported"}')
    isTRUE(review_answer(text, z, "Compare distances.", "reader",
                         function(...) reply, 100, "test"))
  }
  expect_true(accepts("Rank 1 is group 95 with n=8 and 91.72 km."))
  expect_true(accepts("Rank 1 (highest) was group 95."))
  expect_true(accepts("Group 95 (rank 1, n=8) had 91.72 km."))
  expect_true(accepts("Group 95 has 91.72 km (rank 1)."))
  expect_true(accepts("Group 95 ranked 1st."))
  expect_true(accepts("Rank 2: group 206.", '3'))
  expect_true(accepts("Group 81 ranked 2nd.", '1'))
  expect_false(accepts("Group 81 ranked 1st.", '"all"'))
  expect_false(accepts("Rank 2 is group 95.", '"all"'))
  expect_false(accepts("Group 95 (rank 8) had 91.72 km."))
  expect_false(accepts("Group 95 (rank 1) had a value of 1 km."))
  expect_false(accepts("The distance was 1 km."))
  expect_false(accepts("Group 95 ranked 1st in the table with n=1."))
  expect_false(accepts("Group 95 (rank 1.5) had 91.72 km."))
  expect_false(accepts("Group 95 (rank 2) and group 81 (rank 1).", '"all"'))
  expect_true(accepts("Group 95 (rank 1) and group 81 (rank 2).", '"all"'))
  expect_error(accepts("Group 95 (rank 1) had 91.72 km.", '1'), "Incomplete supporting rows")
})

test_that("an arithmetic mean cannot stand in for a reported RMS", {
  question <- "Use the mean per parcel. Report n parcels and the root mean square of errors."
  expect_false(review_statistic("The highest mean error was 2.92 kg.", question))
  expect_false(review_statistic("Group 72 had an average deviation of 5 kg.", question))
  expect_true(review_statistic("The root mean square error was 2.92 kg.", question))
  expect_true(review_statistic("The RMS of the mean errors was 2.92 kg.", question))
  expect_true(review_statistic("The mean per parcel was used to compute the RMS of 2.92 kg.", question))
  expect_true(review_statistic("The mean error is 2.92 kg.", "Report the mean of the RMS values."))
  expect_true(review_statistic("The mean error was not reported for 3 parcels.", question))
})

test_that("a rank column is distinct from a measurement and from a category called rank", {
  z <- review_facts(data.frame(group = c(47, 32), n = 51, value = c(82.05, 76.3)), 2, "kg")
  expect_true(review_numbers("Rank 1, group 47.", z, 1, "Report output."))
  expect_false(review_numbers("Rank 2, group 47.", z, 1:2, "Report output."))
  # Rank 1 is not present in any field other than the ranking. The number
  # 2 also appears independently as the number of observed groups.
  expect_false(review_numbers("Rank 1, group 47, and 1 kg.", z, 1:2, "Report output."))
  expect_equal(review_roles("Rank 1, group 47 had a value of 2 kg.", z$rows), "value")
  expect_true(review_numbers("Rank 32 (group 32) had 76.30 kg.", z, 2, "Compare ranks (group)."))
  expect_true(review_numbers("Rank 2, group 32.", z, 2, "Report output."))
})

test_that("a literal cohort size needs a scope judgment while a design value may be stable", {
  x <- audit_fixture()
  x$labels <- sub('"Mean"', '"Mean across two sites"', x$labels, fixed = TRUE)
  x$caption <- '{"operation":"mean","measure":"mean","extra":"none","issue":"ok","scope":"input_count"}'
  tab <- x$art$table[2:1, ]
  check <- function(script) review_visual(x$art$plot, tab, "Mean across two sites in km.",
    "km", "image", x$ask, 300L, "title", script = charToRaw(script), input_counts = 3)
  issue <- check('plot(z, main="Mean across two sites") # worker-only text')
  expect_match(issue, "fixed input counts")
  expect_length(x$requests, 2L)
  expect_false(grepl("worker-only", x$requests[[2]][[1]]$content, fixed = TRUE))
  expect_match(x$requests[[2]][[1]]$content, "input_count")
  x$caption <- sub("input_count", "stable", x$caption)
  expect_null(check("plot(z, main='Mean across two sites')"))
  x$caption <- sub(',"scope":"stable"', "", x$caption)
  expect_null(check('plot(z, main=paste("Mean across", count, "sites"))'))
  expect_error(check("plot(z, main='Mean across two sites')"), "scope")
  expect_equal(review_count_literals(charToRaw("axis('Length 7 cm')"),
    list(axis = "Length 7 cm", title = "Measurement"), c(NA, 7L)), "axis")
  expect_length(review_count_literals(charToRaw("axis('Length 17 cm')"),
    list(axis = "Length 17 cm", title = "Measurement"), 7L), 0L)
})
