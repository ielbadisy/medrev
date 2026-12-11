D <- data.frame(record_id = c("A", "B", "A"), outcome = c("death", "death", "stroke"), measure = "OR",
                events_e = c(9, 12, 3), n_e = c(42, 50, 42), events_c = c(15, 20, 5), n_c = c(41, 52, 41))
F <- form("ma", "binary")
m <- function(d, ...) suppressMessages(manual(d, F, ...))
df <- function(x) as.data.frame(suppressMessages(x))

test_that("a hand-filled table gives the effect sizes of escalc()", {
  es <- df(effectsizes(m(D)))
  expect_equal(es$record_id, c("A", "A", "B"))
  expect_equal(es$outcome, c("death", "stroke", "death"))
  expect_true(all(es$derived == "counts"))
  skip_if_not_installed("metafor")
  o <- metafor::escalc("OR", ai = events_e, n1i = n_e, ci = events_c, n2i = n_c, data = D[c(1, 3, 2), ])
  expect_equal(es$yi, as.numeric(o$yi)); expect_equal(es$vi, as.numeric(o$vi))
})

test_that("verify() applies the rules and asks for no quote", {
  expect_equal(nrow(df(verify(m(D)))), 0L)
  bad <- D; bad$events_e[2] <- 60
  expect_equal(df(verify(m(bad)))$check, "events_exceed_n")
  rev <- transform(D[1, ], estimate = 3.53, ci_low = 1.03, ci_high = 12.03)
  expect_equal(df(verify(m(rev)))$check, "effect_direction")
})

test_that("quotes given by the reviewer are checked against the record's text", {
  d <- transform(D[1:2, ], events_e_quote = c("Nine of 42 died", "thirteen died"))
  expect_equal(df(verify(m(d)))$check, "number_not_in_quote")
  ch <- suppressMessages(chunk(chunkable_review()))
  id <- as.data.frame(ch)$record_id[[1]]
  q <- data.frame(record_id = c(id, "elsewhere"), outcome = "x", outcome_quote = "not in the text")
  expect_equal(df(verify(m(q), ch))$record_id, id)
  q$outcome_quote <- substr(as.data.frame(ch)$text[[1]], 1, 20)
  expect_equal(nrow(df(verify(m(q), ch))), 0L)
  d$events_e_quote[2] <- NA
  expect_equal(df(verify(m(d)))$check, "quote_missing")
})

test_that("agreement() compares two reviewers", {
  d2 <- D; d2$events_c[2] <- 21
  ag <- df(agreement(m(D), m(d2[3:1, ]), type = "effect"))
  bad <- ag[ag$status != "agree", ]
  expect_equal(c(bad$record_id, bad$field, bad$value_a, bad$value_b), c("B", "events_c", "20", "21"))
})

test_that("the sheet lists the included records and survives a CSV round trip", {
  r <- fake_review()
  expect_equal(nrow(manual(r, F)), 5L)
  r <- suppressMessages(screen(r, include = year == 2020))
  s <- as.data.frame(manual(r, F))
  expect_equal(s$record_id, "pmid:3")
  s[c("outcome", "measure", "events_e", "n_e", "events_c", "n_c")] <- list("death", "RR", 1204, 2000, 1300, 2000)
  f <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(s, f, row.names = FALSE, na = "")
  es <- df(effectsizes(expect_no_warning(m(f))))
  expect_equal(es$yi, log(1204 / 1300)); expect_equal(es$measure, "RR")
})

test_that("one-row forms work and refuse a repeated study", {
  s <- data.frame(study = c("A", "B"), design = "RCT", n_total = c("1,204", "83"))
  x <- suppressMessages(manual(s, form("sr"), id = "study"))
  expect_equal(as.data.frame(extractions(x))$n_total, c(1204, 83))
  expect_error(suppressMessages(manual(rbind(s, s), form("sr"), id = "study")), "more than once")
})

test_that("entries that would be misread are refused", {
  d <- data.frame(record_id = "A", estimate = "0,69")
  expect_error(m(d), "decimal comma")
  d$estimate <- "0,695"; expect_error(m(d), "decimal comma")
  d$estimate <- "high"; expect_error(m(d), "must hold numbers")
  d$estimate <- "NR"; expect_no_error(m(d))
  expect_warning(m(cbind(D, event_e = 1)), "event_e")
  expect_error(m(D[-1]), "record_id")
  expect_error(m(transform(D, record_id = c("A", NA, "B"))), "Every row")
  expect_error(m(data.frame(record_id = "A", zzz = 1)), "no column of the form")
})
