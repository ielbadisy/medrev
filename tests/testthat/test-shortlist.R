# 60 records: 12 relevant (statin trials), 48 not.
pool <- function() {
  set.seed(1)
  w <- function(v) vapply(seq_along(v), function(i) paste(v[[i]], paste(sample(letters[1:26], 5), collapse = "x")), "")
  d <- data.frame(title = w(c(rep("Statins randomised trial in adults", 12), rep(c("Cohort of diet", "Mouse models of sleep", "Surgery case report"), 16))),
                  abstract = w(c(rep("Adults were randomised to a statin or placebo. Mortality was lower.", 12),
                                 rep(c("We followed people and their diet.", "Mice slept less.", "One patient had surgery."), 16))),
                  pmid = as.character(1001:1060), year = 2020L)
  suppressMessages(medrev(d[sample(60), ], source = "test"))
}
truth <- function(s) ifelse(grepl("^Statin", s$title), "include", "exclude")
CRIT <- c("randomised trial", "adults taking statins")
q <- suppressMessages

test_that("prioritize() ranks from the criteria, then learns from the decisions", {
  r <- pool()
  s <- as.data.frame(q(prioritize(r, CRIT, n = 12)))
  expect_true(all(truth(s) == "include"))
  expect_true(all(is.na(s$decision)) && !is.unsorted(-s$score))
  # misleading criteria: the decisions take over
  s <- as.data.frame(q(prioritize(r, "sleep", n = 60)))
  s <- s[c(1:5, which(truth(s) == "include")[1:2]), ]; s$decision <- truth(s)
  s2 <- as.data.frame(q(prioritize(q(screen(r, sheet = s)), "sleep", n = 10)))
  expect_true(all(truth(s2) == "include"))
  expect_false(any(s2$id %in% s$id))
})

test_that("the ranking is the exact solution of the weighted SVM", {
  r <- pool(); d <- as.data.frame(r)[c(1:20, 41:45), ]; d$decision <- c(truth(d)[1:20], rep(NA, 5))
  s <- medrev:::mr_rank_records(d, "statin", c(0.5, 2))
  W <- function(x) { x <- strsplit(gsub("s\\b", "", tolower(x)), "[^a-z0-9]+")[[1]]; x <- x[nchar(x) > 1]; c(x, paste(x[-length(x)], x[-1])) }
  tok <- lapply(c(paste(d$title, d$abstract), "statin"), W); voc <- unique(unlist(tok[1:25]))
  M <- t(vapply(tok, function(t) as.numeric(table(factor(t, voc))), numeric(length(voc))))
  len <- vapply(tok, function(t) (length(t) + 1) / 2, 1); n <- 25
  X <- M * 2.2 / (M + 1.2 * (.25 + .75 * len / mean(len[1:n])))
  X <- sweep(X, 2, log((1 + n) / (1 + colSums(M[1:n, ] > 0))) + 1, "*"); X <- cbind(X / sqrt(rowSums(X^2)), 1)
  y <- c(ifelse(d$decision[1:20] == "include", 1, -1), 1); Z <- X[c(1:20, 26), ]
  co <- ifelse(y > 0, 1, sum(y > 0) / (2 * sum(y < 0))); co <- 0.5 * co * length(y) / sum(co)
  f <- function(w) sum(w^2) / 2 + sum(co * pmax(0, 1 - y * drop(Z %*% w))^2)
  g <- function(w) w - 2 * drop(crossprod(Z, co * y * pmax(0, 1 - y * drop(Z %*% w))))
  w <- optim(rep(0, ncol(X)), f, g, method = "BFGS", control = list(reltol = 1e-14, maxit = 1000))$par
  expect_equal(s, drop(X[1:25, ] %*% w), tolerance = 1e-3)
})

test_that("rounds lead to the stopping rule and a list of the papers to read", {
  r <- pool(); k <- 0
  repeat {
    s <- q(prioritize(r, CRIT, n = 10, recall = .5)); if (attr(s, "stop")$reached || !nrow(s)) break
    s <- as.data.frame(s); s$decision <- truth(s); r <- q(screen(r, sheet = s)); k <- k + 1
  }
  expect_lt(k, 6)
  st <- attr(s, "stop")
  expect_equal(c(st$read, st$relevant, st$unread), c(10 * k, 12, 60 - 10 * k))
  f <- withr::local_tempfile(fileext = ".csv")
  r <- q(shortlist(r, file = f)); l <- read.csv(f, colClasses = "character")
  expect_equal(nrow(l), 12L); expect_true(all(truth(l) == "include")); expect_true(all(l$decision == ""))
  p <- prisma(r)
  expect_equal(p[["full_text"]], 12L); expect_equal(p[["not_read"]], 60L - 10L * k); expect_equal(p[["excluded"]], 48L)
  expect_equal(p[["included"]], 0L); expect_equal(p[["awaiting"]], 12L)
  l$decision <- rep(c("include", "exclude"), c(9, 3)); write.csv(l, f, row.names = FALSE)
  p <- prisma(q(screen(r, sheet = f)))
  expect_equal(c(p[["included"]], p[["full_text_excluded"]], p[["excluded"]]), c(9L, 3L, 48L))
  expect_output(print(p), "papers to read in full")
  expect_error(q(prioritize(r, CRIT)), "closed"); expect_error(q(shortlist(r)), "closed")
})

test_that("the stopping test is the hypergeometric test of the last rounds", {
  df <- data.frame(id = as.character(1:200), decision = c(rep("include", 10), rep("exclude", 90), rep(NA, 100)))
  rd <- data.frame(id = as.character(1:100), batch = rep(1:2, each = 50), ranked = TRUE)
  p <- c(phyper(10, 11, 189, 100), phyper(0, 1, 149, 50))
  expect_equal(medrev:::mr_stop_test(df, rd, .95)$p, min(p))
  rd$ranked[60] <- FALSE                       # last round not ranked: no window is valid
  expect_true(is.na(medrev:::mr_stop_test(df, rd, .95)$p))
  expect_false(medrev:::mr_stop_test(df, NULL, .95)$reached)
})

test_that("records excluded by a rule are neither ranked nor used to learn", {
  r <- q(screen(pool(), exclude = grepl("^Cohort", title), reason = "design"))
  s <- as.data.frame(q(prioritize(r, CRIT, n = 60)))
  expect_equal(nrow(s), 44L); expect_false(any(grepl("^Cohort", s$title)))
})

test_that("with a model, only a checked quote excludes a record", {
  ans <- function(d, k = "null", q = "null") sprintf('{"decision": "%s", "criterion": %s, "quote": %s}', d, k, q)
  v <- function(a) medrev:::mr_read_verdict(a, "Mice slept less. A study.", CRIT)
  expect_equal(v(ans("exclude", 2, '"mice slept"'))[1], "exclude")
  expect_equal(v(ans("exclude", 2, '"mice slept"'))[2], "not met: adults taking statins (\"mice slept\")")
  for (a in c(ans("exclude", 2, '"rats slept"'), ans("exclude", 9, '"mice slept"'), ans("exclude"), ans("exclude", 1, '""'), "sorry", "{}", ans("maybe")))
    expect_equal(v(a)[1], "maybe")
  expect_equal(v(ans("include")), c("include", NA))

  r <- pool(); d <- as.data.frame(r); none <- which(truth(d) == "exclude")[1]
  d$abstract[none] <- NA; r <- medrev:::mr_set_df(r, d); n <- 0
  llm <- function(p, ...) { n <<- n + 1; stopifnot(grepl("2. adults taking statins", p, fixed = TRUE))
    if (grepl("TITLE: Statins", p)) ans("include") else ans("exclude", 1, dQuote(sub(".*ABSTRACT: (\\w+ \\w+).*", "\\1", p), FALSE)) }
  r <- q(shortlist(r, CRIT, llm))
  expect_equal(n, 59)
  expect_equal(as.vector(table(r$shortlist$decision)), c(47L, 12L, 1L))
  expect_equal(r$shortlist$reason[none], "no abstract")
  expect_equal(sum(medrev:::mr_which_rows(as.data.frame(r), "included")), 13L)
})

test_that("bad input is refused", {
  expect_error(q(shortlist(pool())), "No record is kept")
  expect_error(q(prioritize(pool(), character())), "criteria")
  expect_error(q(shortlist(pool(), llm = llmecho)), "criteria")
  expect_error(q(prioritize(pool(), "a", recall = 1)), "recall")
  r <- pool(); d <- as.data.frame(r); d$title[1] <- "Étude – 中文"; d$abstract[1:3] <- NA
  expect_equal(nrow(q(prioritize(medrev:::mr_set_df(r, d), "étude", n = 99))), 60L)
})
