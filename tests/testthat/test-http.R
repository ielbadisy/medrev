
test_that("a failed request gives one readable error, even with braces in the reply", {
  for (st in c(400, 503)) {
    httr2::local_mocked_responses(function(req) httr2::response(
      status_code = st, headers = list(`Content-Type` = "application/json"),
      body = charToRaw('{"error": "bad {query}"}')))
    e <- tryCatch(epmc_json("search", list(query = "x")), error = function(e) e)
    expect_s3_class(e, "rlang_error")
    expect_match(conditionMessage(e), sprintf("Request to Europe PMC failed: HTTP %d", st))
    expect_s3_class(e$parent, "httr2_http")
  }
})

test_that("mr_stop() keeps the parent out of the message", {
  e <- tryCatch(mr_stop("outer {1 + 1}", parent = simpleError('inner {"a": 1}')), error = function(e) e)
  expect_match(conditionMessage(e), "outer 2")
  expect_identical(conditionMessage(e$parent), 'inner {"a": 1}')
})
