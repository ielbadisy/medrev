X <- '<pmc-articleset>
<article><front><article-meta><article-id pub-id-type="pmcid">PMC11</article-id>
<abstract abstract-type="graphical"><p>Picture</p></abstract>
<abstract><title>Abstract</title><sec><title>Background</title><p>Mortality <italic>fell</italic>.</p></sec><sec><title>Results</title><p>OR 0.7.</p></sec></abstract></article-meta></front></article>
<article><front><article-meta><article-id pub-id-type="pmc">12</article-id></article-meta></front></article></pmc-articleset>'

test_that("missing abstracts are read from PMC, the others are left alone", {
  d <- data.frame(pmcid = c("PMC11", "PMC12", NA, "PMC13", "PMC14"), abstract = c(NA, NA, NA, "kept", ""))
  local_mocked_bindings(ncbi_pmc_xml = function(pmcids, email) { expect_equal(pmcids, c("PMC11", "PMC12", "PMC14")); X })
  expect_equal(mr_fill_abstracts(d)$abstract, c("Background Mortality fell. Results OR 0.7.", NA, NA, "kept", NA))
})

test_that("a failure at PMC warns and keeps the search results", {
  d <- data.frame(pmcid = "PMC11", abstract = NA_character_)
  local_mocked_bindings(ncbi_pmc_xml = function(...) stop("down"))
  expect_warning(out <- mr_fill_abstracts(d), "Could not read 1 missing abstract")
  expect_equal(out, d)
  expect_equal(nrow(mr_fill_abstracts(d[0, ])), 0L)
})
