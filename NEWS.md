# medrev 0.9.0

* New `prioritize()`: ranks the records still to be read on title and abstract,
  the most promising first. It starts from your criteria and learns from your
  decisions. The ranking is compiled code (BM25-weighted words and word pairs,
  linear support vector machine) and needs no language model. A statistical
  stopping rule says when you can stop reading.
* New `shortlist()`: closes title and abstract screening and writes a CSV file
  with only the papers to read in full. With a model callback, the model screens
  the unread records against your criteria. It can exclude a record only with a
  failed criterion and a quote that is found in the title or abstract.
* `prisma()` counts title and abstract screening and full-text reading separately
  after `shortlist()`.
* `pubmed()` reads missing abstracts from PubMed Central. Europe PMC returns no
  abstract for some articles that have one there, often recent ones.
* Searches retry timeouts and dropped connections, as `fetch()` already did.
* medrev now contains C++ code.

# medrev 0.8.5

* New `manual()`: data extraction without a language model. It gives an empty
  extraction sheet for the included records, and reads the filled sheet back
  so that `verify()`, `agreement()`, `studies()` and `effectsizes()` work on it.
  Supporting quotes are optional (`<field>_quote` columns).

# medrev 0.8.4

* `effectsizes()` applies the 0.5 continuity correction to risk differences
  with a zero cell (no events or all events in an arm), as
  `metafor::escalc()` does. Before, an arm with all events had zero variance
  and the standard error was too small.
* `verify()` reads English numbers written in words in a quote ("Nine",
  "two hundred and sixty-two", "none"), so a correct count written in words
  no longer raises a `number_not_in_quote` warning.
* New `verify()` rule `effect_direction` (warning): the extracted counts
  favour the other arm than a reported OR, RR or HR whose confidence interval
  excludes 1. It catches swapped arms, and estimates reported for control
  versus intervention, before they enter a pooled analysis reversed.
* A failed request to Europe PMC, Unpaywall or a publisher now stops with one
  readable error ("Request to Europe PMC failed: HTTP 503 ...") with the
  underlying error chained as its cause. Before, the cause was mixed into the
  message, so any braces in a remote reply were read as markup and could end
  in a recursion error.
* `fetch()` retries timeouts and dropped connections, including the lookup in
  the PMC open-access bucket. Before, one slow lookup made an available
  article count as failed. Downloads give up after 60 seconds instead of 120.
* The download log of `fetch()` has a new column `reason` ("HTTP 404",
  "not a PDF (text/html)", "timeout") for every failed download.

# medrev 0.8.3

* `prisma()` counts as "studies included" only records with an `"include"`
  decision. Records with no decision yet are reported separately as
  `awaiting` ("awaiting decision" in the printed flow and in
  `reviewbrief()`). Before, undecided records were counted as included.
* The fuzzy title distance used by `dedup(fuzzy = TRUE)` and `fuzzymatch()`
  is now divided by the length of the longer title, so it is symmetric and
  lies in `[0, 1]`. Before, it was divided by the incoming title's length
  only and could exceed 1. The help page of `dedup()` now documents the rule:
  drop at `d <= cutoff / 2`, keep and flag for review up to `cutoff`.
* Tests check that the deprecated underscore aliases still work and that the
  vignettes and README use only the new names.

# medrev 0.8.2

* Exported functions are renamed to glued lowercase (no underscores). The old names remain as deprecated wrappers for one release.
* Requires basetable >= 1.4.5 (`asbasetable()`).

| Old | New |
|---|---|
| `fuzzy_match` | `fuzzymatch` |
| `is_medrev` | `ismedrev` |
| `llm_echo` | `llmecho` |
| `medrev_cache_clear` | `medrevcacheclear` |
| `medrev_cache_path` | `medrevcachepath` |
| `medrev_email` | `medrevemail` |
| `review_brief` | `reviewbrief` |
| `search_log` | `searchlog` |
| `term_counts` | `termcounts` |
| `year_counts` | `yearcounts` |

# medrev 0.8.1

* Subsetting a `form()` by columns returns a plain data frame when a form
  column is dropped, so `print()` no longer fails ("replacement has 0 rows").
* `extract()` now reads pretty-printed (multi-line) JSON replies and ignores
  notes the model adds after the JSON. Before, such replies were not parsed.
* `verify()` and the number coercion in `extract()` read decimals written with
  a middle dot (`3·53`, as in The Lancet) as decimal points.
* `fetch()` and `pdftext()` save and look up a record's PDF under its record
  id when the file-name template uses a field the record lacks (for example
  `{pmid}` for a record without a PMID). Before, all such records were
  written to `NA.pdf` and overwrote each other.

# medrev 0.8.0

Data extraction for systematic reviews and meta-analysis.

* `form()` builds typed extraction forms: `form("sr")` for study
  characteristics (one row per study) and `form("ma")` for effect data (one
  row per outcome, comparison and timepoint), with `add =` and `drop =`.
* `extract()` takes a `form =`. The model returns every value with a
  verbatim supporting quote; values are coerced to the field type. Effect
  data are stored as `type = "effect"` insights. `fields =` still works for
  a named vector of free-text fields.
* `extractions()` gains `type = "effect"` and `quotes = TRUE`.
* `verify()` checks extracted values: quotes not found in the source text,
  numbers absent from their quote, estimates outside their CI, impossible
  counts, SDs or p-values, arm sizes above the study total, and records that
  share a trial registration.
* `agreement()` compares two extractions field by field (double extraction).
* `studies()` groups records reporting the same trial by registration.
* `effectsizes()` returns one effect size per effect row on the pooling scale
  (log for OR / RR / HR) with its standard error, from the reported CI or
  p-value, or computed from 2x2 counts or means and SDs (Hedges' g for SMD);
  ready for `metafor::rma()` or `meta::metagen()`.
* `pdftext()` reads local PDFs (with 'pdftools' or the `pdftotext` program)
  for `chunk()`, which now also accepts a list of full-text tables.
* `medrev()` builds a review from a table of records, e.g. an Embase or
  Cochrane export, to combine with Europe PMC searches.
* `fetch()` takes Europe PMC articles from the PMC open-access bucket
  published by NCBI, as Europe PMC PDF links now sit behind a browser check.
* New vignette `vignette("extraction")`, run offline end to end.

# medrev 0.7.0

* `screen()` gains `file =` to write the blank screening sheet to CSV, and
  `sheet =` now also accepts a path to such a CSV - a spreadsheet round trip
  without hand-rolling `write.csv()` / `read.csv()`.
* `resolve()` runs the Unpaywall and citation-metadata lookups as a
  concurrent batch (`max_active`, default 5) instead of one blocking request
  per DOI, and caches every link it finds on disk (keyed by record id) so
  re-resolving an overlapping review skips the network. `cache = FALSE` opts
  out; `medrev_cache_path()` / `medrev_cache_clear()` manage the cache.
* New getting-started vignette, including a concrete Claude API callback for
  the enrichment layer.

# medrev 0.6.0

The optional model-assisted enrichment layer. A "model" is any function
`function(prompt, ...)` returning a string; medrev builds the grounded
prompts and parses the responses, and generated content is kept in a
`medrev_insights` table, never written back into the records.

* `chunk()` - split each record's abstract (or `fulltext()` output) into
  overlapping word windows (`medrev_chunks`).
* `summarize()` - one grounded summary per record, or one over all chunks.
* `extract()` / `extractions()` - pull a fixed set of JSON fields from the
  evidence and flatten them to one row per study.
* `synthesize()` - a cross-study synthesis from the summaries / extractions.
* `review_brief()` - assemble a Markdown brief (search log, PRISMA flow,
  synthesis, per-study notes, references); `file =` writes it out.
* `llm_echo()` - a deterministic stub model for trying the plumbing.
* `c()` also merges `medrev_insights` tables.

# medrev 0.5.0

* `preprints()` - a medRxiv / bioRxiv backend. The API has no text search, so
  it scans a publication-date window and keeps records whose
  title/abstract/category contain the query words.
* `c()` (`c.medrev`) merges the records, search logs, and stage logs of
  several `medrev` objects, deduping by `id` - e.g.
  `c(pubmed(...), preprints(...))`.
* `prisma()` counts `c()` merges in the "records identified" total.

# medrev 0.4.0

* `year_counts()` - publications per year over the full observed range (gap
  years zero-filled), optionally cumulative.
* `term_counts()` - keyword / MeSH term frequencies, with `min_n` and `top`.
* `fulltext()` - download the JATS full text Europe PMC serves for
  open-access PMC articles, optionally flattened to plain text.
* `pubmed(ids = )` now also accepts PMC identifiers (`PMCxxxxxxx`).
* Records from medRxiv / bioRxiv and other preprints are tagged
  `source = "preprint"`.
* Added an R-CMD-check GitHub Action.

# medrev 0.3.0

* `add()` appends a further query or identifier lookup to an existing review,
  merging new records and skipping ids already present.
* `search_log()` returns the per-search audit log (one row per `pubmed()` /
  `add()` call).
* `prisma()` counts `add()` stages in the "records identified" total.

# medrev 0.2.0

* `fetch()` gains `limit` to cap the number of downloads; records with a
  resolved link are taken first.
* `print.medrev`, `print.medrev_prisma`, and `summary.medrev` now write to
  stdout with `cat()` instead of `cli`, so their output is visible in
  scripts, reports, and knitr (previously silent there).
* `bibliography()` no longer doubles the sentence period when a title or
  journal name already ends with one.
* README now knits an executed end-to-end workflow against Europe PMC.

# medrev 0.1.0

First release. A base-R-style pipeline for topic-driven biomedical literature
reviews, built on Europe PubMed Central and the `basetable` engine.

* `pubmed()` - start a review from a research question or a list of PMIDs /
  DOIs; returns a `medrev` object with a stable record schema.
* `dedup()` - remove duplicate records on DOI / PMID / PMCID / normalised
  title, with an optional fuzzy-title pass and a borderline-match audit.
* `screen()` - record inclusion / exclusion decisions by condition or from an
  editable sheet.
* `resolve()` - attach open-access PDF links from Europe PMC full text,
  Unpaywall, and publisher `citation_pdf_url` metadata.
* `fetch()` - download the open-access PDFs, rejecting non-PDF responses;
  returns a download log.
* `prisma()` - PRISMA-style flow counts derived from the stage log.
* `bibliography()` - export records to RIS, BibTeX, or CSV.
* `fuzzy_match()` - normalised edit-distance title matcher.

Only open-access content is downloaded; closed-access hits are reported,
never scraped.
