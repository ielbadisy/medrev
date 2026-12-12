# prisma(): PRISMA-style flow counts ----------------------------------

#' PRISMA-style flow counts for a review
#'
#' Derives the identification / de-duplication / screening / inclusion counts
#' from the review's stage log and current screening decisions.
#'
#' Only records with an explicit `"include"` decision count as studies
#' included. Records with no decision yet are reported separately as
#' awaiting a decision, and `"maybe"` records as undecided.
#'
#' After [shortlist()], the two stages are separate. `excluded` then counts the
#' records excluded on title and abstract, and the vector has three more elements:
#' `not_read` (those among them that were never read), `full_text` (papers on the
#' list) and `full_text_excluded`.
#'
#' @param x A `medrev` object.
#'
#' @return A `medrev_prisma` object: a named integer vector of counts with a
#'   print method that lays out the flow. Its elements are `identified`,
#'   `duplicates_removed`, `flagged_for_review`, `after_deduplication`,
#'   `screened`, `excluded`, `maybe`, `awaiting`, `included` and
#'   `included_with_pdf`.
#' @export
#'
#' @examples
#' \dontrun{
#' r <- pubmed("sepsis biomarkers", n = 200) |> dedup(fuzzy = TRUE)
#' r <- screen(r, exclude = year < 2010, reason = "pre-2010")
#' prisma(r)
#' }
prisma <- function(x) {
  mr_assert(x)
  df <- mr_df(x)
  st <- as.data.frame(x$stages)

  stage_n <- function(name, default) {
    hit <- which(st$stage == name)
    if (length(hit)) st$n[[hit[[length(hit)]]]] else default
  }
  # Records identified = the peak count before de-duplication, across the
  # initial search, any add() calls, and c() merges.
  pre <- st$n[st$stage %in% c("identified", "added", "combined")]
  identified <- if (length(pre)) max(pre) else nrow(df)
  after_dedup <- stage_n("deduplicated", identified)
  dup_removed <- max(identified - after_dedup, 0L)
  flagged <- nrow(attr(x, "review_candidates") %||% data.frame())

  excluded <- sum(df$decision %in% "exclude")
  maybe <- sum(df$decision %in% "maybe")
  awaiting <- sum(is.na(df$decision))
  is_inc <- df$decision %in% "include"
  included <- sum(is_inc)
  with_pdf <- sum(is_inc & !is.na(df$pdf_url) & nzchar(df$pdf_url))

  two <- c()
  if (!is.null(x$shortlist)) {
    s <- x$shortlist[match(df$id, x$shortlist$id), ]
    listed <- s$decision %in% c("include", "maybe")
    excluded <- sum(df$decision %in% "exclude" & !listed)
    two <- c(not_read = sum(s$reason %in% .mr_unread & !listed), full_text = sum(listed),
             full_text_excluded = sum(listed & df$decision %in% "exclude"))
  }

  counts <- c(
    identified = as.integer(identified),
    duplicates_removed = as.integer(dup_removed),
    flagged_for_review = as.integer(flagged),
    after_deduplication = as.integer(after_dedup),
    screened = as.integer(nrow(df)),
    excluded = as.integer(excluded),
    maybe = as.integer(maybe),
    awaiting = as.integer(awaiting),
    included = as.integer(included),
    included_with_pdf = as.integer(with_pdf)
  )
  if (length(two)) counts <- c(counts, vapply(two, as.integer, 1L))
  structure(counts, class = "medrev_prisma")
}

#' @export
print.medrev_prisma <- function(x, ...) {
  row <- function(label, n) cat(format(label, width = 32), format(n, big.mark = ","), "\n")
  cat("PRISMA flow\n")
  row("records identified", x[["identified"]])
  row("  duplicates removed", -x[["duplicates_removed"]])
  if (x[["flagged_for_review"]] > 0)
    row("  borderline duplicates flagged", x[["flagged_for_review"]])
  row("records after de-duplication", x[["after_deduplication"]])
  row("records screened", x[["screened"]])
  row("  excluded", -x[["excluded"]])
  if ("full_text" %in% names(x)) {
    if (x[["not_read"]] > 0) row("    of which never read", x[["not_read"]])
    row("papers to read in full", x[["full_text"]])
    row("  excluded", -x[["full_text_excluded"]])
  }
  if (x[["maybe"]] > 0)
    row("  undecided (maybe)", x[["maybe"]])
  if (x[["awaiting"]] > 0)
    row("  awaiting decision", x[["awaiting"]])
  row("studies included", x[["included"]])
  row("  with an open-access PDF", x[["included_with_pdf"]])
  invisible(x)
}

#' @export
as.data.frame.medrev_prisma <- function(x, ...) {
  data.frame(step = names(x), n = as.integer(x), row.names = NULL)
}
