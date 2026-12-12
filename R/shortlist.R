# prioritize() and shortlist(): from search results to the papers to read in full -------
# The ranking is compiled code (src/rank.cpp) and calls no model. A review keeps two
# extra tables: `$reading`, which records were read on a sheet and in which batch, and
# `$shortlist`, the title and abstract decisions once this stage is closed.

#' Rank the records still to be read
#'
#' Gives the next records to screen on title and abstract, the most promising
#' first. The ranking starts from your criteria and learns from your decisions, so
#' relevant papers come early and the last ones can often be left unread. It
#' runs locally in compiled code, with no language model. In simulations on
#' 94 published reviews it ranked as well as our implementation of the default ASReview
#' models (ELAS u4 and u5).
#'
#' Work in rounds. Fill the `decision` column (`"include"`, `"exclude"` or
#' `"maybe"`), give the sheet back with `screen(r, sheet = )`, and call
#' `prioritize()` again. Finish with [shortlist()].
#'
#' Records are described by their words and pairs of neighbouring words, with BM25
#' weights and plurals merged. A linear support vector machine is fitted to the
#' records already read, with the criteria as one more included record. Before the
#' first exclusion, records are ranked by similarity to the criteria.
#' Records excluded by a rule in [screen()] are left out.
#'
#' @section When to stop:
#' After each round, the function tests whether enough relevant records were
#' found (Callaghan and Müller-Hansen 2020). It asks how likely the last rounds
#' would be, with so few relevant records, if less than `recall` of all relevant records
#' had been found. Below 5%, it says that you can stop. The test assumes that
#' ranked records are at least as likely to be relevant as records drawn at
#' random. It allows an error and does not replace your judgement, so report the
#' rule in your review.
#'
#' The rule is cautious. In simulations on 94 published reviews, in rounds of 50 records,
#' the default `recall = 0.9` stopped after 72% of the records on average. It had then
#' found 99% of the relevant records on average, and never less than 92%. With few relevant
#' records or a small search, expect to read nearly everything. Stopping after 50
#' exclusions in a row, a common habit, found about 70% of them.
#'
#' @param x A `medrev` object.
#' @param criteria Your inclusion criteria, as a character vector.
#' @param n Number of records to read in this round.
#' @param file Optional path of a CSV file for the sheet.
#' @param recall Share of the relevant records to find before stopping.
#'
#' @return A `basetable` with one row per record to read and an empty `decision`
#'   column (invisibly with `file`). Its attribute `"stop"` holds the numbers of
#'   records read, relevant and unread, the p-value of the stopping test and
#'   `reached`, `TRUE` when you can stop.
#' @references Callaghan MW, Müller-Hansen F (2020). Statistical stopping criteria
#'   for automated screening in systematic reviews. *Systematic Reviews*, 9, 273.
#'   \doi{10.1186/s13643-020-01521-4}
#' @seealso [shortlist()]
#' @export
#'
#' @examples
#' \dontrun{
#' crit <- c("randomised trial", "adults with sepsis", "reports mortality")
#' prioritize(r, crit, n = 50, file = "round1.csv")   # fill in `decision`, then:
#' r <- screen(r, sheet = "round1.csv")
#' prioritize(r, crit, n = 50, file = "round2.csv")   # better ranked, and so on
#' r <- shortlist(r, file = "to_read.csv")
#' }
prioritize <- function(x, criteria, n = 50L, file = NULL, recall = 0.9) {
  mr_assert(x)
  mr_check_criteria(criteria)
  n <- mr_check_count(n, "n")
  if (!is.numeric(recall) || length(recall) != 1L || recall <= 0 || recall >= 1) {
    mr_stop("{.arg recall} must be a single number between 0 and 1.")
  }
  if (!is.null(x$shortlist)) mr_stop("Title and abstract screening is closed: {.fn shortlist} was already called.")
  df <- mr_df(x)
  st <- mr_stop_test(df, x$reading, recall)
  open <- is.na(df$decision)
  pool <- open | df$id %in% x$reading$id
  score <- rep(NA_real_, nrow(df))
  if (any(open)) score[pool] <- mr_rank_records(df[pool, ], criteria)
  o <- which(open)[order(-score[open])]
  sheet <- as.data.frame(mr_screen_sheet(df[utils::head(o, n), , drop = FALSE]))
  sheet$score <- round(score[utils::head(o, n)], 4)
  first <- c("id", "score", "title", "abstract", "decision", "exclude_reason")
  sheet <- sheet[c(first, setdiff(names(sheet), first))]

  if (st$read) cli::cli_alert_info("{st$read} record{?s} read, {st$relevant} relevant, {st$unread} unread.")
  if (st$reached) {
    cli::cli_alert_success("You can stop: the test supports that at least {100 * recall}% of the relevant records are found (p = {signif(st$p, 2)}).")
  } else if (st$read && st$unread) {
    cli::cli_alert_info("Keep reading: the stopping rule is not met yet.")
  }
  sheet <- structure(basetable::asbasetable(sheet), stop = st)
  if (is.null(file)) return(sheet)
  mr_check_string(file, "file")
  utils::write.csv(as.data.frame(sheet), file, row.names = FALSE, na = "")
  cli::cli_alert_success("{nrow(sheet)} record{?s} to read written to {.path {file}}.")
  invisible(sheet)
}

#' The papers to read in full
#'
#' Closes title and abstract screening. It gives one CSV file with only the papers
#' to read in full text.
#'
#' * Without `llm`, the list holds the records you kept with [screen()],
#'   usually after some rounds of [prioritize()].
#' * With `llm`, a language model first reads the title and abstract of every
#'   record that has no decision yet, against your `criteria`.
#'
#' A wrong exclusion loses a paper, so doubt keeps it. The model answers
#' include, exclude or maybe, and `"maybe"` stays in the list. To exclude a
#' record, the model must name the criterion that fails and quote the title or
#' abstract. The quote is searched in the text, and when it is not there the record
#' stays. A record without an abstract always stays.
#'
#' **The accuracy of the model's decisions has not been evaluated.** Check them: have a
#' person screen a sample of the excluded records, or use the model as a second
#' reviewer only. Every decision and its reason are kept in `x$shortlist`.
#'
#' Fill the `decision` column after reading the full texts, then use
#' `screen(r, sheet = "to_read.csv")`. [prisma()] then counts the two stages
#' separately.
#'
#' @param x A `medrev` object.
#' @param criteria Your inclusion criteria, as a character vector, one per element.
#'   Needed with `llm`.
#' @param llm Optional model callback: `function(prompt, ...)` returning a string.
#' @param file Optional path of the CSV file.
#'
#' @return The `medrev` object, invisibly with `file`. Records on the list wait for
#'   their full-text decision, so [fetch()] and [fulltext()] select them. The others are
#'   excluded, and those never read have the reason `"not read"`. The element
#'   `$shortlist` holds the title and abstract decisions.
#' @seealso [prioritize()]
#' @export
#'
#' @examples
#' \dontrun{
#' # your own decisions
#' r <- screen(r, sheet = "round1.csv")
#' r <- shortlist(r, file = "to_read.csv")
#'
#' # or a model's
#' r <- shortlist(r, criteria = c("randomised trial", "adults with sepsis"),
#'                llm = my_model, file = "to_read.csv")
#' fetch(r, dir = "pdfs")
#' r <- screen(r, sheet = "to_read.csv")   # after reading the full texts
#' prisma(r)
#' }
shortlist <- function(x, criteria = NULL, llm = NULL, file = NULL) {
  mr_assert(x)
  if (!is.null(file)) mr_check_string(file, "file")
  if (!is.null(x$shortlist)) mr_stop("Title and abstract screening is closed: {.fn shortlist} was already called.")
  df <- mr_df(x)
  if (anyDuplicated(df$id)) mr_stop("Records have duplicate {.field id}s; run {.fn dedup} first.")
  if (!is.null(llm)) {
    mr_check_llm(llm)
    mr_check_criteria(criteria)
    df <- mr_llm_screen(df, criteria, llm)
  }
  if (!any(df$decision %in% c("include", "maybe"))) {
    mr_stop("No record is kept yet. Screen with {.fn prioritize} and {.fn screen}, or supply {.arg llm}.")
  }
  unread <- is.na(df$decision)
  df$decision[unread] <- "exclude"
  df$reason[unread] <- .mr_unread
  keep <- df$decision %in% c("include", "maybe")
  x$shortlist <- df[c("id", "decision", "reason")]
  list <- df[keep, , drop = FALSE]
  df$decision[keep] <- NA_character_
  df$reason[keep] <- NA_character_
  x <- mr_stage(mr_set_df(x, df), "shortlisted", sprintf("%d to read in full", sum(keep)))
  cli::cli_alert_success("{sum(keep)} of {nrow(df)} record{?s} to read in full ({sum(list$decision == 'maybe')} maybe).")
  if (any(unread)) cli::cli_alert_info("{sum(unread)} record{?s} never read {?is/are} left out, with the reason \"not read\".")
  if (is.null(file)) return(x)
  out <- data.frame(list[c("id", "title", "authors", "year", "journal", "doi", "pmid", "url", "pdf_url")],
                    screening = list$decision, screening_reason = list$reason,
                    decision = NA, exclude_reason = NA, notes = NA)
  utils::write.csv(out, file, row.names = FALSE, na = "")
  cli::cli_alert_success("List written to {.path {file}}.")
  invisible(x)
}

.mr_unread <- "not read"

mr_check_criteria <- function(criteria) {
  if (!is.character(criteria) || !length(criteria) || anyNA(criteria) || any(!nzchar(trimws(criteria)))) {
    mr_stop("{.arg criteria} must be a character vector, e.g. {.code c(\"randomised trial\", \"adults\")}.")
  }
}

# Scores of the records, higher = read first. C and the weight of the excluded
# records (included : excluded = 1 : 9.8) were set on 12 published reviews.
mr_rank_records <- function(df, criteria, par = c(C = 0.1, ratio = 9.242)) {
  txt <- function(v) ifelse(is.na(v), "", v)
  text <- tolower(enc2utf8(c(paste(txt(df$title), txt(df$abstract)), paste(criteria, collapse = " "))))
  lab <- ifelse(is.na(df$decision), NA_integer_, as.integer(df$decision %in% c("include", "maybe")))
  .Call(mr_rank, text, lab, as.double(par))
}

# Stopping test on the rounds read so far. A window is the last rounds in a row that came
# from prioritize(). H0: the window started with more relevant records left than `recall` allows.
mr_stop_test <- function(df, reading, recall) {
  read <- reading[reading$id %in% df$id[!is.na(df$decision)], , drop = FALSE]
  unread <- sum(is.na(df$decision))
  rel <- df$decision[match(read$id, df$id)] %in% c("include", "maybe")
  out <- list(read = NROW(read), relevant = sum(rel), unread = unread, p = NA_real_, reached = FALSE)
  if (!sum(rel)) return(out)
  if (!unread) return(utils::modifyList(out, list(p = 0, reached = TRUE)))
  b <- sort(unique(read$batch))
  bad <- b[!tapply(read$ranked, read$batch, all)]
  p <- vapply(b[b > max(bad, 0)], function(k) {
    w <- read$batch >= k
    left <- sum(w) + unread                                     # records left when the window starts
    miss <- floor(sum(rel) / recall - sum(rel[!w]) + 1)         # fewest relevant among them under H0
    if (miss > left) 0 else stats::phyper(sum(rel[w]), miss, left - miss, sum(w))
  }, numeric(1))
  if (length(p)) out[c("p", "reached")] <- list(min(p), min(p) < 0.05)
  out
}

.mr_screen_prompt <- paste0(
  "You screen records for a systematic review on title and abstract. A record is ",
  "included only if it can meet every criterion:\n{criteria}\n\n",
  "Answer \"exclude\" only if the title or abstract shows that a criterion is not met. ",
  "Then give the number of that criterion and a short verbatim quote, copied exactly ",
  "from the title or abstract, that shows it. Answer \"include\" if every criterion is ",
  "met, and \"maybe\" if the text does not allow a decision. Reply with a single JSON ",
  "object and nothing else:\n",
  "{\"decision\": \"include\", \"exclude\" or \"maybe\", \"criterion\": number or null, ",
  "\"quote\": \"verbatim text\" or null}\n\nTITLE: {title}\n\nABSTRACT: {abstract}"
)

mr_llm_screen <- function(df, criteria, llm) {
  todo <- which(is.na(df$decision))
  crit <- paste(sprintf("%d. %s", seq_along(criteria), criteria), collapse = "\n")
  cli::cli_progress_bar("Screening", total = length(todo))
  for (i in todo) {
    cli::cli_progress_update()
    a <- df$abstract[[i]]
    res <- if (is.na(a) || !nzchar(trimws(a))) c("maybe", "no abstract") else {
      p <- .mr_screen_prompt
      for (k in list(c("{criteria}", crit), c("{title}", df$title[[i]]), c("{abstract}", a))) {
        at <- regexpr(k[[1]], p, fixed = TRUE)
        p <- paste0(substr(p, 1, at - 1), k[[2]], substring(p, at + nchar(k[[1]])))
      }
      mr_read_verdict(mr_call_llm(llm, p), paste(df$title[[i]], a), criteria)
    }
    df$decision[[i]] <- res[[1]]
    df$reason[[i]] <- res[[2]]
    df$screened_at[[i]] <- mr_now()
  }
  cli::cli_progress_done()
  df
}

# A reply -> c(decision, reason). An exclusion that cannot be checked becomes "maybe".
mr_read_verdict <- function(reply, text, criteria) {
  m <- mr_json_block(reply)
  o <- if (!is.null(m)) tryCatch(jsonlite::fromJSON(m), error = function(e) NULL)
  one <- function(v) if (length(v) == 1L && !is.na(v)) as.character(v) else ""
  d <- if (is.list(o)) tolower(one(o$decision)) else ""
  if (d == "include") return(c("include", NA))
  if (d == "maybe") return(c("maybe", "the model was unsure"))
  if (d != "exclude") return(c("maybe", "no valid answer from the model"))
  k <- suppressWarnings(as.integer(one(o$criterion)))
  q <- one(o$quote)
  found <- nzchar(mr_norm_text(q)) && grepl(mr_norm_text(q), mr_norm_text(text), fixed = TRUE)
  if (!k %in% seq_along(criteria) || !found) return(c("maybe", "exclusion without a valid criterion and quote"))
  c("exclude", sprintf("not met: %s (\"%s\")", criteria[[k]], q))
}
