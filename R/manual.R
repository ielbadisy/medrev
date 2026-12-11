# manual(): hand extraction, no model ---------------------------------
# Stores a filled-in table in the same shape as extract(), so the checks, the
# comparison of two reviewers and the effect sizes work on it unchanged.

#' Use data extracted by hand
#'
#' The way through data extraction without a language model. A table filled in
#' by a reviewer becomes a `medrev_insights` object, like the output of
#' [extract()], so [verify()], [agreement()], [studies()] and [effectsizes()]
#' accept it.
#'
#' * `manual(r, form("ma"))`, with a `medrev` object, returns an empty
#'   **extraction sheet**: one row per included record (per record when none is
#'   screened yet), with one column per field of the form. Save it with
#'   `write.csv()` and fill it in. For several outcomes or timepoints of a
#'   study, copy its row.
#' * `manual(sheet, form("ma"))` reads the filled sheet back.
#'
#' Quotes are optional. To keep the sentence that supports a value, add a
#' column `<field>_quote`, for example `events_e_quote`. [verify()] then checks
#' the quote as it does for a model. A field without a quote column only goes
#' through the rules on the values.
#'
#' @param data A `medrev` object, a data frame, or the path to a CSV file.
#' @param form The [form()] that was filled in (see [extract()]).
#' @param id Name of the column that identifies the record.
#' @param reviewer A short label recorded in the `model` column.
#'
#' @return With a `medrev` object, a `basetable` to fill in. Otherwise a
#'   `medrev_insights` object. Fields of the form that have no column are left
#'   empty, and columns that are not in the form are ignored with a warning.
#' @export
#'
#' @examples
#' d <- data.frame(
#'   record_id = c("Trial A", "Trial B"), outcome = "mortality", measure = "OR",
#'   events_e = c(9, 12), n_e = c(42, 50), events_c = c(15, 20), n_c = c(41, 52)
#' )
#' ma <- manual(d, form("ma", "binary"))
#' verify(ma)
#' effectsizes(ma)
#'
#' # a second reviewer
#' d$events_c[2] <- 21
#' ag <- agreement(ma, manual(d, form("ma", "binary")), type = "effect")
#' ag[ag$status != "agree", ]
manual <- function(data, form = medrev::form("ma"), id = "record_id", reviewer = "manual") {
  f <- mr_as_form(form)
  if (inherits(data, "medrev")) return(mr_manual_sheet(mr_df(data), f))
  if (is.character(data) && length(data) == 1L) {
    if (!file.exists(data)) mr_stop("File not found: {.path {data}}.")
    data <- utils::read.csv(data, colClasses = "character", na.strings = c("", "NA"),
                            fileEncoding = "UTF-8-BOM")
  }
  if (!is.data.frame(data)) mr_stop("{.arg data} must be a {.cls medrev} object, a data frame or a CSV path.")
  d <- as.data.frame(data)
  if (!id %in% names(d)) mr_stop("{.arg data} has no column {.field {id}}; name the record column with {.arg id}.")
  ids <- trimws(as.character(d[[id]]))
  if (any(is.na(ids) | !nzchar(ids))) mr_stop("Every row needs a value in {.field {id}}.")
  rows_form <- identical(attr(f, "unit"), "row")
  if (!rows_form && anyDuplicated(ids)) {
    mr_stop("This form has one row per study, but {.val {unique(ids[duplicated(ids)])}} appear{?s/} more than once.")
  }
  if (!any(f$field %in% names(d))) mr_stop("{.arg data} has no column of the form.")
  extra <- setdiff(names(d), c(id, "title", f$field, paste0(f$field, "_quote")))
  if (length(extra)) cli::cli_warn("Column{?s} not in the form, ignored: {.field {extra}}.")
  if (!nrow(d)) return(mr_empty_insights())

  f <- f[f$field %in% names(d), ]
  for (i in which(f$kind %in% c("number", "integer"))) mr_check_numbers(d[[f$field[[i]]]], f$field[[i]])
  one <- function(k) {
    out <- lapply(seq_len(nrow(f)), function(i) {
      v <- mr_coerce_value(d[[f$field[[i]]]][[k]], f$kind[[i]], f$choices[[i]])
      q <- d[[paste0(f$field[[i]], "_quote")]]
      if (is.null(q)) v else list(value = v, quote = as.character(q[[k]]))
    })
    stats::setNames(out, f$field)
  }
  groups <- split(seq_len(nrow(d)), factor(ids, unique(ids)))
  res <- lapply(seq_along(groups), function(g) {
    rows <- lapply(groups[[g]], one)
    data.frame(
      insight_id = sprintf("%s-%04d", if (rows_form) "eff" else "ext", g),
      type = if (rows_form) "effect" else "extraction",
      record_id = names(groups)[[g]], chunk_ids = NA_character_, n_chunks = 0L,
      text = NA_character_, data = mr_to_json(if (rows_form) list(rows = rows) else rows[[1]]),
      model = reviewer, at = mr_now(), stringsAsFactors = FALSE
    )
  })
  cli::cli_alert_success("{nrow(d)} row{?s} read for {length(groups)} record{?s}.")
  new_medrev_insights(do.call(rbind, res))
}

mr_manual_sheet <- function(df, f) {
  if (any(df$decision %in% "include")) df <- df[df$decision %in% "include", , drop = FALSE]
  out <- data.frame(record_id = df$id, title = df$title, stringsAsFactors = FALSE)
  for (fld in f$field) out[[fld]] <- rep(NA, nrow(out))
  basetable::asbasetable(out)
}

# A typed number must not change silently: refuse a decimal comma ("0,69" would
# be read as 0) and an entry with no number in it.
mr_check_numbers <- function(x, field) {
  if (is.numeric(x)) return(invisible())
  s <- trimws(as.character(x))
  s <- s[!is.na(s) & nzchar(s)]
  comma <- grepl("\\d,\\d", s) & !grepl("^-?[1-9]\\d{0,2}(,\\d{3})+(\\.\\d+)?(\\D.*)?$", s)
  if (any(comma)) {
    mr_stop("{.field {field}} has a decimal comma ({.val {s[comma][[1]]}}); use a point, or read the file with {.code read.csv2()}.")
  }
  none <- !tolower(s) %in% c("null", "na", "n/a", "nr", "not reported") & !grepl("\\d", s)
  if (any(none)) mr_stop("{.field {field}} must hold numbers, not {.val {s[none][[1]]}}.")
  invisible()
}
