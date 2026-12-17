#' Remove extra spaces
#'
#' Collapses runs of spaces, tabs and line breaks into one space and removes
#' spaces at the start and end. Non-breaking and other Unicode spaces, the
#' zero-width space and the byte-order mark (often at the start of a CSV
#' file) are handled too.
#'
#' @param x A character vector.
#' @param strip_quotes If `TRUE`, also remove quotes around the whole value,
#'   such as the apostrophe Excel puts before numbers stored as text.
#'   Default `FALSE`.
#' @return A character vector of the same length as `x`.
#' @section What is cleaned:
#' - runs of spaces, tabs and line breaks become one space;
#' - non-breaking spaces, thin spaces and the other Unicode space characters
#'   that word processors and web pages insert become ordinary spaces;
#' - the zero-width space and the byte-order mark are removed;
#' - spaces at the start and end are removed;
#' - with `strip_quotes = TRUE`, straight and curly quotes around the whole
#'   value are removed (quotes inside the value stay).
#'
#' Two values that look the same on screen but do not compare as equal
#' usually differ in one of these characters. The other bdscrub functions
#' clean spaces themselves, so `bd_squish()` is mainly for columns they do
#' not cover, such as names or free text.
#' @examples
#' bd_squish(c("  Dhaka   District ", paste0("Tk", intToUtf8(0xA0), "500"), "'01712345678"))
#' bd_squish("'01712345678", strip_quotes = TRUE)
#'
#' # Two values that look the same but are not equal until squished
#' a <- "Savar"
#' b <- paste0("Savar", intToUtf8(0xA0))
#' a == b
#' bd_squish(a) == bd_squish(b)
#' @export
bd_squish <- function(x, strip_quotes = FALSE) {
  .check_flag(strip_quotes, "strip_quotes")
  .squish(.as_utf8_chr(x), strip_quotes = strip_quotes)
}

#' Turn missing-value markers into NA
#'
#' Spreadsheets and survey exports mark missing values in many ways: "N/A",
#' "-", "#N/A", "null", "not applicable", the Bangla words for "not
#' applicable" and "no information", or an empty cell. `bd_missing()` turns
#' these into `NA` and leaves everything else unchanged. Upper and lower case
#' and extra spaces do not matter.
#'
#' Words such as "none", "unknown" or "don't know" are not treated as missing
#' by default, because in a survey they are often real answers. Add them with
#' `extra` when they mean missing in your data. The built-in list, with the
#' meaning of each marker, is the data set [bd_na_words].
#'
#' @param x A vector (character, factor or numeric).
#' @param extra Optional character vector of more markers, for example
#'   `c("none", "unknown")`.
#' @param markers The markers to use. `NULL` (the default) uses the built-in
#'   list ([bd_na_words]); give your own vector to replace it.
#' @param blank If `TRUE` (the default), empty and space-only values become
#'   `NA` too.
#' @return `x` with the markers set to `NA`, of the same type and length.
#' @section The built-in markers:
#' "na", "n/a", "n.a.", "n.a", "null", "nan", "-", "--", "---", ".", "?",
#' "missing", "not applicable", "not available", the spreadsheet errors
#' "#N/A", "#VALUE!", "#REF!", "#DIV/0!", "#NAME?", "#NUM!", "#NULL!", and
#' three Bangla markers ("not applicable" in two spellings and "no
#' information"). The data set [bd_na_words] lists them with their meaning.
#'
#' @section How values are compared:
#' The whole value must be a marker, after removing spaces at the ends and
#' ignoring upper and lower case: `" N/A "` and `"n/a"` are missing, but
#' `"N/A at time of survey"` and `"0"` are not. Zero is never treated as
#' missing.
#'
#' @section Types:
#' - character: markers become `NA_character_`;
#' - factor: marker levels are dropped and their values become `NA`;
#' - numeric and logical: returned unchanged (they cannot hold markers).
#'
#' Call `bd_missing()` before [bd_number()], [bd_amount()] or [bd_place()]
#' when you want markers counted as missing instead of as values that could
#' not be read. [bd_check()] and [bd_clean()] do this for you.
#' @examples
#' bd_missing(c("23", "N/A", " - ", "#N/A", "none", "41"))
#' bd_missing(c("23", "none", "unknown"), extra = c("none", "unknown"))
#'
#' # Only whole values are markers
#' bd_missing(c("N/A", "N/A at time of survey", "0", "?"))
#'
#' # Factors keep their type
#' bd_missing(factor(c("yes", "no", "N/A")))
#' @export
bd_missing <- function(x, extra = NULL, markers = NULL, blank = TRUE) {
  .check_flag(blank, "blank")
  if (!is.null(markers) && !is.character(markers) || !is.null(extra) && !is.character(extra)) {
    stop("`markers` and `extra` must be character vectors.", call. = FALSE)
  }
  if (is.null(markers)) markers <- .tab_na_words
  key <- function(v) tolower(.bn_key(.squish(.as_utf8_chr(v))))
  hit <- key(x) %in% key(c(markers, extra))
  if (blank) hit <- hit | !.nonblank(x)
  hit <- hit & !is.na(x)
  if (is.factor(x)) {
    x[hit] <- NA
    return(droplevels(x, exclude = NA))
  }
  x[hit] <- NA
  x
}
