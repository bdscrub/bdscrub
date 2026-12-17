# Money amounts ---------------------------------------------------------------

# Units recognised in money amounts. Bangla words are written as escapes:
# koti = \u0995\u09cb\u099f\u09bf, lakh = \u09b2\u09be\u0996,
# lokkho = \u09b2\u0995\u09cd\u09b7, hajar = \u09b9\u09be\u099c\u09be\u09b0.
.amount_units <- data.frame(
  pattern = c(
    "crores?|cr|koti|\u0995\u09cb\u099f\u09bf",
    "billions?|bn",
    "millions?|mn",
    "lakhs?|laakh|lacs?|lokkho|lokho|lk|\u09b2\u09be\u0996|\u09b2\u0995\u09cd\u09b7",
    "thousands?|hajar|hazar|hajaar|hazaar|haajar|haazar|k|\u09b9\u09be\u099c\u09be\u09b0"
  ),
  # Units are powers of ten. The value is built as text such as "1.1e5" and
  # parsed once, which gives the nearest double to the exact amount;
  # multiplying 1.1 * 1e5 would give 110000.00000000001 instead.
  exponent = c(7L, 9L, 6L, 5L, 3L),
  stringsAsFactors = FALSE
)

.amount_unit_regex <- paste0(
  "(", paste(.amount_units$pattern, collapse = "|"), ")(?![a-z])"
)
.amount_number_regex <- "([-+]?(?:[0-9]+(?:[.][0-9]*)?|[.][0-9]+))"
.amount_token_regex <- paste0(.amount_number_regex, " ?(?:", .amount_unit_regex, ")?")

# Currency markers removed before parsing: the taka sign (U+09F3), Tk, BDT,
# taka, the Bangla word taka (\u099f\u09be\u0995\u09be), the endings "/-" and
# "/=", "only", and the Bangla word for only (\u09ae\u09be\u09a4\u09cd\u09b0).
.amount_currency_regex <- paste0(
  "\u09f3|(?<![a-z])(?:tk[.]?|bdt|taka|only)(?![a-z])|",
  "\u099f\u09be\u0995\u09be|\u09ae\u09be\u09a4\u09cd\u09b0|/[-=]"
)

# Power of ten for each unit ("" means no unit, exponent 0).
.unit_exponent <- function(unit) {
  out <- integer(length(unit))
  for (i in seq_len(nrow(.amount_units))) {
    hit <- unit != "" & grepl(paste0("^(?:", .amount_units$pattern[i], ")$"),
                              unit, perl = TRUE)
    out[hit] <- .amount_units$exponent[i]
  }
  out
}

# Exact value of a number written as text times 10^exponent.
.scale_number <- function(num, exponent) {
  as.numeric(paste0(num, "e", exponent))
}

.parse_one_amount <- function(s) {
  if (is.na(s) || s == "") {
    return(NA_real_)
  }
  if (!grepl(paste0("^(?:", .amount_token_regex, " ?)+$"), s, perl = TRUE)) {
    return(NA_real_)
  }
  tokens <- regmatches(s, gregexpr(.amount_token_regex, s, perl = TRUE))[[1]]
  parts <- regmatches(tokens, regexec(paste0("^", .amount_token_regex, "$"),
                                      tokens, perl = TRUE))
  num <- vapply(parts, function(p) p[2L], character(1))
  unit <- vapply(parts, function(p) p[3L], character(1))
  unit[is.na(unit)] <- ""
  n <- length(tokens)
  if (n > 1L) {
    # "1 crore 25 lakh" is fine; "100 200", "25 lakh 1 crore" are not.
    if (any(unit[-n] == "")) return(NA_real_)
    if (any(grepl("^[-+]", num[-1L]))) return(NA_real_)
    if (any(diff(.unit_exponent(unit)) >= 0)) return(NA_real_)
  }
  value <- abs(.scale_number(num, .unit_exponent(unit)))
  total <- if (n > 1L && any(value[-1L] >= 10^.unit_exponent(unit)[-n])) NA_real_ else sum(value)
  if (grepl("^-", num[1L])) -total else total
}


# Exact amounts (single values only; ranges and approximate values give NA).
.parse_amount <- function(x) {
  s <- tolower(.bn_compose(.bn2en(x)))
  # A hyphen or dash right after the currency is a separator, not a minus
  # sign: "BDT-500", "Tk.-500", "Tk - 500" are 500. A real minus sign
  # (U+2212) and a sign before the currency ("-Tk 500") stay negative.
  s <- gsub("(\u09f3|(?<![a-z])(?:tk[.]?|bdt|taka))\\s*[-\u2010-\u2014\uff0d]\\s*(?=[0-9.])",
            "\\1 ", s, perl = TRUE)
  s <- .ascii_signs(s)
  s <- gsub(.amount_currency_regex, " ", s, perl = TRUE)
  s <- .squish(.ungroup_digits(s))
  # Punctuation that ends a sentence carries no value: "5 lakh.", "500 taka<danda>"
  s <- .squish(sub("[\u0964.,;:!?]+$", "", s, perl = TRUE))
  # A sign written before the currency ("-Tk 500") is now separated from
  # the number by a space; join them again.
  s <- sub("^([-+]) (?=[0-9.])", "\\1", s, perl = TRUE)
  # Parse each distinct value once; survey columns repeat values a lot.
  u <- unique(s)
  val <- rep(NA_real_, length(u))
  # Fast vectorised path: a single number with an optional unit.
  single <- paste0("^", .amount_token_regex, "$")
  one <- !is.na(u) & grepl(single, u, perl = TRUE)
  if (any(one)) {
    num <- sub(single, "\\1", u[one], perl = TRUE)
    unit <- sub(single, "\\2", u[one], perl = TRUE)
    val[one] <- .scale_number(num, .unit_exponent(unit))
  }
  # Slow path only for possible combined amounts such as "1 crore 25 lakh":
  # at least two numbers and no comma left over from wrong digit grouping.
  multi <- which(!one & !is.na(u) & !grepl(",", u, fixed = TRUE) &
                   grepl("[0-9][^0-9.]+[-+.]?[0-9]", u, perl = TRUE))
  if (length(multi)) {
    val[multi] <- vapply(u[multi], .parse_one_amount, numeric(1), USE.NAMES = FALSE)
  }
  val[match(s, u)]
}


# A time period after an amount ("per month", "monthly", the Bangla word
# mase): it does not change the amount, so it is removed and noted.
.period_regex <- paste0(
  "(?i)\\s*(?:(?:per|a|/|each|every)\\s*(?:month|mon|mo|year|yr|annum|week|day)|",
  "monthly|yearly|annually|weekly|daily|\u09aa\u09cd\u09b0\u09a4\u09bf\\s*\u09ae\u09be\u09b8\u09c7|",
  "\u09ae\u09be\u09b8\u09bf\u0995|\u09ae\u09be\u09b8\u09c7)\\s*[.]?\\s*$")

# Remove a time period at the end; returns the text and what was removed.
.drop_period <- function(s) {
  has <- !is.na(s) & grepl(.period_regex, s, perl = TRUE)
  what <- rep(NA_character_, length(s))
  if (any(has)) {
    what[has] <- .squish(regmatches(s[has], regexpr(.period_regex, s[has], perl = TRUE)))
    s[has] <- sub(.period_regex, "", s[has], perl = TRUE)
  }
  list(s = s, what = what)
}

# Ranges, approximate amounts and open ranges ---------------------------------

# Text prepared for the marker words below: English digits, lower case, the
# ya with nukta always as two code points, o-kar and au-kar composed. Only
# the marker words are found in this form; the amount itself is read by
# .parse_amount(), which does its own normalisation.
.amount_norm <- function(x) {
  x <- tolower(.bn2en(x))
  x <- gsub("\u09df", "\u09af\u09bc", x, fixed = TRUE)
  .bn_compose(x)
}

# Word boundaries that work for English and Bangla letters.
.wb <- "(?<![a-z\u0980-\u09ff])"
.we <- "(?![a-z\u0980-\u09ff])"
.words_regex <- function(words) {
  paste0(.wb, "(?:", paste(words, collapse = "|"), ")", .we)
}

.unit_alt <- paste(.amount_units$pattern, collapse = "|")

# A genitive ending after a number, a unit or the currency carries no value:
# "20 hajarer beshi", "20000-er kom", "takar", and the Bangla "-er" and "-r"
# endings. It is removed so that the words after it can be found.
.genitive_regex <- paste0(
  "([0-9]|(?<![a-z])(?:", .unit_alt, "|taka|tk|bdt)|\u099f\u09be\u0995\u09be)\\s*-?\\s*(?:e?r|\u098f\u09b0|\u09c7\u09b0|\u09b0)",
  .we
)

# Words that join two amounts into a range when they stand between them:
# "15k upto 20k", "15 porjonto 20 hajar", "15~20k".
.join_regex <- paste0(
  "([0-9]|(?<![a-z])(?:", .unit_alt, "))\\s*(?:up ?to|till|until|porjonto|porjanto|",
  "projonto|porjnto|\u09aa\u09b0\u09cd\u09af\u09a8\u09cd\u09a4|~)\\s*(?=[-+]?[.]?[0-9])"
)

# A centre plus or minus a margin: "15k +/- 2k", "15000 plus minus 2000".
.plus_minus_regex <- paste0(
  "^(.*[0-9].*?)\\s*(?:\u00b1|\\+ ?/ ?-|\\+-|plus ?-?minus)\\s*([0-9].*)$"
)

# Approximate amounts: English, Banglish and Bangla words (see the help of
# bd_amount() for the list), "~", the almost-equal sign and "-ish".
.rough_words <- c(
  "approx(?:imately|imate)?[.]?", "aprox(?:imately)?[.]?", "appro?x[.]?", "apprx",
  "aprx", "appx", "apx", "about", "abt[.]?", "around", "arnd", "roughly", "nearly",
  "almost", "close to", "circa", "ca[.]", "est(?:imated|imate|[.])",
  "something like", "or so", "more or less", "give or take", "plus ?-?minus",
  "praay", "praai", "praye", "prayi", "pray", "prai", "prae",
  "anumanik", "onumanik", "anumani", "onumani", "anuman", "onuman",
  "aandaje?", "andaje?", "andaze?", "motamuti", "motamoti", "mota muti",
  "kachakachhi", "kachakachi", "kachakasi", "kasakasi",
  "kom ?-?besh?i", "besh?i ?-?kom", "motoi", "moton", "moto",
  "\u09aa\u09cd\u09b0\u09be\u09af\u09bc", "\u0986\u09a8\u09c1\u09ae\u09be\u09a8\u09bf\u0995", "\u0985\u09a8\u09c1\u09ae\u09be\u09a8", "\u0986\u09a8\u09cd\u09a6\u09be\u099c\u09c7?", "\u09ae\u09cb\u099f\u09be\u09ae\u09c1\u099f\u09bf", "\u0995\u09be\u099b\u09be\u0995\u09be\u099b\u09bf", "\u0995\u09ae ?-?\u09ac\u09c7\u09b6[\u09bf\u09c0]", "\u09ac\u09c7\u09b6[\u09bf\u09c0] ?-?\u0995\u09ae", "\u09ae\u09a4\u09cb", "\u09ae\u09a4\u09a8", "\u09ae\u09a4"
)
.rough_regex <- paste0(
  .words_regex(.rough_words), "|~|\u2248|\u00b1|\\+ ?/ ?-|\\+-|(?<=[0-9khr])-?ish", .we
)

# Open ranges. Negated words first ("not less than", "kom na"), because
# they contain the words of the other side.
.least_neg_words <- c("not less than", "no less than", "kom ?(?:na|noy|nay)",
                      "\u0995\u09ae ?(?:\u09a8\u09be|\u09a8\u09af\u09bc)")
.most_neg_words <- c("not more than", "no more than", "not over", "not above",
                     "besh?i ?(?:na|noy|nay)", "\u09ac\u09c7\u09b6[\u09bf\u09c0] ?(?:\u09a8\u09be|\u09a8\u09af\u09bc)")
.least_words <- c(
  "at ?least", "minimum", "min[.]?", "more than", "greater than", "higher than",
  "upwards of", "and above", "or above", "and more", "or more", "and over",
  "or over", "over", "above", "plus", "(?:theke|cheye|chaite|chete) ?besh?i",
  "beshee", "besh?i", "upore", "upor", "kom ?pokkhe", "kompokhe", "ontoto",
  "ontot", "antoto", "sorbonimno", "shorbonimno", "nunotomo", "nyunotomo",
  "(?:\u09a5\u09c7\u0995\u09c7|\u099a\u09c7\u09af\u09bc\u09c7|\u099a\u09be\u0987\u09a4\u09c7) ?\u09ac\u09c7\u09b6[\u09bf\u09c0]", "\u09ac\u09c7\u09b6[\u09bf\u09c0]", "\u0989\u09aa\u09b0\u09c7", "\u0989\u09aa\u09b0", "\u0995\u09ae\u09aa\u0995\u09cd\u09b7\u09c7", "\u0985\u09a8\u09cd\u09a4\u09a4", "\u09b8\u09b0\u09cd\u09ac\u09a8\u09bf\u09ae\u09cd\u09a8", "\u09a8\u09cd\u09af\u09c2\u09a8\u09a4\u09ae"
)
.most_words <- c(
  "at ?most", "maximum", "max[.]?", "less than", "lower than", "or less",
  "and less", "and below", "or below", "and under", "or under", "under", "below",
  "(?:theke|cheye|chaite|chete) ?kom", "kom", "niche", "nich", "onurdho",
  "anurdho", "sorboccho", "shorboccho", "sorbochcho", "sorbocho",
  "(?:\u09a5\u09c7\u0995\u09c7|\u099a\u09c7\u09af\u09bc\u09c7|\u099a\u09be\u0987\u09a4\u09c7) ?\u0995\u09ae", "\u0995\u09ae", "\u09a8\u09bf\u099a\u09c7", "\u09a8\u09c0\u099a\u09c7", "\u09b8\u09b0\u09cd\u09ac\u09cb\u099a\u09cd\u099a", "\u0985\u09a8\u09c2\u09b0\u09cd\u09a7\u09cd\u09ac", "\u0985\u09a8\u09c1\u09b0\u09cd\u09a7\u09cd\u09ac"
)
# Words that close a range ("15 theke 20 hajar porjonto"); with a single
# amount they mean "at most" ("upto 20k").
.close_words <- c("up ?to", "till", "until", "within", "porjonto", "porjanto",
                  "projonto", "porjnto", "moddhei", "moddhe", "modhe", "\u09aa\u09b0\u09cd\u09af\u09a8\u09cd\u09a4", "\u09ae\u09a7\u09cd\u09af\u09c7\u0987", "\u09ae\u09a7\u09cd\u09af\u09c7")

.least_neg_regex <- .words_regex(.least_neg_words)
.most_neg_regex <- .words_regex(.most_neg_words)
.least_regex <- paste0(.words_regex(.least_words), "|>=|\u2265|>|\\+\\s*$")
.most_regex <- paste0(.words_regex(.most_words), "|<=|\u2264|<")
.close_regex <- .words_regex(.close_words)

# A range: two parts with a number each, joined by a dash, "to", "or" or the
# Banglish and Bangla words theke, hote and ba.
.range_regex <- paste0(
  "^(.*[0-9].*?)\\s*(?:\\p{Pd}|\u2212|", .wb, "(?:to|theke|thake|hote|hoite|or|ba|",
  "\u09a5\u09c7\u0995\u09c7|\u09b9\u09a4\u09c7|\u09ac\u09be)", .we, ")\\s*(.*[0-9].*)$"
)

# Find the marker words in `s`, remove them and say which were found.
.take_marks <- function(s, regex) {
  hit <- !is.na(s) & grepl(regex, s, perl = TRUE)
  s[hit] <- gsub(regex, " ", s[hit], perl = TRUE)
  list(s = s, hit = hit)
}

# The two ends of "A +/- B"; the unit of A is used for B when B has none.
.plus_minus <- function(s) {
  low <- high <- rep(NA_real_, length(s))
  i <- which(!is.na(s) & grepl(.plus_minus_regex, s, perl = TRUE))
  for (k in i) {
    a_t <- sub(.plus_minus_regex, "\\1", s[k], perl = TRUE)
    b_t <- sub(.plus_minus_regex, "\\2", s[k], perl = TRUE)
    a <- .parse_amount(a_t)
    if (.unit_of(b_t) == "" && .unit_of(a_t) != "") b_t <- paste(b_t, .unit_of(a_t))
    b <- .parse_amount(b_t)
    if (!is.na(a) && !is.na(b) && b > 0) {
      low[k] <- a - b
      high[k] <- a + b
    }
  }
  list(low = low, high = high)
}

# The unit written in a piece of text ("" if none).
.unit_of <- function(t) {
  t <- tolower(.bn_compose(t))
  m <- regmatches(t, regexpr(.amount_unit_regex, t, perl = TRUE))
  if (length(m)) m else ""
}

# Why an amount could not be read.
.amount_reason <- function(x) {
  s <- tolower(.bn2en(x))
  out <- rep("not an amount", length(s))
  out[!grepl("[0-9]", s)] <- "no number"
  out[grepl("[0-9],[0-9]", s) &
        is.na(bd_number(gsub("[^0-9,]", "", s), warn = FALSE))] <- "commas in unusual places"
  out[grepl(paste0("[0-9] ?(?:", .amount_unit_regex, ") ?[0-9]"), s, perl = TRUE)] <-
    "parts that do not add up (for example 12 hajar 1335)"
  out
}

.add_note <- function(note, i, text) {
  note[i] <- ifelse(is.na(note[i]), text, paste0(note[i], "; ", text))
  note
}

# One row per value: amount, low, high, type, approximate and note.
.amount_details <- function(input) {
  n <- length(input)
  note <- rep(NA_character_, n)
  per <- .drop_period(input)
  s <- .amount_norm(per$s)
  s <- gsub("[()\\[\\]]", " ", s, perl = TRUE)
  s <- gsub(.genitive_regex, "\\1", s, perl = TRUE)
  s <- sub("^\\s*between\\s+(.*[0-9].*?)\\s+and\\s+(.*[0-9].*)$", "\\1 to \\2", s, perl = TRUE)
  s <- gsub(.join_regex, "\\1 to ", s, perl = TRUE)
  pm <- .plus_minus(s)
  s[!is.na(pm$low)] <- NA_character_
  r <- .take_marks(s, .rough_regex); s <- r$s; rough <- r$hit
  m <- .take_marks(s, .least_neg_regex); s <- m$s; least <- m$hit
  m <- .take_marks(s, .most_neg_regex); s <- m$s; most <- m$hit
  m <- .take_marks(s, .least_regex); s <- m$s; least <- least | m$hit
  m <- .take_marks(s, .most_regex); s <- m$s; most <- most | m$hit
  m <- .take_marks(s, .close_regex); s <- m$s; close <- m$hit
  s <- .squish(s)
  s[close] <- sub("\\s+and\\s+", " to ", s[close], perl = TRUE)

  single <- .parse_amount(s)
  low <- high <- single
  is_range <- rep(FALSE, n)
  try <- which(is.na(single) & !is.na(s) & grepl(.range_regex, s, perl = TRUE))
  for (i in try) {
    lo_t <- sub(.range_regex, "\\1", s[i], perl = TRUE)
    hi_t <- sub(.range_regex, "\\2", s[i], perl = TRUE)
    lo <- .parse_amount(lo_t)
    hi <- .parse_amount(hi_t)
    # "15-20k": a unit only at the upper end is meant for both ends.
    uh <- .unit_of(hi_t)
    if (!is.na(lo) && !is.na(hi) && .unit_of(lo_t) == "" && uh != "") {
      lo2 <- .parse_amount(paste(lo_t, uh))
      if (!is.na(lo2) && lo2 < hi) {
        lo <- lo2
        note[i] <- "unit of the upper end used for both ends"
      }
    }
    if (!is.na(lo) && !is.na(hi) && lo < hi) {
      low[i] <- lo
      high[i] <- hi
      is_range[i] <- TRUE
    } else if (!is.na(lo) && !is.na(hi)) {
      note[i] <- "range with the lower end not below the upper end"
    }
  }
  pmi <- !is.na(pm$low)
  low[pmi] <- pm$low[pmi]
  high[pmi] <- pm$high[pmi]
  is_range[pmi] <- TRUE

  read <- !is.na(low)
  type <- rep(NA_character_, n)
  amount <- rep(NA_real_, n)
  # Both kinds of open-range words, or open-range words on a range: refused.
  clash <- read & ((least & most) | (is_range & (least | most)))
  open_least <- read & !clash & least & !most
  open_most <- read & !clash & !least & (most | (close & !is_range))
  rng <- read & !clash & is_range & !open_least & !open_most
  one <- read & !clash & !is_range & !open_least & !open_most

  type[one] <- ifelse(rough[one], "approximate", "exact")
  amount[one] <- low[one]
  type[rng] <- "range"
  amount[rng] <- (low[rng] + high[rng]) / 2
  type[open_least] <- "at least"
  high[open_least] <- NA_real_
  type[open_most] <- "at most"
  low[open_most] <- NA_real_
  low[clash] <- high[clash] <- NA_real_

  note <- .add_note(note, rough & read & !clash, "approximate")
  note[rng & !pmi] <- ifelse(is.na(note[rng & !pmi]), "a range; amount is the midpoint",
                             paste0("a range; amount is the midpoint; ", note[rng & !pmi]))
  note[pmi] <- "a range written as centre +/- margin; amount is the centre"
  note <- .add_note(note, open_least, "open range (at least); no single amount")
  note <- .add_note(note, open_most, "open range (at most); no single amount")
  note[clash] <- "words for 'at least' or 'at most' that do not fit the amount"
  bad <- !read & .nonblank(input) & is.na(note)
  note[bad] <- .amount_reason(per$s[bad])
  pn <- !is.na(per$what) & read & !clash
  note <- .add_note(note, pn, paste0("\"", per$what, "\" ignored")[pn])
  data.frame(input = input, amount = amount, low = low, high = high, type = type,
             approximate = ifelse(.nonblank(input), rough & read & !clash, NA), note = note,
             stringsAsFactors = FALSE)
}

#' Read money amounts written in Bangladeshi styles
#'
#' Reads amounts such as "Tk 1,25,000", "BDT 3.2 crore", "1.5 lakh",
#' "500/-", "25k" or the same written in Bangla, and returns them in taka.
#' Ranges ("15-20k") give their midpoint and approximate amounts ("about 5
#' lakh", "15 hajar er moto") give the amount written; `details = TRUE`
#' says for every value how it was written, so these can be tracked.
#'
#' The reader:
#' - reads Bangla digits and ignores letter case;
#' - removes the taka sign, "Tk", "Tk.", "BDT", "taka" (also in Bangla),
#'   the endings "/-" and "/=", the word "only" (also in Bangla) and a full
#'   stop or comma at the end;
#' - removes the commas of correctly grouped digits, in South Asian
#'   (1,25,000) or international (125,000) grouping; wrongly grouped digits
#'   ("1,2,5", "Tk 25,00") are not read, because they could mean two
#'   different amounts;
#' - multiplies by the units thousand ("k", "hajar"), lakh ("lac", "lk"),
#'   million ("mn"), crore ("cr", "koti") and billion ("bn"), in English,
#'   Banglish or Bangla;
#' - adds up combined amounts such as "1 crore 25 lakh" or "12 hajar 335"
#'   when the units decrease from left to right and each part is smaller
#'   than the unit before it ("12 hajar 1335" is rejected as a likely typing
#'   error);
#' - reads ranges, approximate amounts and open ranges (see the sections
#'   below) in English, in Banglish (Bangla written in English letters) and
#'   in Bangla.
#'
#' Amounts with units are computed exactly: "1.1 lakh" is exactly 110000.
#'
#' **The midpoint is an imputation.** For "15-20k" the amount is 17500,
#' which is the best single number but not what the respondent said. Keep
#' `type` (from `details = TRUE`) with the data, report how many values were
#' ranges, and where the width of the ranges matters (for example many wide
#' income brackets) analyse `low` and `high` with an interval method instead.
#'
#' @param x A character vector of amounts.
#' @param details If `FALSE` (the default), return the amounts. If `TRUE`,
#'   return a table with one row per value (see Value).
#' @param warn If `TRUE` (the default), warn how many non-missing values
#'   could not be read, and say in a message how many were ranges, approximate
#'   amounts or open ranges.
#' @return With `details = FALSE`, a numeric vector of the same length as
#'   `x`: the amount, the midpoint of a range, the amount written for an
#'   approximate value, and `NA` for open ranges and unreadable values. With
#'   `details = TRUE`, a tibble (a data frame if tibble is not installed) with
#'   columns:
#'   \describe{
#'     \item{input}{the value as given.}
#'     \item{amount}{the same numbers as with `details = FALSE`.}
#'     \item{low, high}{the lower and upper end: equal for a single amount,
#'       the two ends of a range, and one of them `NA` for an open range.}
#'     \item{type}{how the value was written: `"exact"`, `"approximate"`,
#'       `"range"`, `"at least"` or `"at most"`; `NA` if it could not be
#'       read.}
#'     \item{approximate}{`TRUE` if written as approximate (also for an
#'       approximate range such as "about 15-20k").}
#'     \item{note}{what was done ("a range; amount is the midpoint",
#'       "approximate", words that were ignored) or why the value could not be
#'       read.}
#'   }
#' @seealso [bd_taka()] to write amounts, [bd_number()] for plain numbers.
#' @section Units:
#' A number may be followed by one unit; upper and lower case do not matter.
#' - thousand, thousands, k, hajar, hazar, hajaar (and Bangla hajar): 1,000
#' - lakh, lakhs, laakh, lac, lacs, lokkho, lk (and Bangla lakh, lokkho):
#'   100,000
#' - million, millions, mn: 1,000,000
#' - crore, crores, cr, koti (and Bangla koti): 10,000,000
#' - billion, billions, bn: 1,000,000,000
#'
#' Combined amounts are added when the units get smaller from left to right
#' and each part is smaller than the unit before it: "1 crore 25 lakh" is
#' 12,500,000 and "12 hajar 335" is 12,335. "25 lakh 1 crore" and
#' "12 hajar 1335" are refused.
#'
#' @section What is removed before reading:
#' - currency: the taka sign, "Tk", "Tk.", "BDT", "taka" and the Bangla word
#'   for taka, before or after the number;
#' - the endings "/-" and "/=" and the word "only" (also in Bangla);
#' - a time period at the end: "per month", "a month", "/month", "monthly",
#'   "per year", "yearly", "annually", "weekly", "daily" and the Bangla words
#'   for monthly. The amount is not converted (20000 per month stays 20000);
#'   with `details = TRUE` the note says which words were ignored;
#' - the genitive ending after a number, unit or currency: "20 hajarer",
#'   "20000-er", "takar" and the Bangla endings "-er" and "-r";
#' - brackets, a full stop or comma at the end, and extra spaces.
#'
#' @section Negative amounts and dashes:
#' A minus sign before the number or before the currency gives a negative
#' amount ("-500", "-Tk 500"). A hyphen directly after the currency is read as
#' a separator, not as a sign: "BDT-500" and "Tk.-500" are 500.
#'
#' @section Ranges (type "range"):
#' Two amounts joined by:
#' - a dash or the minus sign: "15000-20000", "1.5-2 lakh";
#' - "to", "or", "up to", "till", "until", "~": "15k to 20k", "15k~20k";
#' - Banglish: theke, hote, hoite, ba, porjonto ("15 theke 20 hajar",
#'   "15 theke 20 hajar porjonto");
#' - Bangla: theke, hote, ba, porjonto (in Bangla script);
#' - "between 15k and 20k", and "15 and 20 hajar er moddhe" (moddhe means
#'   between, also in Bangla script).
#'
#' A centre with a margin, "15k +/- 2k", "15000 plus minus 2000" or with the
#' plus-minus sign, is the range from 13,000 to 17,000; a margin without a
#' unit takes the unit of the centre.
#'
#' If only the upper end has a unit, the unit is used for both ends ("15-20k"
#' is 15,000 to 20,000) when that makes the lower end smaller than the upper
#' end. A range whose lower end is not below its upper end is refused. The
#' amount is the midpoint, `(low + high) / 2`.
#'
#' @section Approximate amounts (type "approximate"):
#' Marked before or after the number by:
#' - English: about, abt, approx, approx., approximately, aprox, appx, apx,
#'   around, arnd, roughly, nearly, almost, close to, circa, ca., est.,
#'   estimated, something like, or so, more or less, give or take, "-ish"
#'   ("15k-ish"), "~", the almost-equal sign, and "+/-" or the plus-minus sign
#'   without a margin;
#' - Banglish: prai, pray, praay, praye, anumanik, onumanik, anuman, andaj,
#'   andaje, motamuti, kachakachi, kom beshi, kombeshi, beshi kom, moto,
#'   moton, "er moto" ("15 hajar er moto");
#' - Bangla: praay, anumanik, onuman, andaj, motamuti, kachakachi, kom beshi,
#'   moto, moton (in Bangla script).
#' Spelling variants with "sh" or "s" ("besi") and with or without a hyphen
#' ("kom-beshi") are read too. The amount is the number written; the
#' `approximate` column is `TRUE`. An approximate range ("about 15-20k")
#' has type "range" and `approximate = TRUE`.
#'
#' @section Open ranges (types "at least" and "at most"):
#' These have no single amount, so `amount` is `NA`; `low` (at least) or
#' `high` (at most) holds the bound.
#' - at least: at least, minimum, min, more than, greater than, over, above,
#'   and above, or more, plus, a "+" at the end ("25k+"), ">", ">=", not less
#'   than; Banglish beshi, er beshi, theke beshi, cheye beshi, upore,
#'   kompokkhe, ontoto, sorbonimno, kom na; the same in Bangla script;
#' - at most: at most, maximum, max, less than, under, below, or less, up to,
#'   upto, within, "<", "<=", not more than; Banglish kom, er kom, theke kom,
#'   niche, porjonto, moddhe, sorboccho, onurdho, beshi na; the same in Bangla
#'   script.
#' A value with words of both kinds, or a range with such words ("at least
#' 15-20k"), is refused.
#'
#' @section What is refused (NA), and why:
#' - digits grouped wrongly ("Tk 25,00", "1,2,5"): the value could be read in
#'   two ways, and guessing would silently create a wrong amount;
#' - text without a number ("varies", "unknown");
#' - other currencies ("Rs 500", "$100");
#' - open ranges ("25k+", "below 10000"): `details = TRUE` keeps the bound;
#' - several unrelated numbers in one cell.
#' Missing-value markers such as "N/A" are not amounts either; use
#' [bd_missing()] first if you want them counted as missing (as [bd_check()]
#' and [bd_clean()] do).
#' @examples
#' x <- c("Tk 1,25,000", "BDT 3.2 crore", "1.5 lakh", "1 crore 25 lakh",
#'        "500/-", "25k", "15-20k", "about 5 lakh", "Tk 25,00")
#' bd_amount(x)
#' bd_amount(x, details = TRUE)
#'
#' # Banglish ranges, approximate amounts and open ranges
#' y <- c("15 theke 20 hajar", "15 hajar er moto", "prai 2 lakh",
#'        "20k kom beshi", "between 10k and 12k", "15k +/- 2k",
#'        "25k+", "20 hajarer beshi", "upto 50000", "10 hajar er kom")
#' d <- bd_amount(y, details = TRUE, warn = FALSE)
#' d[, c("input", "amount", "low", "high", "type", "approximate")]
#'
#' # How the values were written, for the methods section of a report
#' table(d$type, useNA = "ifany")
#'
#' # "5 lakh taka" written in Bangla
#' bn <- intToUtf8(c(0x09EB, 0x20, 0x09B2, 0x09BE, 0x0996, 0x20, 0x099F, 0x09BE, 0x0995, 0x09BE))
#' bn
#' bd_amount(bn)
#'
#' # Time periods are ignored and noted; a dash after the currency is no minus
#' bd_amount(c("20000 per month", "Tk 25,000/month", "BDT-500", "-Tk 500"),
#'           details = TRUE)
#'
#' # Missing markers first, then amounts
#' bd_amount(bd_missing(c("N/A", "-", "12 hajar")))
#' @export
bd_amount <- function(x, details = FALSE, warn = TRUE) {
  .check_flag(details, "details")
  .check_flag(warn, "warn")
  input <- .as_utf8_chr(x)
  # Read each distinct value once; survey columns repeat values a lot.
  u <- unique(input)
  d <- .amount_details(u)[match(input, u), , drop = FALSE]
  d$input <- input
  .warn_invalid(sum(is.na(d$amount) & is.na(d$type) & .nonblank(input)), "read as amounts", warn)
  if (isTRUE(warn)) {
    k <- c(range = sum(d$type %in% "range"),
           approximate = sum(d$type %in% "approximate"),
           open = sum(d$type %in% c("at least", "at most")))
    if (any(k > 0)) {
      parts <- c(if (k[["range"]]) sprintf("%d range%s (midpoint returned)", k[["range"]],
                                           if (k[["range"]] > 1) "s" else ""),
                 if (k[["approximate"]]) sprintf("%d approximate amount%s", k[["approximate"]],
                                                 if (k[["approximate"]] > 1) "s" else ""),
                 if (k[["open"]]) sprintf("%d open range%s (NA)", k[["open"]],
                                          if (k[["open"]] > 1) "s" else ""))
      message(paste(parts, collapse = ", "),
              ". Use details = TRUE to see which values these are.")
    }
  }
  if (!details) return(d$amount)
  .as_tbl(d)
}

#' Write amounts with lakh and crore grouping
#'
#' Formats numbers the way amounts are written in Bangladesh: the last three
#' digits form one group and the digits before them are grouped in pairs, so
#' 12500000 becomes "1,25,00,000".
#'
#' @param x A numeric vector.
#' @param digits Number of decimal places. Default 0.
#' @param prefix,suffix Text put before and after each number, for example
#'   `prefix = "Tk "` or `suffix = "/-"`.
#' @param bangla If `TRUE`, write the digits in Bangla. Default `FALSE`.
#' @return A character vector of the same length as `x`, with `NA` where `x`
#'   is missing or not finite.
#' @seealso [bd_amount()] for the reverse.
#' @section How the number is written:
#' - The last three digits form one group; the digits before them are grouped
#'   in pairs: 1,000; 10,000; 1,00,000 (one lakh); 10,00,000; 1,00,00,000
#'   (one crore).
#' - The value is rounded to `digits` decimal places with [formatC()]; with
#'   `digits = 0` no decimal point is written.
#' - Negative numbers get a minus sign before the prefix: "-Tk 500". A value
#'   that rounds to zero is written without a sign.
#' - `NA`, `NaN` and infinite values give `NA`.
#' - `bangla = TRUE` changes only the digits; commas and the decimal point
#'   stay as they are.
#'
#' `bd_taka()` is for tables and reports. It returns text, so do the
#' arithmetic first and format last. [bd_amount()] reads the result back.
#' @examples
#' bd_taka(c(500, 125000, 12500000, -9876543.21), digits = 2)
#' bd_taka(1250000, prefix = "Tk ", suffix = "/-")
#' bd_taka(125000, bangla = TRUE)
#'
#' # Round trip: write, then read back
#' x <- c(125000, 12500000)
#' bd_amount(bd_taka(x, prefix = "Tk ", suffix = "/-"))
#' @export
bd_taka <- function(x, digits = 0, prefix = "", suffix = "", bangla = FALSE) {
  if (!is.numeric(x)) {
    stop("`x` must be numeric.", call. = FALSE)
  }
  if (!is.numeric(digits) || length(digits) != 1L || is.na(digits) ||
      digits < 0 || digits != round(digits)) {
    stop("`digits` must be a single non-negative whole number.", call. = FALSE)
  }
  if (!is.character(prefix) || length(prefix) != 1L ||
      !is.character(suffix) || length(suffix) != 1L) {
    stop("`prefix` and `suffix` must be single strings.", call. = FALSE)
  }
  .check_flag(bangla, "bangla")
  ok <- is.finite(x)
  out <- rep(NA_character_, length(x))
  if (any(ok)) {
    v <- x[ok]
    txt <- formatC(abs(v), format = "f", digits = digits, big.mark = "")
    int <- sub("[.].*$", "", txt)
    frac <- ifelse(grepl("[.]", txt), sub("^[^.]*", "", txt), "")
    long <- nchar(int) > 3L
    head <- substr(int[long], 1L, nchar(int[long]) - 3L)
    tail <- substr(int[long], nchar(int[long]) - 2L, nchar(int[long]))
    head <- gsub("([0-9])(?=([0-9]{2})+$)", "\\1,", head, perl = TRUE)
    int[long] <- paste0(head, ",", tail)
    neg <- v < 0 & grepl("[1-9]", txt)
    out[ok] <- paste0(ifelse(neg, "-", ""), prefix, int, frac, suffix)
  }
  if (bangla) {
    out <- chartr(.en_digits, .bn_digits, out)
  }
  out
}
