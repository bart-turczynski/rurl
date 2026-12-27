# How this package looks up text. `match()`, `%in%`, `setdiff()` and
# `intersect()` anywhere in R/ are the functions below, not those of base R.
# They give what base R documents, and keep a missing value apart from the text
# "NA" on every version of R that the package supports.
#
# Functions of base R that look up text themselves don't come here: factor(),
# and with it split(), tapply(), table() and ave(), and merge(). Give them the
# numbers that `match()` returns, not text.

# Look up values as `base::match()` does. Missing text is looked up apart from
# the rest: it matches missing text only.
match <- function(x, table, nomatch = NA_integer_, incomparables = NULL) {
  if (is.factor(x)) x <- as.character(x)
  if (is.factor(table)) table <- as.character(table)
  by_text <- .is_text(x) && .is_text(table) && (anyNA(x) || anyNA(table))
  if (!by_text || !is.null(incomparables)) {
    return(base::match(x, table, nomatch, incomparables))
  }
  given <- !is.na(x)
  listed <- which(!is.na(table))
  at <- rep.int(NA_integer_, length(x))
  at[given] <- listed[base::match(x[given], table[listed])]
  at[!given] <- which(is.na(table))[1L]
  at[is.na(at)] <- as.integer(nomatch)[1L]
  at
}

# Whether a vector is text, or holds no value at all.
.is_text <- function(x) {
  is.character(x) || (is.logical(x) && all(is.na(x)))
}

`%in%` <- function(x, table) {
  match(x, table, nomatch = 0L) > 0L
}

setdiff <- function(x, y) {
  if (!is.character(x)) {
    return(base::setdiff(x, y))
  }
  x <- unique(as.vector(x))
  x[!x %in% y]
}

intersect <- function(x, y) {
  if (!is.character(x) || !is.character(y)) {
    return(base::intersect(x, y))
  }
  x <- unique(as.vector(x))
  x[x %in% y]
}

# The places of `x` that hold each distinct text, in the order in which the
# texts first come. The list has no names.
.places_of_each <- function(x) {
  distinct <- unique(x)
  unname(split(
    seq_along(x), factor(match(x, distinct), levels = seq_along(distinct))
  ))
}
