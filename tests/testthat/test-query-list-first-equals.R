# The list form of get_query() cuts each pair at its first "=": the name is
# what stands before it, the value everything after it (WHATWG URL section 5.1,
# #114). The default call dropped one "=" at the end of a value; a call with a
# query option did not. The decoded values are those of Node 26.15.1's
# `searchParams`; with `decode = FALSE` the same cut leaves the triplets.

queries <- list(
  "sig=YWI=&id=1" = list(sig = "YWI=", id = "1"),
  "k=YQ==" = list(k = "YQ=="),
  "k==" = list(k = "="),
  "k=" = list(k = ""),
  "k" = list(k = ""),
  "=x" = stats::setNames(list("x"), ""),
  "=" = stats::setNames(list(""), ""),
  "==" = stats::setNames(list("="), ""),
  "a=b=c" = list(a = "b=c"),
  "a==b" = list(a = "=b"),
  "&&a=1&&b==&" = list(a = "1", b = "="),
  "a=1=&b=2&a==&a=3" = list(a = c("1=", "=", "3"), b = "2")
)
encoded <- list(
  "%3D==" = list(text = list("=" = "="), raw = list("%3D" = "=")),
  "a=%3D=" = list(text = list(a = "=="), raw = list(a = "%3D=")),
  "a=b%3D" = list(text = list(a = "b="), raw = list(a = "b%3D"))
)

# get_query() in list form, without an option and with one that keeps every
# parameter but takes the other route.
list_forms <- function(url, ...) {
  list(
    default = get_query(url, format = "list", ...),
    option = get_query(
      url, format = "list", query_handling = "filter", params_keep = "*", ...
    )
  )
}

test_that("the list form keeps every `=` after the first", {
  for (standard in c("whatwg", "rfc3986")) {
    for (decode in c(TRUE, FALSE)) {
      part <- if (decode) "text" else "raw"
      want <- c(unname(queries), unname(lapply(encoded, `[[`, part)))
      url <- paste0("https://h.test/?", c(names(queries), names(encoded)))
      got <- list_forms(url, decode = decode, url_standard = standard)
      expect_identical(got$default, want, info = paste(standard, part))
      expect_identical(got$option, want, info = paste(standard, part))
    }
  }
})

test_that("the list form is the same with an option that keeps everything", {
  token <- c(
    "", "k", "=", "==", "a=b", "YQ==", "%3D", "%3d=", "+", "a+b=", "%",
    "%4", "%41=", "%E9=", "%C3%A9", "%00=", "utm_source", "%2%65="
  )
  pair <- expand.grid(name = token, value = token, stringsAsFactors = FALSE)
  pair <- paste0(pair$name, "=", pair$value)
  # Each pair on its own, and between two others, one with the same name.
  query <- c(token, pair, paste0("k=1&", pair, "&&k=2="))
  url <- paste0(c("https://h.test/?", "foo:p?"), rep(query, each = 2L))
  for (standard in c("whatwg", "rfc3986")) {
    for (decode in c(TRUE, FALSE)) {
      got <- list_forms(url, decode = decode, url_standard = standard)
      same <- mapply(identical, got$default, got$option)
      # The URLs alone: a diff of two long lists takes minutes to print.
      expect_identical(url[!same], character(), info = paste(standard, decode))
    }
  }
})
