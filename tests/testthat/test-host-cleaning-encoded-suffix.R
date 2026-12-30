# Under "rfc3986" a host keeps its percent-encoding (section 3.2.2), and the
# suffix list is asked about the decoded name. `www_handling =
# "if_no_subdomain"` and `subdomain_levels_to_keep` ask it that way too, as the
# `domain` column does (#109).

.pct <- function(x) {
  # Every octet beyond ASCII as a triplet.
  vapply(x, function(one) {
    octet <- charToRaw(one)
    out <- rawToChar(octet, multiple = TRUE)
    high <- octet > as.raw(0x7f)
    out[high] <- sprintf("%%%02X", as.integer(octet[high]))
    paste(out, collapse = "")
  }, "", USE.NAMES = FALSE)
}

.clean_rfc <- function(host, ...) {
  out <- get_clean_url(
    paste0("http://", host, "/"), url_standard = "rfc3986", ...
  )
  sub("/$", "", sub("^http://", "", out))
}

# U+0440 U+0444 is a top-level domain; U+0430 U+043A under U+0441 U+0440 U+0431
# is a suffix of two labels.
.rf <- "\u0440\u0444"
.ak_srb <- "\u0430\u043a.\u0441\u0440\u0431"

test_that("if_no_subdomain adds www. to an encoded registrable domain", {
  bare <- .pct(c(paste0("h.", .rf), paste0("a.", .ak_srb), "b\u00fccher.co.uk"))
  expect_identical(
    .clean_rfc(bare, www_handling = "if_no_subdomain"), paste0("www.", bare)
  )
  # Not to a suffix, nor to a host with a subdomain.
  other <- .pct(c(.ak_srb, .rf, paste0("s.a.", .ak_srb), "s.b\u00fccher.co.uk"))
  expect_identical(.clean_rfc(other, www_handling = "if_no_subdomain"), other)
  expect_identical(
    .clean_rfc(paste0("www2.", bare), www_handling = "if_no_subdomain"),
    paste0("www.", bare)
  )
})

test_that("an encoded host is trimmed to its registrable domain, not past it", {
  registered <- paste0("a.", .ak_srb)
  host <- .pct(paste0(c("", "x.", "\u00fc.x.", "www.", "www.\u00fc.x."),
                      registered))
  domain <- .pct(registered)
  want <- list(
    paste0(c("", "", "", "www.", "www."), domain),
    paste0(c("", "x.", "x.", "www.", "www.x."), domain),
    host
  )
  for (level in 0:2) {
    expect_identical(
      .clean_rfc(host, subdomain_levels_to_keep = level), want[[level + 1L]],
      info = level
    )
    # The same hosts, named by their A-labels.
    ascii <- .clean_rfc(host, host_encoding = "idna",
                        subdomain_levels_to_keep = level)
    expect_identical(
      ascii, get_host(paste0("http://", utils::URLdecode(want[[level + 1L]])),
                      host_encoding = "idna")
    )
  }
})

test_that("a label that holds an encoded full stop goes as a whole or stays", {
  # U+3002 ends a label (UTS #46 section 4), so `x%E3%80%82y` is two of them.
  stop <- "%E3%80%82"
  host <- c(
    paste0("a", stop, "b.c.example.com"),
    paste0("a.b", stop, "example.com"),
    paste0("a", stop, "example.com"),
    paste0("a.b", stop, "example", stop, "com."),
    paste0("a", stop, "b", stop, "example.co.uk")
  )
  trimmed <- function(level) .clean_rfc(host, subdomain_levels_to_keep = level)
  expect_identical(trimmed(0), c(
    "example.com", paste0("b", stop, "example.com"), host[3L],
    paste0("b", stop, "example", stop, "com."), host[5L]
  ))
  expect_identical(trimmed(1), c(
    "c.example.com", paste0("b", stop, "example.com"), host[3L],
    paste0("b", stop, "example", stop, "com."), host[5L]
  ))
  expect_identical(trimmed(2), host)
  expect_identical(trimmed(3), host)
  # Whatever is trimmed, the registrable domain is the same one.
  for (level in 0:3) {
    expect_identical(
      get_domain(paste0("http://", trimmed(level)), url_standard = "rfc3986"),
      get_domain(paste0("http://", host), url_standard = "rfc3986")
    )
  }
})

test_that("a trimmed host keeps its triplets in capitals", {
  # Trimming lowercases the letters of the registrable domain, not the hex
  # digits (RFC 3986 section 6.2.2.1).
  expect_identical(
    get_clean_url("http://S.X.B%C3%BCcher.CO.UK/", profile = "rfc-syntax",
                  subdomain_levels_to_keep = 1),
    "http://X.b%C3%BCcher.co.uk/"
  )
})

test_that("a host whose triplets are no name is left alone", {
  host <- c("a.b%2Fc.example.com", "a.b%FF.example.com", "a.b%25.example.com")
  expect_identical(.clean_rfc(host, subdomain_levels_to_keep = 0), host)
  expect_identical(.clean_rfc(host, www_handling = "if_no_subdomain"), host)
})
