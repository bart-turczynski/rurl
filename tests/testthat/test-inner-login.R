# A clean URL and `format_url()` hide the login of an address that stands inside
# another one, or at the start of an opaque path (RUL-001; ADR 0017 row 12). The
# parse and every other output keep it (WHATWG URL section 4.4, opaque path
# state; RFC 3986 section 3.3).

front <- c(
  "user:pw@host.example/x", "admin:hunter2@router.example", "u:@h.example",
  "user:p@w@host.example/x"
)
inner <- c(
  "jdbc:postgresql://user:pw@db.example:5432/x",
  "view-source:https://user:pw@host.example/",
  "jdbc:x://user:p@w@db.example/a",
  "jdbc:x:https%3A%2F%2Fuser%3Apw%40db.example%2Fa"
)

both_standards <- function(code) {
  for (standard in c("whatwg", "rfc3986")) {
    code(standard)
  }
}

test_that("a clean URL drops the login inside an opaque path", {
  both_standards(function(standard) {
    clean <- function(...) {
      get_clean_url(inner, url_standard = standard,
                    scheme_acceptance = "general", ...)
    }
    expect_identical(clean(), c(
      "jdbc:postgresql://db.example:5432/x",
      "view-source:https://host.example/", "jdbc:x://db.example/a",
      "jdbc:x:https%3A%2F%2Fdb.example%2Fa"
    ), info = standard)
    expect_identical(
      clean(credential_handling = "reject"), rep(NA_character_, 4L),
      info = standard
    )
    # A clean URL has nothing left to clean.
    expect_identical(
      get_clean_url(clean(), url_standard = standard,
                    scheme_acceptance = "general"),
      clean(), info = standard
    )
  })
})

test_that("an opaque path that starts with a login has no clean URL", {
  both_standards(function(standard) {
    expect_identical(
      get_clean_url(front, url_standard = standard,
                    scheme_acceptance = "general"),
      rep(NA_character_, length(front)), info = standard
    )
  })
  # RFC 3986 reads `http:` without "//" as a rootless path, WHATWG as a host.
  expect_identical(
    get_clean_url("http:user:pw@h.example/", url_standard = "rfc3986",
                  scheme_acceptance = "general"),
    NA_character_
  )
  expect_identical(
    get_clean_url("http:user:pw@h.example/"), "http://h.example/"
  )
})

test_that("format_url() shows a token in the place of such a login", {
  expect_identical(format_url(front), c(
    "user:<redacted>@host.example/x", "admin:<redacted>@router.example",
    "u:<redacted>@h.example", "user:<redacted>@host.example/x"
  ))
  expect_identical(format_url(inner), c(
    "jdbc:postgresql://<redacted>@db.example:5432/x",
    "view-source:https://<redacted>@host.example/",
    "jdbc:x://<redacted>@db.example/a",
    "jdbc:x:https%3A%2F%2F<redacted>@db.example%2Fa"
  ))
  # What stands around the token is escaped as ever.
  expect_identical(
    format_url("jdbc:x:<//u:p@h/caf%C3%A9%3C//%C3%A9:p@%E2%80%AE"),
    "jdbc:x:<U+003C>//<redacted>@h/caf\u00e9%3C//<redacted>@<U+202E>"
  )
})

test_that("format_url() hides it in a path, query and fragment as well", {
  expect_identical(
    format_url(c(
      "http://h.example/https://user:pw@h2.example/",
      "http://h.example/?u=https://user:pw@h2.example/&v=1",
      "http://h.example/?u=https%3A%2F%2Fuser%3Ap%25w%40h2.example%2Fa%40b",
      "http://h.example/#https://user:pw@h2.example/"
    )),
    c(
      "http://h.example/https://<redacted>@h2.example/",
      "http://h.example/?u=https://<redacted>@h2.example/&v=1",
      "http://h.example/?u=https%3A%2F%2F<redacted>@h2.example%2Fa%40b",
      "http://h.example/#https://<redacted>@h2.example/"
    )
  )
  # Without it, the clean URL would name another page.
  nested <- "http://h.example/https://user:pw@h2.example/"
  expect_identical(get_clean_url(nested), nested)
})

test_that("an \"@\" that ends no login stays", {
  same <- c(
    "mailto:jane@example.com", "MAILTO:jane@example.com",
    "xmpp:jane@example.com", "sip:jane:pw@h.example", "sips:jane@h.example",
    "acct:jane@h.example", "im:jane@h.example", "pres:jane@h.example",
    "mid:1@h.example", "cid:1@h.example", "news:1@h.example",
    "data:text/plain,a@b", "javascript:a@b", "foo:a/b@c",
    "https://h.example//@jane/post", "https://h.example/@jane"
  )
  shown <- sub("MAILTO", "mailto", same, fixed = TRUE)
  expect_identical(format_url(same), shown)
  expect_identical(get_clean_url(same), shown)
  # "&" ends the parameter that holds the address.
  other <- "https://h.example/?u=https://a.example&mail=jane@b.example"
  expect_identical(format_url(other), other)
})

test_that("nothing but the clean URL and the display text changes", {
  x <- c(front, inner)
  parsed <- safe_parse_urls(x)
  expect_identical(parsed$path, sub("^[^:]*:", "", x))
  expect_identical(parsed$user, rep(NA_character_, length(x)))
  expect_identical(parsed$password, rep(NA_character_, length(x)))
  expect_identical(parsed$parse_status, rep("ok", length(x)))
  expect_identical(serialize_url(x), x)
  expect_identical(
    parsed[names(parsed) != "clean_url"],
    safe_parse_urls(x, credential_handling = "reject")[
      names(parsed) != "clean_url"
    ]
  )
  expect_length(unique(get_url_key(x)), length(x))
})

test_that("a login with one half percent-encoded is hidden too", {
  expect_identical(
    format_url(c(
      "https://x.example/?next=https://user:pw%40host.example/&b=c@d",
      "https://x.example/?next=https%3A%2F%2Fuser:pw@host.example%2F",
      "https://x.example/a#https:%2F/user:pw%40host.example/",
      "jdbc:x://jane%40work:pw@db.example/a",
      "https://x.example/?next=https://user:p%2Fw@host.example",
      "https://x.example/?next=https://host.example%2Fnotes%40b.example"
    )),
    c(
      "https://x.example/?next=https://<redacted>@host.example/&b=c@d",
      "https://x.example/?next=https%3A%2F%2F<redacted>@host.example%2F",
      "https://x.example/a#https:%2F/<redacted>@host.example/",
      "jdbc:x://<redacted>@db.example/a",
      "https://x.example/?next=https://<redacted>@host.example",
      "https://x.example/?next=https://host.example%2Fnotes%40b.example"
    )
  )
  # The clean URL follows the standard: "%40" is no "@" (WHATWG URL 4.4,
  # authority state).
  expect_identical(
    get_clean_url(c("jdbc:x://jane%40work:pw@db.example/a",
                    "jdbc:x://db.example%40a/")),
    c("jdbc:x://db.example/a", "jdbc:x://db.example%40a/")
  )
})

test_that("the text of a data: or javascript: URL stays in the clean URL", {
  x <- c("data:text/plain,//me@example.com", "javascript:f('//a:b@h.example')")
  both_standards(function(standard) {
    for (login in c("strip", "reject")) {
      expect_identical(
        get_clean_url(x, url_standard = standard, credential_handling = login,
                      scheme_acceptance = "general"),
        x, info = standard
      )
    }
  })
  expect_identical(
    format_url(x[[1L]]), "data:text/plain,//<redacted>@example.com"
  )
})

test_that("a string with very many logins loses each of them", {
  x <- paste0("jdbc:x:", strrep("//a@", 1e5L), "h/")
  expect_identical(
    get_clean_url(x), paste0("jdbc:x:", strrep("//", 1e5L), "h/")
  )
  expect_identical(
    format_url(x), paste0("jdbc:x:", strrep("//<redacted>@", 1e5L), "h/")
  )
})
