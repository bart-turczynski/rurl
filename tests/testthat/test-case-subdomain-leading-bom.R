# RURL-opwjlnla: the case, subdomain and www policies, and the host helpers
# beside them, read past a U+FEFF that starts their input.
#
# Some stringi functions skip a U+FEFF (the byte-order mark) at the start of
# their input (see .starts_with_bom()). A host or path led by the mark holds it
# as ordinary data: the WHATWG URL Standard does not strip it (it is not a C0
# control or space) and RFC 3986 has no rule for it. Each U+FEFF row has a
# U+200B twin: a zero-width code point stringi does not skip, so a twin that
# already gives the right answer shows the defect is the mark's alone.

bom <- "\ufeff"
zwsp <- "\u200b"

# `url_standard = NULL` reads as "whatwg" (ADR 0020), so it is no arm of its
# own here.
arms <- list(whatwg = "whatwg", rfc3986 = "rfc3986")

# RUL-030 (owner ruling 2026-10-12, RURL-pntbujzc): under rfc3986 a raw
# non-ASCII code point, U+FEFF and U+200B included, is a parse error (RFC 3986
# sections 2, 2.5 and 3.2.2: a URI is US-ASCII, non-ASCII data is written as
# percent-encoded UTF-8, and `reg-name` admits no raw non-ASCII), so the
# record's components are NA there. The pipeline mark handling these tests
# guarded was reached only by the frozen `url_standard = NULL` profile, which
# ADR 0020 retired; the helpers keep their own pins below.
rfc_na <- function(an, value) {
  if (identical(an, "rfc3986")) NA_character_ else value
}
# The same re-pin for a vector of rows parsed under rfc3986: a row whose input
# holds a byte outside ASCII is NA.
rfc_na_rows <- function(urls, value) {
  value[grepl("[^\\x01-\\x7f]", urls, perl = TRUE, useBytes = TRUE)] <-
    NA_character_
  value
}

# One parse under one arm.
arm_parse <- function(url, arm, ...) {
  if (is.null(arm)) {
    safe_parse_urls(url, ...)
  } else {
    safe_parse_urls(url, url_standard = arm, ...)
  }
}

# The columns a fix may not move: all but host, clean_url and `also`.
unmoved_cols <- function(p, also = character(0)) {
  p[setdiff(names(p), c("host", "clean_url", also))]
}

# Exercise explicit folds on each named profile. Under WHATWG these
# shape only clean_url (ADR 0020 D4a).
case_parse <- function(url, arm, case_handling) {
  switch(arm,
    whatwg = safe_parse_urls(url, profile = "whatwg",
                             case_handling = case_handling),
    rfc3986 = safe_parse_urls(url, profile = "rfc-syntax",
                              case_handling = case_handling)
  )
}

# --- Case policy: pins --------------------------------------------------------

test_that("case policy: the U+200B twins already keep the code point", {
  r <- .apply_case_policy_vec(
    paste0(zwsp, "ab.example"),
    c("\u200b/aB", paste0(zwsp, "\u03a3"), paste0(zwsp, "A\u03a3")),
    "http", "upper"
  )
  expect_identical(r$host, paste0(zwsp, "AB.EXAMPLE"))
  expect_identical(r$path[[1L]], "\u200b/AB")
  # Lowering keeps Unicode case mapping, context included: a capital sigma
  # after a cased letter is final, one with nothing cased before it is not.
  r <- .apply_case_policy_vec(
    NA_character_,
    c("\u200b/aB", paste0(zwsp, "\u03a3"), paste0(zwsp, "A\u03a3")),
    NA_character_, "lower"
  )
  expect_identical(
    r$path,
    c("\u200b/ab", paste0(zwsp, "\u03c3"), paste0(zwsp, "a\u03c2"))
  )
  for (an in "rfc3986") {
    p <- case_parse(paste0("http://", zwsp, "ab.example/x"), an, "upper")
    expect_identical(p$host, rfc_na(an, paste0(zwsp, "AB.EXAMPLE")),
                     label = an)
    expect_identical(p$clean_url,
                     rfc_na(an, paste0("HTTP://", zwsp, "AB.EXAMPLE/X")),
                     label = an)
    expect_identical(
      case_parse(paste0("file:", zwsp, "aB"), an, "upper")$path,
      rfc_na(an, paste0(zwsp, "AB")), label = an
    )
    expect_identical(
      case_parse(paste0("file:", zwsp, "aB"), an, "lower")$path,
      rfc_na(an, paste0(zwsp, "ab")), label = an
    )
  }
})

test_that("case policy negative controls: no mark, or a mark not first", {
  r <- .apply_case_policy_vec(
    c("Ab.example", paste0("a", bom, "b.example")),
    c("/aB", paste0("/", bom, "aB")), c("http", "http"), "upper"
  )
  expect_identical(r$host, c("AB.EXAMPLE", paste0("A", bom, "B.EXAMPLE")))
  expect_identical(r$path, c("/AB", paste0("/", bom, "AB")))
  r <- .apply_case_policy_vec(
    NA_character_, c("\u03a3", "A\u03a3", paste0("a", bom, "B")),
    NA_character_, "lower"
  )
  expect_identical(r$path, c("\u03c3", "a\u03c2", paste0("a", bom, "b")))
  # `lower` / `lower_host` lower the host with the ASCII helper, which keeps
  # the mark; `keep` and `lower_host` leave the path alone.
  for (ch in c("lower", "lower_host")) {
    expect_identical(
      .apply_case_policy_vec(paste0(bom, "Ab.example"), NA_character_,
                             NA_character_, ch)$host,
      paste0(bom, "ab.example"), label = ch
    )
  }
  for (ch in c("keep", "lower_host")) {
    expect_identical(
      .apply_case_policy_vec(NA_character_, "\ufeff/aB",
                             NA_character_, ch)$path,
      "\ufeff/aB", label = ch
    )
  }
  for (an in "rfc3986") {
    p <- case_parse(paste0("http://h.example/", bom, "aB"), an, "upper")
    expect_identical(p$path, rfc_na(an, paste0("/", bom, "AB")), label = an)
    expect_identical(case_parse("http://Ab.example/aB", an, "upper")$host,
                     "AB.EXAMPLE", label = an)
  }
})

test_that("whatwg: no cased string starts with the mark", {
  # The host presentation runs UTS-46 domain to ASCII before the case policy,
  # and UTS-46 maps U+FEFF (and U+200B) to nothing; the file state roots the
  # path first. Only the cleaned URL folds the text after the mark.
  for (mark in c(bom, zwsp)) {
    p <- case_parse(paste0("http://", mark, "ab.example/x"), "whatwg", "upper")
    expect_identical(p$host, "ab.example")
    expect_identical(p$clean_url, "HTTP://AB.EXAMPLE/X")
  }
  upper <- case_parse(paste0("file:", bom, "aB"), "whatwg", "upper")
  lower <- case_parse(paste0("file:", bom, "aB"), "whatwg", "lower")
  expect_identical(upper$path, "/%EF%BB%BFaB")
  expect_identical(lower$path, "/%EF%BB%BFaB")
  # Folding writes what is not ASCII as escapes (#136).
  expect_identical(upper$clean_url, "FILE:///%EF%BB%BFAB")
  expect_identical(lower$clean_url, "file:///%EF%BB%BFab")
})

# --- Case policy: the defect --------------------------------------------------

test_that("case policy keeps a mark that starts the host or the path", {
  # stri_trans_toupper() and stri_trans_tolower() drop a U+FEFF that starts
  # their input: the host became `AB.EXAMPLE` and the paths `/AB`, `/ab`,
  # and the sigma rows lost the mark. Like the U+200B twins above, the mark
  # now stays, a second mark included, and the sigma context is unchanged.
  r <- .apply_case_policy_vec(
    paste0(bom, "ab.example"),
    c("\ufeff/aB", paste0(bom, bom, "aB")), "http", "upper"
  )
  expect_identical(r$host, paste0(bom, "AB.EXAMPLE"))
  expect_identical(r$path, c("\ufeff/AB", paste0(bom, bom, "AB")))
  r <- .apply_case_policy_vec(
    NA_character_,
    c("\ufeff/aB", paste0(bom, "\u03a3"), paste0(bom, "A\u03a3")),
    NA_character_, "lower"
  )
  expect_identical(
    r$path,
    c("\ufeff/ab", paste0(bom, "\u03c3"), paste0(bom, "a\u03c2"))
  )
})

test_that("rfc3986 (rfc-syntax + override): a mark-led row is a parse error", {
  # The profile override once reached the same helper (host `AB.EXAMPLE`,
  # paths `AB` and `ab`, then the mark kept). Under RUL-030 the raw U+FEFF is
  # itself a parse error (RFC 3986 sections 2, 2.5, 3.2.2), so the case policy
  # never sees the row.
  p <- case_parse(paste0("http://", bom, "ab.example/x"), "rfc3986", "upper")
  expect_identical(p$host, NA_character_)
  expect_identical(p$clean_url, NA_character_)
  expect_identical(p$parse_status, "error")
  expect_identical(
    case_parse(paste0("file:", bom, "aB"), "rfc3986", "upper")$path,
    NA_character_
  )
  expect_identical(
    case_parse(paste0("file:", bom, "aB"), "rfc3986", "lower")$path,
    NA_character_
  )
})

# --- Subdomain trim -----------------------------------------------------------

# Under whatwg the subdomain and www policies read the host after UTS-46 maps
# the mark away (RURL-fobwctml), so a mark-led host gets its unmarked twin's
# output. These are pinned for the arm and for the profile.
whatwg_parse <- function(url, arm, ...) {
  switch(arm,
    std = safe_parse_urls(url, url_standard = "whatwg", ...),
    profile = safe_parse_urls(url, profile = "whatwg", ...)
  )
}

test_that("subdomain trim: the U+200B twins and the negative controls", {
  # Under rfc3986 the twin's row is a parse error (RUL-030). Under whatwg the
  # trim reads
  # the mapped host, whose first label is `www` (RURL-fobwctml).
  for (an in names(arms)) {
    arm <- arms[[an]]
    sub_host <- function(u, k) {
      clean_url_host(arm_parse(u, arm, subdomain_levels_to_keep = k))
    }
    expect_identical(sub_host(paste0("http://", zwsp, "www.example.com/"), 0),
                     if (an == "whatwg") "www.example.com" else
                       rfc_na(an, "example.com"),
                     label = an)
    expect_identical(
      sub_host(paste0("http://", zwsp, "www.example.com/"), 1),
      if (an == "whatwg") "www.example.com" else
        rfc_na(an, paste0(zwsp, "www.example.com")),
      label = an
    )
    expect_identical(sub_host("http://www.a.example.com/", 0),
                     "www.example.com", label = an)
    expect_identical(sub_host("http://www.example.com/", 0),
                     "www.example.com", label = an)
    expect_identical(sub_host("http://a.b.example.com/", 0), "example.com",
                     label = an)
    expect_identical(sub_host(paste0("http://", bom, "a.b.example.com/"), 0),
                     rfc_na(an, "example.com"), label = an)
    expect_identical(sub_host(paste0("http://", bom, "a.b.example.com/"), 1),
                     rfc_na(an, "b.example.com"), label = an)
  }
})

test_that("subdomain trim reads a mark-led www label as a subdomain label", {
  # stri_startswith_fixed() read `www.` past the mark, so the trim took the
  # host for www-prefixed: stri_sub() then cut the mark off with `www.`. The
  # mark-led label is a subdomain label, trimmed like its U+200B twin. This is
  # the helper's non-WHATWG reading (the whatwg one maps the mark away first,
  # pinned below).
  expect_identical(
    .apply_subdomain_policy_vec(
      c(paste0(bom, "www.example.com"), paste0(bom, "WWW.example.com"),
        paste0(zwsp, "www.example.com"), paste0(bom, "www.a.example.com")),
      rep("example.com", 4L), 0, rep(FALSE, 4L), url_standard = "rfc3986"
    ),
    rep("example.com", 4L)
  )
  expect_identical(
    .apply_subdomain_policy_vec(paste0(bom, "www.a.example.com"),
                                "example.com", 1, FALSE,
                                url_standard = "rfc3986"),
    "a.example.com"
  )
  for (an in "rfc3986") {
    sub_host <- function(u, k) {
      arm_parse(u, arms[[an]], subdomain_levels_to_keep = k)$host
    }
    # A host led by the mark, `www.` and a registrable domain: the trim kept
    # it whole; keep = 0 now drops the mark-led label.
    expect_identical(sub_host(paste0("http://", bom, "www.example.com/"), 0),
                     rfc_na(an, "example.com"), label = an)
    expect_identical(sub_host(paste0("http://", bom, "www.example.com/"), 1),
                     rfc_na(an, paste0(bom, "www.example.com")), label = an)
    # With more labels, the trim dropped the mark, kept `www.` and trimmed
    # the rest (`www.example.com`, `www.a.example.com`). The mark-led label
    # now counts and is trimmed first; a keep that trims nothing leaves the
    # host as written (it was `www.a.example.com`).
    u <- paste0("http://", bom, "www.a.example.com/")
    expect_identical(sub_host(u, 0), rfc_na(an, "example.com"), label = an)
    expect_identical(sub_host(u, 1), rfc_na(an, "a.example.com"), label = an)
    expect_identical(sub_host(u, 2),
                     rfc_na(an, paste0(bom, "www.a.example.com")), label = an)
    expect_identical(sub_host(u, 5),
                     rfc_na(an, paste0(bom, "www.a.example.com")), label = an)
  }
})

test_that("rfc-syntax: a mark-led www host is a parse error", {
  # The trim rebuilds a host it acts on and lowercases its registrable labels;
  # it once left `<U+FEFF>WWW.Example.com` whole. Under RUL-030 the raw U+FEFF
  # is a parse error (RFC 3986 sections 2, 2.5, 3.2.2), so the trim never
  # sees the row, whatever the keep.
  u <- paste0("http://", bom, "WWW.Example.com/A")
  rs <- function(u, k) {
    safe_parse_urls(u, profile = "rfc-syntax", subdomain_levels_to_keep = k)
  }
  for (k in c(1, 2, 5)) {
    p <- rs(u, k)
    expect_identical(p$host, NA_character_, label = k)
    expect_identical(p$clean_url, NA_character_, label = k)
  }
  expect_identical(rs(u, 0)$host, NA_character_)
  u <- paste0("http://", bom, "www.a.B.Example.com/")
  expect_identical(rs(u, 5)$host, NA_character_)
  expect_identical(rs(u, 3)$host, NA_character_)
  expect_identical(rs(u, 2)$host, NA_character_)
  # The ASCII row is rebuilt as before; the marked rows and the twin are
  # parse errors under RUL-030.
  expect_identical(
    rs(c("http://a.B.Example.com/", paste0("http://", bom, "a.B.Example.com/"),
         paste0("http://", bom, bom, "www.a.Example.com/"),
         paste0("http://", zwsp, "www.a.B.Example.com/")), 5)$clean_url,
    c("http://a.B.example.com/", NA, NA, NA)
  )
})

test_that("whatwg: the subdomain trim reads the mapped host", {
  # Before RURL-fobwctml the trim read `www.` past this mark only because
  # stri_startswith_fixed() skips it; it now reads the UTS-46-mapped host,
  # which no longer holds the mark, and the values are unchanged.
  for (arm in c("std", "profile")) {
    sub_host <- function(u, k) {
      clean_url_host(whatwg_parse(u, arm, subdomain_levels_to_keep = k))
    }
    for (k in c(0, 1)) {
      expect_identical(
        sub_host(paste0("http://", bom, "www.example.com/"), k),
        "www.example.com", label = paste(arm, k)
      )
      expect_identical(
        sub_host(paste0("http://", bom, "WWW.Example.com/A"), k),
        "www.example.com", label = paste(arm, k)
      )
    }
    u <- paste0("http://", bom, "www.a.example.com/")
    expect_identical(sub_host(u, 0), "www.example.com", label = arm)
    expect_identical(sub_host(u, 1), "www.a.example.com", label = arm)
    expect_identical(sub_host(u, 2), "www.a.example.com", label = arm)
    p <- whatwg_parse(u, arm, subdomain_levels_to_keep = 0)
    expect_identical(p$clean_url, "http://www.example.com/", label = arm)
    expect_identical(p$parse_status, "ok", label = arm)
  }
  # The helper itself, as the pipeline calls it under whatwg: it maps the
  # mark away before the trim, for U+FEFF and U+200B alike.
  expect_identical(
    .apply_subdomain_policy_vec(
      c(paste0(bom, "www.example.com"), paste0(bom, "www.a.example.com"),
        paste0(zwsp, "www.a.example.com")),
      rep("example.com", 3L), 0, rep(FALSE, 3L), url_standard = "whatwg"
    ),
    rep("www.example.com", 3L)
  )
})

test_that("rows the subdomain fix does not reach keep their values", {
  # Byte-identical to the trim before this fix: no mark, a mark not first,
  # two marks, a mark not followed by `www.`, and the U+200B twin.
  u <- c("http://www.example.com/", "http://WWW.Example.com/A",
         "http://www.a.B.Example.com/", "http://a.B.Example.com/",
         "http://www.com/", "http://example.com/",
         "http://www.m\u00fcnchen.de/", "http://a.m\u00fcnchen.de/",
         paste0("http://", zwsp, "www.a.B.Example.com/"),
         paste0("http://a", bom, "b.www.Example.com/"),
         paste0("http://", bom, bom, "www.a.Example.com/"),
         paste0("http://", bom, "a.B.Example.com/"),
         paste0("http://", bom, "Example.com/"))
  rs <- function(k) {
    clean_url_host(safe_parse_urls(u, profile = "rfc-syntax",
                                   subdomain_levels_to_keep = k))
  }
  # RUL-030: under rfc-syntax every row with a raw non-ASCII code point (the
  # IDN rows, the twin and the marked rows) is a parse error (RFC 3986
  # sections 2, 2.5, 3.2.2); `rfc_na_rows()` re-pins those cells to NA.
  expect_identical(rs(0), rfc_na_rows(u, c(
    "www.example.com", "WWW.Example.com", "www.example.com", "example.com",
    "www.com", "example.com", "www.m\u00fcnchen.de", "m\u00fcnchen.de",
    "example.com", "example.com", "example.com", "example.com",
    "\ufeffExample.com"
  )))
  expect_identical(rs(1), rfc_na_rows(u, c(
    "www.example.com", "WWW.Example.com", "www.B.example.com", "B.example.com",
    "www.com", "example.com", "www.m\u00fcnchen.de", "a.m\u00fcnchen.de",
    "B.example.com", "www.example.com", "a.example.com", "B.example.com",
    "\ufeffExample.com"
  )))
  expect_identical(rs(2), rfc_na_rows(u, c(
    "www.example.com", "WWW.Example.com", "www.a.B.example.com",
    "a.B.example.com", "www.com", "example.com", "www.m\u00fcnchen.de",
    "a.m\u00fcnchen.de", "a.B.example.com", "a\ufeffb.www.example.com",
    "\ufeff\ufeffwww.a.example.com", "\ufeffa.B.example.com",
    "\ufeffExample.com"
  )))
  # The whatwg host is the ASCII host the host parser records (RUL-034).
  expect_identical(
    safe_parse_urls(u, url_standard = "whatwg",
                    subdomain_levels_to_keep = 2)$host,
    c("www.example.com", "www.example.com", "www.a.b.example.com",
      "a.b.example.com", "www.com", "example.com", "www.xn--mnchen-3ya.de",
      "a.xn--mnchen-3ya.de", "www.a.b.example.com", "ab.www.example.com",
      "www.a.example.com", "a.b.example.com", "example.com")
  )
  expect_identical(
    clean_url_host(safe_parse_urls(u, profile = "rfc-syntax",
                                   www_handling = "if_no_subdomain")),
    rfc_na_rows(u, c(
      "www.example.com", "www.Example.com", "www.a.B.Example.com",
      "a.B.Example.com", "www.com", "www.example.com", "www.m\u00fcnchen.de",
      "a.m\u00fcnchen.de", "\u200bwww.a.B.Example.com",
      "a\ufeffb.www.Example.com", "\ufeff\ufeffwww.a.Example.com",
      "\ufeffa.B.Example.com", "www.\ufeffExample.com"))
  )
})

# --- www_handling = "if_no_subdomain" -----------------------------------------

test_that("if_no_subdomain: the U+200B twins and the negative controls", {
  # Under rfc3986 a raw non-ASCII row is a parse error (RUL-030); a host that
  # starts with `www.` gets no `www.`. Under whatwg the policy reads the
  # mapped host `www.com` (RURL-fobwctml).
  for (an in names(arms)) {
    arm <- arms[[an]]
    www_host <- function(u) {
      clean_url_host(arm_parse(u, arm, www_handling = "if_no_subdomain"))
    }
    expect_identical(
      www_host(paste0("http://", zwsp, "www.com/")),
      if (an == "whatwg") "www.com" else
        rfc_na(an, paste0("www.", zwsp, "www.com")),
      label = an
    )
    expect_identical(www_host("http://www.com/"), "www.com", label = an)
    expect_identical(www_host("http://example.com/"), "www.example.com",
                     label = an)
    expect_identical(
      www_host(paste0("http://", bom, "example.com/")),
      if (an == "whatwg") "www.example.com" else
        rfc_na(an, paste0("www.", bom, "example.com")),
      label = an
    )
    expect_identical(
      www_host(paste0("http://", bom, "www.example.com/")),
      if (an == "whatwg") "www.example.com" else
        rfc_na(an, paste0(bom, "www.example.com")),
      label = an
    )
  }
})

test_that("if_no_subdomain reads a mark-led www label as part of the apex", {
  # stri_startswith_fixed() read `www.` past the mark, so the apex
  # `\ufeffwww.com` counted as already www-prefixed and got no `www.`.
  expect_identical(
    .apply_www_if_no_subdomain_vec(
      c(paste0(bom, "www.com"), paste0(bom, "WWW.com"), paste0(zwsp, "www.com"))
    ),
    c(paste0("www.", bom, "www.com"), paste0("www.", bom, "WWW.com"),
      paste0("www.", zwsp, "www.com"))
  )
  # Under rfc3986 the row is a parse error (RUL-030; RFC 3986 sections 2,
  # 2.5, 3.2.2); the helper pin above carries the coverage.
  expect_identical(
    arm_parse(paste0("http://", bom, "www.com/"), "rfc3986",
              www_handling = "if_no_subdomain")$host,
    NA_character_
  )
})

test_that("whatwg: if_no_subdomain reads the mapped host", {
  # WHATWG's own host is `www.com`. Before RURL-fobwctml the policy reached
  # it only because stri_startswith_fixed() skips the mark; it now reads the
  # UTS-46-mapped host, and the values are unchanged.
  for (arm in c("std", "profile")) {
    www_parse <- function(u) {
      whatwg_parse(u, arm, www_handling = "if_no_subdomain")
    }
    p <- www_parse(paste0("http://", bom, "www.com/"))
    expect_identical(p$host, "www.com", label = arm)
    expect_identical(p$clean_url, "http://www.com/", label = arm)
    expect_identical(p$parse_status, "ok", label = arm)
    expect_identical(www_parse(paste0("http://", bom, "WWW.com/"))$host,
                     "www.com", label = arm)
    expect_identical(www_parse(paste0("http://", bom, "www.co.uk/"))$host,
                     "www.co.uk", label = arm)
  }
  # The mapping is the caller's: the www policy maps the host, then hands the
  # mapped host to the if_no_subdomain helper.
  expect_identical(
    .apply_www_policy_vec(c(paste0(bom, "www.com"), paste0(zwsp, "www.com")),
                          "if_no_subdomain", c(FALSE, FALSE),
                          url_standard = "whatwg"),
    c("www.com", "www.com")
  )
})

# --- Host helpers with no output difference in the pipeline ------------------

test_that("the strict IP detector does not read an address past the mark", {
  # The dotted-quad tail match read past the mark and called the first two
  # hosts addresses. In the pipeline no such host parses, so no output moved.
  expect_identical(
    .detect_ip_host_vec(c(
      paste0(bom, "::1.2.3.4"), paste0(bom, "[::1.2.3.4]"),
      paste0(zwsp, "::1.2.3.4"), paste0(zwsp, "[::1.2.3.4]"),
      "::1.2.3.4", "[::1.2.3.4]", paste0(bom, "1.2.3.4"), "1.2.3.4"
    )),
    c(FALSE, FALSE, FALSE, FALSE, TRUE, TRUE, FALSE, TRUE)
  )
})

test_that("the host-shape gate does not read a bracket past the mark", {
  # stri_startswith_fixed() read `[` past the mark, so the token kept its
  # brackets and read as a canonical IPv6 literal. It now cuts like the twin.
  cl <- .classify_input_host_vec(c(
    paste0("http://", bom, "[::1.2.3.4]/"),
    paste0("http://", zwsp, "[::1.2.3.4]/"),
    "http://[::1.2.3.4]/"
  ))
  expect_identical(
    cl$host_token,
    c(paste0(bom, "[:"), paste0(zwsp, "[:"), "[::1.2.3.4]")
  )
  expect_identical(cl$is_canonical_ip, c(FALSE, FALSE, TRUE))
  # Signature: every arm fails these rows before and after.
  for (an in names(arms)) {
    expect_identical(
      arm_parse(c(paste0("http://", bom, "[::1.2.3.4]/"),
                  paste0("http://", zwsp, "[::1.2.3.4]/")),
                arms[[an]])$parse_status,
      c("error", "error"), label = an
    )
  }
})

test_that("the WHATWG host model does not read a bracket past the mark", {
  # A mark-led host was read as bracketed, so it skipped domain to ASCII and
  # kept the mark. It now maps like its twin; the row fails either way.
  hosts <- c(paste0(bom, "[a.1"), paste0(zwsp, "[a.1"), "[a.1")
  m <- .apply_host_standard_model_vec(hosts, hosts, rep(FALSE, 3L), "whatwg",
                                      rep(FALSE, 3L))
  expect_identical(m$host, c("[a.1", "[a.1", "[a.1"))
  expect_identical(m$fatal, c(TRUE, TRUE, TRUE))
  expect_identical(m$is_ip, c(FALSE, FALSE, FALSE))
})

test_that("the WHATWG userinfo rewrite leaves a mark-led row alone", {
  # The `^scheme:` match read past the mark and the rebuilt row lost it
  # (`http://a%20b@h/`); the row is now left alone, like its twin. Phase 1
  # prefixes `http://` to every row led by the mark, so the pipeline never
  # hands this helper one.
  u <- c(paste0(bom, "http://a b@h/"), paste0(zwsp, "http://a b@h/"),
         "http://a b@h/", paste0("http://", bom, "a b@h/"))
  expect_identical(
    .encode_userinfo_charset_vec(u, "whatwg")$url,
    c(paste0(bom, "http://a b@h/"), paste0(zwsp, "http://a b@h/"),
      "http://a%20b@h/",
      paste0("http://", bom, "a%20b@h/"))
  )
  expect_identical(
    safe_parse_urls(paste0(bom, "http://a b@h/"),
                    url_standard = "whatwg")$parse_status,
    "error"
  )
})
