# Tests for file:// support (RURL-rutsdflg, epic RURL-apxhgjhf). WHATWG treats
# file as a special scheme; RFC 3986 admits it as an ordinary registered
# hierarchical scheme. rurl supports the plain hostless forms `file:///...` and
# `file://localhost/...`. The localhost authority DECOMPOSES differently per
# selector -- collapsed to an empty host under `whatwg` (the default; NULL
# means the same, ADR 0020), reported as an ordinary `reg-name` under
# `rfc3986` (RURL-zyytztdd).

test_that("file URLs parse under both standard profiles", {
  urls <- c(
    "file://localhost/path/to/file.txt",
    "file:///path/to/file.txt"
  )

  # Everything EXCEPT the localhost host decomposition is selector-invariant.
  for (std in c("whatwg", "rfc3986")) {
    parsed <- safe_parse_urls(urls, url_standard = std)

    expect_identical(parsed$scheme, c("file", "file"), info = std)
    expect_identical(
      parsed$path, c("/path/to/file.txt", "/path/to/file.txt"), info = std
    )
    expect_identical(parsed$parse_status, c("ok", "ok"), info = std)
    expect_identical(parsed$port, c(NA_integer_, NA_integer_), info = std)
  }

  # This test previously asserted an empty host and a hostless `clean_url` for
  # BOTH selectors, i.e. it pinned RURL-zyytztdd's defect on the `rfc3986` half.
  # These are the presentation host and surface (c), not the identity record --
  # characterization of the accessor surface, not the conformance claim, which
  # the `.fsss_record_vec()` test below owns.
  w <- safe_parse_urls(urls, url_standard = "whatwg")
  expect_true(all(is.na(w$host)))
  expect_identical(
    w$clean_url, c("file:///path/to/file.txt", "file:///path/to/file.txt")
  )

  r <- safe_parse_urls(urls, url_standard = "rfc3986")
  expect_identical(r$host, c("localhost", NA_character_))
  expect_identical(
    r$clean_url,
    c("file://localhost/path/to/file.txt", "file:///path/to/file.txt")
  )
})

# RURL-zyytztdd. `localhost` is an ordinary `reg-name` under RFC 3986 S3.2.2, so
# the grammar-fidelity selector must REPORT it. Emptying it is WHATWG's
# file-host rule ("if host is localhost, set host to the empty string"), which
# ADR 0012 D5 scopes to WHATWG by explicit contrast with its `rfc-syntax`
# clause.
# RFC 8089 S2 lists the normative authority as empty, `localhost`, or `host` --
# three legal FORMS, none of them rewritten into another. Its App. B equivalence
# of `file://localhost/p` with `file:///p` is an equivalence, not an identical
# decomposition, and ADR 0007 puts `file` expansion out of the selector's scope.
test_that("rfc3986 reports localhost as an ordinary reg-name host", {
  u <- c("file://localhost/path/to/file.txt", "file:///path/to/file.txt")
  r <- rurl:::.fsss_record_vec(u, "rfc3986", NULL)

  expect_identical(r$ok, c(TRUE, TRUE))
  expect_identical(r$host, c("localhost", ""))
  expect_identical(r$host_kind, c("present", "empty"))
  expect_identical(r$authority_delimiter_present, c(TRUE, TRUE))
  expect_identical(r$path, c("/path/to/file.txt", "/path/to/file.txt"))

  # The host is now on the same seam as any other reg-name, so it preserves
  # source case exactly as `foo://Example.COM/p` does under this selector
  # (S6.2.2.1 lowercasing is a NORMALIZATION, not a parse result).
  expect_identical(
    rurl:::.fsss_record_vec("file://LocalHost/p", "rfc3986", NULL)$host,
    "LocalHost"
  )

  # Surface (b): the serializer round-trips the authority it was given.
  expect_identical(
    serialize_url(u, standard = "rfc3986", form = "source"),
    c("file://localhost/path/to/file.txt", "file:///path/to/file.txt")
  )
})

test_that("whatwg and NULL keep the localhost empty-host mapping", {
  u <- c("file://localhost/path/to/file.txt", "file:///path/to/file.txt")

  w <- rurl:::.fsss_record_vec(u, "whatwg", NULL)
  expect_identical(w$host, c("", ""))
  expect_identical(w$host_kind, c("empty", "empty"))
  expect_identical(
    serialize_url(u, standard = "whatwg", form = "source"),
    c("file:///path/to/file.txt", "file:///path/to/file.txt")
  )

  # The default (and NULL) is whatwg (ADR 0020 D4), so it keeps the collapse,
  # which `rfc3986` does not apply.
  expect_identical(
    serialize_url(u, form = "source"),
    c("file:///path/to/file.txt", "file:///path/to/file.txt")
  )
  expect_true(is.na(get_host("file://localhost/p")))
})

test_that("file URLs compose with accessors and scheme classification", {
  u <- "file://localhost/path/to/file.txt"

  expect_identical(get_clean_url(u, url_standard = "whatwg"),
    "file:///path/to/file.txt")
  expect_identical(get_path(u, url_standard = "whatwg"), "/path/to/file.txt")
  expect_true(is.na(get_host(u, url_standard = "whatwg")))
  expect_identical(get_scheme_class(u, url_standard = "whatwg"), "special")
})

test_that("legacy and RFC file forms are parsed by the in-tree overlay", {
  # These two inputs are the epic's known-divergent pair (RURL-gxqdmpcp): they
  # returned "error" on Linux/macOS and "ok" on Windows from the SAME external
  # call, because that engine's file: handling was a BUILD property. They are
  # now
  # decided by the in-tree RFC 8089 overlay, so the answer is the same on every
  # platform. This test previously asserted the macOS half of that divergence.
  urls <- c("file://example.com/path", "file:///c:/Windows/System32")

  expect_identical(get_parse_status(urls), c("ok", "ok"))
  expect_identical(
    get_parse_status(urls, url_standard = "rfc3986"), c("ok", "ok")
  )
  # The default whatwg file state machine and the "rfc3986" overlay agree on
  # these two (RURL-obsweger decision (a) routed rfc3986 to the overlay).
  expect_identical(
    get_clean_url(urls), get_clean_url(urls, url_standard = "rfc3986")
  )
  expect_identical(
    get_clean_url(urls),
    c("file://example.com/path", "file:///c:/Windows/System32")
  )
  # The drive-letter path keeps its leading slash. The Windows engine returned
  # path="c:/Windows/System32", which re-parses with host=c: -- one reason not
  # to adopt the Windows answer wholesale.
  expect_identical(get_path(urls)[2L], "/c:/Windows/System32")
})

test_that("file: Gate 1 rejects forms that are not valid RFC 3986", {
  # RFC 8089 App. F gives ABNF to nonstandard forms that ESCAPE RFC 3986:
  # `drive-letter = ALPHA ":" / ALPHA "|"`, but "|" is absent from `pchar`.
  # Gate 1 rejects those; the whatwg profile repairs them instead.
  bs <- paste0("file:///path", rawToChar(as.raw(92L)), "to")
  status <- function(x) get_parse_status(x, url_standard = "rfc3986")
  expect_identical(status("file://C|/x"), "error")
  expect_identical(status(bs), "error")
  expect_identical(status("file://[example]/"), "error")
  # Percent-encoding is the LEGAL way to carry "|" in a reg-name, so the
  # encoded form is accepted where the bare form is not. Confirmed against
  # Ruby's URI::RFC3986_Parser, which draws the same line.
  expect_identical(status("file://C%7C"), "ok")
  # WHATWG repairs rather than rejects (matches adaR / Node `new URL()`).
  expect_identical(
    get_path("file://C|/x", url_standard = "whatwg"), "/C:/x"
  )
})

test_that("file: Gate 2 applies RFC 8089 S2's narrowing of the authority", {
  # The overlay is the `rfc3986` arm's alone (the frozen NULL reading that
  # failed a port, ADR 0012 D4, is retired by ADR 0020); a port is a fact
  # there -- see the test below (RURL-uhkofhjf).
  std <- "rfc3986"
  # userinfo IS admitted, by App. E.1/F's production, and is surfaced as a
  # fact rather than silently discarded.
  u <- "file://user@example.com/path"
  expect_identical(get_parse_status(u, url_standard = std), "ok")
  expect_identical(get_user(u, url_standard = std), "user")
  expect_identical(get_host(u, url_standard = std), "example.com")
  # query/fragment survive: RFC 8089 never mentions either, and RFC 3986 S3.5
  # forbids scheme specs from restricting the fragment at all. RFC 8118 S3
  # depends on this working (application/pdf `#page=`).
  expect_identical(
    get_parse_status("file:///doc.pdf#page=2", url_standard = std), "ok"
  )
  expect_identical(
    get_fragment("file:///doc.pdf#page=2", url_standard = std), "page=2"
  )
  expect_identical(get_query("file:///data.csv?v=2", url_standard = std), "v=2")
  # The default whatwg file host state has no userinfo: "@" is a forbidden
  # host code point, so the row fails there.
  expect_identical(get_parse_status(u), "error")
})

test_that("under rfc3986 a file: port is a FACT, not a Gate 2 failure", {
  # RURL-uhkofhjf. ADR 0012 D5 lists four "scheme-specific facts (parseable !=
  # valid-for-the-scheme)" items for `file` under rfc-syntax: non-absolute path,
  # userinfo, port, query/fragment. Three were already facts; port alone gated
  # the parse. `rfc3986` is the scheme-AGNOSTIC generic syntax, and ADR 0012
  # rules that "scheme-specific restrictions are overlays, not generic parse
  # gates" -- so an RFC 8089 narrowing may not reject here.
  args <- list(url_standard = "rfc3986")
  u <- c("file://example:1/", "file://localhost:8098/path/to/file.txt",
         "file://example.com:80/path")
  expect_identical(
    do.call(get_parse_status, c(list(u), args)), rep("ok", 3L)
  )
  expect_identical(do.call(get_host, c(list(u), args)),
                   c("example", "localhost", "example.com"))
  expect_identical(do.call(get_port, c(list(u), args)), c(1L, 8098L, 80L))

  # The FACT is surfaced, grouped with query/fragment: RFC 8089 mentions a port
  # exactly as often as it mentions a query, which is never.
  d <- get_url_diagnostics(u, url_standard = "rfc3986",
                           scheme_acceptance = "general")
  for (i in seq_along(u)) {
    expect_true("file-component-outside-rfc8089" %in% d[[i]], info = u[[i]])
  }

  # Only the SCHEME-specific narrowing is lifted. RFC 3986 sec 3.2.3 is
  # `port = *DIGIT`, so a non-digit port is still a generic grammar failure,
  # and an EMPTY port is still no port rather than an error.
  expect_identical(
    do.call(get_parse_status,
            c(list(c("file://example:abc/", "file://example:1x/")), args)),
    c("error", "error")
  )
  expect_identical(
    do.call(get_parse_status, c(list("file://example:/"), args)), "ok"
  )
  expect_identical(do.call(get_port, c(list("file://example:/"), args)),
                   NA_integer_)

  # WHATWG, the default, does not move: it runs its own `file:` state machine,
  # whose file host state has no port.
  expect_identical(
    suppressWarnings(get_parse_status(u)), rep("error", 3L)
  )
  expect_identical(
    get_parse_status(u, url_standard = "whatwg"), rep("error", 3L)
  )
})

test_that("WHATWG file parser accepts drive-letter and bare path forms", {
  cases <- data.frame(
    input = c(
      "file:C|/m/",
      "file:C||/m/",
      "file:/C|/",
      "file://C|/",
      "file:///Y:",
      "file:///Y:/",
      "file:",
      "file:.",
      "file:/example.com/",
      "file:.//p",
      "file:/.//p",
      # WHATWG "file host state" (RURL-ufsltsit): a drive letter in the
      # authority position -- `C:` as much as `C|` -- is not a host, and a
      # slash-less one is the whole path (no `/` appended).
      "file://C:/",
      "file://C:",
      "file://d|",
      "file://d:\\x"
    ),
    path = c(
      "/C:/m/",
      "/C||/m/",
      "/C:/",
      "/C:/",
      "/Y:",
      "/Y:/",
      "/",
      "/",
      "/example.com/",
      "//p",
      "//p",
      "/C:/",
      "/C:",
      "/d:",
      "/d:/x"
    ),
    stringsAsFactors = FALSE
  )

  parsed <- safe_parse_urls(cases$input, url_standard = "whatwg")

  expect_identical(parsed$parse_status, rep("ok", nrow(cases)))
  expect_identical(parsed$scheme, rep("file", nrow(cases)))
  expect_true(all(is.na(parsed$host)))
  expect_identical(parsed$path, cases$path)
})

# RURL-msefniuz. WHATWG "path state" resolves `..` through "shorten a URL's
# path", which returns without removing anything when "url's scheme is 'file',
# path's size is 1, and path[0] is a normalized Windows drive letter". The
# absolute parser handed the path to the RFC 3986 section 5.2.4 remover, which
# knows no drive letter and shortened `file:///C:/../` to `file:///`.
test_that("WHATWG file parser never shortens past a lone drive letter", {
  cases <- data.frame(
    input = c(
      "file:///C:/../",
      "file:///C:/a/../..",
      "file:///C:/..",
      "file://host/C:/..",
      # `C|` is normalized to `C:` in the first segment before shortening.
      "file:///C|/..",
      # WHATWG dot segments are atoms: `%2e` counts, case-insensitively.
      "file:///C:/%2e%2e/",
      "file:///C:/a/%2E%2E/%2e%2e/",
      "file:///C:/.%2E/x/%2e",
      # An ordinary `..` below the drive letter still shortens.
      "file:///C:/a/../b",
      # Not a drive letter: two characters, not one, before the colon.
      "file:///Cx/../"
    ),
    serialized = c(
      "file:///C:/",
      "file:///C:/",
      "file:///C:/",
      "file://host/C:/",
      "file:///C:/",
      "file:///C:/",
      "file:///C:/",
      "file:///C:/x/",
      "file:///C:/b",
      "file:///"
    ),
    stringsAsFactors = FALSE
  )

  expect_identical(
    serialize_url(cases$input, standard = "whatwg"), cases$serialized
  )
  parsed <- safe_parse_urls(cases$input, profile = "whatwg")
  expect_identical(parsed$parse_status, rep("ok", nrow(cases)))
  expect_identical(
    parsed$path, sub("^file://[^/]*", "", cases$serialized, perl = TRUE)
  )

  # The clause is keyed on the scheme being `file`: a non-file path with the
  # same shape shortens to `/` exactly as before.
  expect_identical(
    serialize_url("http://h/C:/..", standard = "whatwg"), "http://h/"
  )
  expect_identical(
    safe_parse_urls("http://h/C:/..", profile = "whatwg")$path, "/"
  )

  # Negative controls: the rule is reached only from the WHATWG `file:` state
  # machine. `rfc3986` keeps section 5.2.4's shortening, which equals what
  # `main` produced before this fix.
  ctrl <- c(
    "file:///C:/../", "file:///C:/a/../..", "file:///C:/..",
    "file://host/C:/..", "http://h/C:/.."
  )
  expect_identical(
    serialize_url(ctrl, standard = "rfc3986", form = "normalized"),
    c("file:///", "file:///", "file:///", "file://host/", "http://h/")
  )
  expect_identical(
    serialize_url(ctrl, standard = "rfc3986", form = "source"), ctrl
  )
  expect_identical(
    safe_parse_urls(
      ctrl, url_standard = "rfc3986", scheme_policy = "require",
      scheme_acceptance = "general"
    )$path,
    c("/", "/", "/", "/", "/")
  )
  # The default is whatwg (ADR 0020): its clean_url is the serialization.
  expect_identical(
    safe_parse_urls(ctrl)$clean_url, serialize_url(ctrl, standard = "whatwg")
  )
})

test_that("WHATWG file parser preserves query and fragment on empty paths", {
  parsed <- safe_parse_urls(
    c("file:?q=v", "file:#frag"),
    url_standard = "whatwg",
    query_handling = "keep"
  )

  expect_identical(parsed$parse_status, c("ok", "ok"))
  expect_identical(parsed$path, c("/", "/"))
  expect_identical(parsed$query, c("q=v", NA_character_))
  expect_identical(parsed$fragment, c(NA_character_, "frag"))
  expect_identical(parsed$clean_url[1L], "file:///?q=v")
})

test_that("WHATWG file parser handles reverse solidus file states", {
  cases <- data.frame(
    input = c(
      r"(file:\\//)",
      r"(file:\\\\)",
      r"(file:\\\\?fox)",
      r"(file:\\\\#guppy)",
      r"(file:\\localhost//)",
      r"(file://\/localhost//cat)"
    ),
    path = c("//", "//", "//", "//", "//", "//localhost//cat"),
    query = c(NA_character_, NA_character_, "fox", NA_character_, NA_character_,
              NA_character_),
    fragment = c(NA_character_, NA_character_, NA_character_, "guppy",
                 NA_character_, NA_character_),
    stringsAsFactors = FALSE
  )

  parsed <- safe_parse_urls(
    cases$input, url_standard = "whatwg", query_handling = "keep"
  )

  expect_identical(parsed$parse_status, rep("ok", nrow(cases)))
  expect_true(all(is.na(parsed$host)))
  expect_identical(parsed$path, cases$path)
  expect_identical(parsed$query, cases$query)
  expect_identical(parsed$fragment, cases$fragment)
})

test_that("WHATWG file parser accepts non-local and UTS-mapped hosts", {
  cases <- data.frame(
    input = c(
      "file://spider///",
      "file://example.net/C:/",
      "file://1.2.3.4/C:/",
      "file://[1::8]/C:/",
      "file://a\u00adb/p",
      "file://a%C2%ADb/p",
      paste0(
        "file://loC",
        "\U0001D400\U0001D40B\U0001D407\U0001D428\U0001D42C\U0001D42D",
        "/usr/bin"
      ),
      "file://xn--/p"
    ),
    host = c(
      "spider",
      "example.net",
      "1.2.3.4",
      "[1::8]",
      "ab",
      "ab",
      NA_character_,
      "xn--"
    ),
    path = c("///", "/C:/", "/C:/", "/C:/", "/p", "/p", "/usr/bin", "/p"),
    stringsAsFactors = FALSE
  )

  parsed <- safe_parse_urls(cases$input, url_standard = "whatwg")

  expect_identical(parsed$parse_status, rep("ok", nrow(cases)))
  expect_identical(parsed$host, cases$host)
  expect_identical(parsed$path, cases$path)
})

test_that("WHATWG file parser rejects forbidden decoded file hosts", {
  expect_identical(
    get_parse_status("file://%43%3A", url_standard = "whatwg"),
    "error"
  )
  expect_true(is.na(get_clean_url("file://%43%3A", url_standard = "whatwg")))
})

test_that("web policy suppresses clean URLs for invalid file: rows", {
  # RURL-hnddjptl. `clean_url` renders a hostless row as `scheme://` + path,
  # so a path not beginning with "/" lands in the authority position:
  # "file:C:/W" emitted "file://C:/W" (authority "C:" -- an SMB fetch on
  # Windows), "file:etc/passwd" -> "file://etc/passwd", "file:." -> "file://.".
  # Only the web policy enforces this file-specific restriction.
  offenders <- c("file:C:/W", "file:etc/passwd", "file:.")
  parsed <- safe_parse_urls(offenders, url_standard = "rfc3986",
                            scheme_acceptance = "web")
  expect_identical(parsed$parse_status, rep("error", length(offenders)))
  # An error row has no canonical spelling to emit. This also covers the
  # RFC-normalized empty-path edge: "file:." must not become "file://".
  expect_true(all(is.na(parsed$clean_url)))
  # The path column still reports what was read: the guard suppresses only the
  # reassembled key, it does not discard the parse facts.
  expect_identical(parsed$path, c("C:/W", "etc/passwd", ""))
  # The default whatwg file state reads each as a path with an empty host, so
  # the rows parse and clean_url is their serialization (no authority made).
  w <- safe_parse_urls(offenders)
  expect_identical(w$parse_status, rep("ok", length(offenders)))
  expect_identical(w$clean_url, serialize_url(offenders, standard = "whatwg"))
  expect_identical(w$clean_url,
                   c("file:///C:/W", "file:///etc/passwd", "file:///"))
})

test_that("a colon before any slash in a host-less file: path", {
  # RURL-otfaotzq. WHATWG URL Standard, file state: a code point that is not
  # "/" or "\" sends the input to the path state, which keeps a Windows drive
  # letter as the first segment and reads anything else as an ordinary
  # segment. No host is read, so a colon there is path data. rurl read the
  # colon as an IPv6 host attempt and failed the row before the file state ran.
  u <- c("file:C:/x", "file:C:x", "file:a:/x", "file:ab:cd", "file:1:2")
  want <- c(
    "file:///C:/x", "file:///C:x", "file:///a:/x", "file:///ab:cd",
    "file:///1:2"
  )
  expect_identical(serialize_url(u, standard = "whatwg"), want)
  w <- safe_parse_urls(u, profile = "whatwg")
  expect_identical(w$parse_status, rep("ok", length(u)))
  expect_identical(w$path, c("/C:/x", "/C:x", "/a:/x", "/ab:cd", "/1:2"))
  expect_true(all(is.na(w$host)))
  expect_identical(w$clean_url, want)

  # An authority is still read by the host parser: an invalid IPv6 literal and
  # a host carrying a port (the file host state has no port) still fail.
  expect_identical(
    serialize_url(c("file://[::1x]/", "file://1:2/"), standard = "whatwg"),
    c(NA_character_, NA_character_)
  )

  # The default (and NULL) is whatwg (ADR 0020 D4), so it gives the same.
  expect_identical(safe_parse_urls(u)$clean_url, want)
  # Negative control: `rfc3986` has no file state, and still refuses these
  # rows on the web route.
  parsed <- suppressWarnings(safe_parse_urls(
    u, url_standard = "rfc3986", scheme_acceptance = "web"
  ))
  expect_identical(parsed$parse_status, rep("error", length(u)))
  expect_true(all(is.na(parsed$clean_url)))
  expect_identical(parsed$path, c("C:/x", "C:x", "a:/x", "ab:cd", "1:2"))
  # The RFC 3986 recipe reads each as `path-rootless`, verbatim.
  g <- safe_parse_urls(
    u, url_standard = "rfc3986", scheme_policy = "require",
    scheme_acceptance = "general"
  )
  expect_identical(g$parse_status, rep("ok", length(u)))
  expect_identical(g$clean_url, u)
  expect_identical(serialize_url(u, standard = "rfc3986", form = "source"), u)
})

test_that("the authority guard leaves legitimate hostless file: rows intact", {
  # Companion to RURL-hnddjptl: an absolute path is safe to concatenate, so the
  # guard must not fire on it. Pins the shapes `is_file` exists for.
  expect_identical(
    get_clean_url("file:///etc/passwd", url_standard = "rfc3986"),
    "file:///etc/passwd"
  )
  expect_identical(
    get_clean_url("file:////server/share", url_standard = "rfc3986"),
    "file:////server/share"
  )
  expect_identical(
    get_clean_url("file://server/share/x", url_standard = "rfc3986"),
    "file://server/share/x"
  )
  expect_identical(
    get_clean_url("file:///", url_standard = "rfc3986"), "file:///"
  )
  # WHATWG makes these paths absolute during parsing, so they stay buildable.
  expect_identical(
    get_clean_url("file:C|/W", url_standard = "whatwg"), "file:///C:/W"
  )
  expect_identical(
    get_clean_url("file:etc/passwd", url_standard = "whatwg"),
    "file:///etc/passwd"
  )
})

test_that("separators after an empty file: authority set its path", {
  # RURL-vhuozous. WHATWG URL Standard, file slash state -> file host state:
  # the second "/" or "\" ends the slashes; the file host state ends at the
  # next "/", "\", "?", "#" or end of input with an empty buffer (or
  # "localhost", replaced by the empty string), so the host is empty. The path
  # start state then consumes ONE "/" or "\", and the path state appends the
  # buffer at each later separator and at the end. The separator count after
  # the authority decides the path: none or one gives [""] (`/`), two give
  # ["", ""] (`//`). A backslash spelling reads exactly as its slash twin.
  cases <- data.frame(
    input = c(
      # Pinned WPT rows (inst/bench/wpt-url-cases.json).
      r"(file:\\//)",
      r"(file:\\\\)",
      r"(file:\\\\?fox)",
      r"(file:\\\\#guppy)",
      r"(file:\\localhost//)",
      r"(file://\/localhost//cat)",
      # Their forward-slash twins.
      "file:////",
      "file://localhost//",
      # No backslash, no separator after the empty authority.
      "file://",
      "file:///",
      "file://localhost",
      "file:///?q"
    ),
    serialized = c(
      "file:////",
      "file:////",
      "file:////?fox",
      "file:////#guppy",
      "file:////",
      "file:////localhost//cat",
      "file:////",
      "file:////",
      "file:///",
      "file:///",
      "file:///",
      "file:///?q"
    ),
    path = c(
      "//", "//", "//", "//", "//", "//localhost//cat",
      "//", "//", "/", "/", "/", "/"
    ),
    stringsAsFactors = FALSE
  )

  expect_identical(
    serialize_url(cases$input, standard = "whatwg"), cases$serialized
  )
  parsed <- safe_parse_urls(
    cases$input, url_standard = "whatwg", query_handling = "keep"
  )
  expect_identical(parsed$parse_status, rep("ok", nrow(cases)))
  expect_identical(parsed$path, cases$path)
})

test_that("a backslash before an empty file: authority adds no segment", {
  # RURL-vhuozous. Same states as the block above: none or one separator after
  # the empty authority gives the path [""], so each row is `file:///` like
  # its slash twin (`file://`, `file:///`, `file://localhost/`). rurl gave
  # `file:////` whenever a backslash was rewritten and the path was `/`.
  cases <- data.frame(
    input = c(
      r"(file:\\)",
      r"(file:/\)",
      r"(file:\/)",
      r"(file:\\localhost)",
      # Three: the file host state ends at the third "\" and the path start
      # state consumes it, so the path state sees only the end of input.
      r"(file:\\\)",
      r"(file:\\localhost\)",
      r"(file:\\?q)",
      r"(file:\\\?q)",
      r"(file:\\#f)",
      # The backslash is after the slashes: the separator that ends the host.
      r"(file://localhost\)"
    ),
    serialized = c(
      "file:///",
      "file:///",
      "file:///",
      "file:///",
      "file:///",
      "file:///",
      "file:///?q",
      "file:///?q",
      "file:///#f",
      "file:///"
    ),
    stringsAsFactors = FALSE
  )

  expect_identical(
    serialize_url(cases$input, standard = "whatwg"), cases$serialized
  )
  parsed <- safe_parse_urls(
    cases$input, url_standard = "whatwg", query_handling = "keep"
  )
  expect_identical(parsed$parse_status, rep("ok", nrow(cases)))
  expect_identical(parsed$path, rep("/", nrow(cases)))
  expect_true(all(is.na(parsed$host)))
})
