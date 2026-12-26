# Tests for resolve_url() (RURL-wrfcildb, epic RURL-ehlircjt / parent
# RURL-uyjheruh; PRD v2 §5.6 D6). resolve_url() composes: an RFC 3986 §5.2.2
# base-merge, then the same safe_parse_urls() machinery for host/path/port/query
# normalization and diagnostics.
#
# TWO CLAIMS IN THE ORIGINAL HEADER ARE RETIRED, and both are load-bearing for
# reading the assertions below:
#
#   * "standard-agnostic ... adds NO per-standard behavior of its own" --
#     FALSIFIED by measurement (P2.7 D-B, RURL-fupsemxr). Under
#     `url_standard = "whatwg"` the WHATWG reference-PARSING rules run before
#     the merge; under "rfc3986" it is RFC 3986 section 5.2-5.3; NULL reads
#     as "whatwg", the default (ADR 0020). The scheme production is RFC 3986
#     section 3.1's
#     and ships under both named profiles. See the P2.7 D-B block below.
#   * "The return is the CANONICAL clean_url" -- true only of the DEFAULT
#     `output = "clean"`. `output = "serialized"` (P2.7 D-A) returns
#     serialize_url()'s full standard string, fragment and credentials intact,
#     and requires an explicit `url_standard`.
#
# The default-output caveat still stands as written: clean_url drops
# fragment/userinfo and applies query_handling/port_handling, which is why
# several RFC section 5.4 expectations below differ from a verbatim resolver on
# the query/fragment components only.

base <- "http://a/b/c/d;p?q"

# --- RFC 3986 §5.4.1 normal examples (path merge is the observable part) -----

test_that("RFC 3986 §5.4.1 normal examples resolve their path/authority", {
  # query/fragment are dropped by clean_url canonicalization, so we assert the
  # scheme+host+path portion the merge is responsible for.
  expect_identical(resolve_url("g", base, output = "clean"), "http://a/b/c/g")
  expect_identical(resolve_url("./g", base, output = "clean"), "http://a/b/c/g")
  expect_identical(resolve_url("g/", base, output = "clean"), "http://a/b/c/g/")
  expect_identical(resolve_url("/g", base, output = "clean"), "http://a/g")
  expect_identical(resolve_url("//g", base, output = "clean"), "http://g/")
  expect_identical(resolve_url("g?y", base, output = "clean"), "http://a/b/c/g")
  expect_identical(resolve_url("g#s", base, output = "clean"), "http://a/b/c/g")
  expect_identical(resolve_url(".", base, output = "clean"), "http://a/b/c/")
  expect_identical(resolve_url("./", base, output = "clean"), "http://a/b/c/")
  expect_identical(resolve_url("..", base, output = "clean"), "http://a/b/")
  expect_identical(resolve_url("../", base, output = "clean"), "http://a/b/")
  expect_identical(resolve_url("../g", base, output = "clean"), "http://a/b/g")
  expect_identical(resolve_url("../..", base, output = "clean"), "http://a/")
  expect_identical(resolve_url("../../g", base, output = "clean"), "http://a/g")
})

test_that("empty / fragment-only / query-only references resolve the base", {
  # Empty ref, fragment-only ref, and query-only ref all reduce to the base's
  # resource once the (dropped-by-default) fragment/query are set aside.
  expect_identical(resolve_url("", base, output = "clean"), "http://a/b/c/d;p")
  expect_identical(resolve_url("#s", base,
                               output = "clean"), "http://a/b/c/d;p")
  expect_identical(resolve_url("?y", base,
                               output = "clean"), "http://a/b/c/d;p")
})

test_that("RFC 3986 §5.4.2 abnormal examples clamp excess ..", {
  expect_identical(resolve_url("../../../g", base,
                               output = "clean"), "http://a/g")
  expect_identical(resolve_url("../../../../g", base,
                               output = "clean"), "http://a/g")
  expect_identical(resolve_url("/./g", base, output = "clean"), "http://a/g")
  expect_identical(resolve_url("/../g", base, output = "clean"), "http://a/g")
  # A trailing dot segment resolves to the containing directory.
  expect_identical(resolve_url("g.", base, output = "clean"), "http://a/b/c/g.")
  expect_identical(resolve_url(".g", base, output = "clean"), "http://a/b/c/.g")
  expect_identical(resolve_url("g..", base,
                               output = "clean"), "http://a/b/c/g..")
  expect_identical(resolve_url("./../g", base,
                               output = "clean"), "http://a/b/g")
  expect_identical(resolve_url("./g/.", base,
                               output = "clean"), "http://a/b/c/g/")
  expect_identical(resolve_url("g/./h", base,
                               output = "clean"), "http://a/b/c/g/h")
  expect_identical(resolve_url("g/../h", base,
                               output = "clean"), "http://a/b/c/h")
})

# --- Absolute references ignore the base -------------------------------------

test_that("an absolute reference ignores the base entirely", {
  expect_identical(
    resolve_url("https://x.com/y/z", base,
                output = "clean"), "https://x.com/y/z"
  )
  # Base may even be NA when the reference is absolute.
  expect_identical(
    resolve_url("http://x.com/y", NA_character_,
                output = "clean"), "http://x.com/y"
  )
  # Dot segments in an absolute reference are still resolved.
  expect_identical(
    resolve_url("http://x.com/a/b/../c", "http://a/b",
                output = "clean"), "http://x.com/a/c"
  )
})

test_that("a non-special absolute reference keeps its scheme", {
  expect_identical(resolve_url("g:h", base, output = "clean"), "g:h")
  expect_identical(resolve_url("g:h", base,
                               output = "clean"), get_clean_url("g:h"))
})

# --- Base must be absolute for a relative reference --------------------------

test_that("a relative reference needs an absolute base", {
  expect_true(is.na(resolve_url("g", NA_character_, output = "clean")))
  expect_true(is.na(resolve_url("g", "not-a-url/path", output = "clean")))
  expect_true(is.na(resolve_url("../x", "//host/only", output = "clean")))
})

# --- Query / fragment are canonicalized like clean_url elsewhere -------------

test_that("query follows query_handling; merge is genuinely computed", {
  # With query_handling = "keep" the resolved query becomes observable, proving
  # the query-only and query-bearing merges compute the right query.
  expect_identical(
    resolve_url("?y", base, query_handling = "keep",
                output = "clean"), "http://a/b/c/d;p?y="
  )
  expect_identical(
    resolve_url("g?y", base, query_handling = "keep",
                output = "clean"), "http://a/b/c/g?y="
  )
  # An empty reference inherits the base query.
  expect_identical(
    resolve_url("", base, query_handling = "keep",
                output = "clean"), "http://a/b/c/d;p?q="
  )
  # A reference with its own query does NOT inherit the base query.
  expect_identical(
    resolve_url("g?a=1", "http://a/b/c?q", query_handling = "keep",
                output = "clean"),
    "http://a/b/g?a=1"
  )
})

# --- url_standard pass-through: no divergent behavior of its own -------------

test_that("port rendering flows through safe_parse_urls", {
  expect_identical(
    resolve_url("/p", "http://a:80/b", port_handling = "strip_default",
                url_standard = "whatwg", output = "clean"),
    "http://a/p"
  )
  expect_identical(
    resolve_url("/p", "http://a:80/b", port_handling = "keep",
                url_standard = "whatwg", output = "clean"),
    "http://a:80/p"
  )
  expect_identical(
    resolve_url("/p", "http://a:80/b", port_handling = "keep",
                url_standard = "rfc3986", output = "clean"),
    "http://a:80/p"
  )
  expect_identical(
    resolve_url("/p", "http://a:8080/b", port_handling = "keep",
                url_standard = "whatwg", output = "clean"),
    "http://a:8080/p"
  )
})

test_that("WHATWG backslash-as-slash flows from url_standard", {
  # Backslash recognition is applied by the downstream parser on the resolved
  # absolute URL, governed by url_standard exactly as in safe_parse_url.
  expect_identical(
    resolve_url("g\\h", "http://a/b/c/", url_standard = "whatwg",
                output = "clean"),
    "http://a/b/c/g/h"
  )
  # rfc3986 does NOT map "\" to "/" -- and, since RURL-qrfrvmkg, does not carry
  # the raw byte either: the resolved absolute URL `http://a/b/c/g\h` matches no
  # RFC 3986 production, so the downstream parse rejects it. The default is
  # "whatwg" (ADR 0020), so it maps the backslash.
  expect_true(is.na(
    resolve_url("g\\h", "http://a/b/c/", url_standard = "rfc3986",
                output = "clean")
  ))
  expect_identical(
    resolve_url("g\\h", "http://a/b/c/", output = "clean"),
    "http://a/b/c/g/h"
  )
})

# --- P2.7 D-B: a same-special-scheme reference is RELATIVE under whatwg -------
#
# WHATWG's "special relative or authority state" consumes a scheme equal to the
# base's when that scheme is special and keeps parsing against the base. RFC
# 3986 section 5.2.2 has no such rule -- any scheme makes the reference
# absolute -- so this is the first genuinely standard-divergent behavior in the
# MERGE, and it retires the standard-agnostic claim PRD v2 D6 made. The 274-row
# conformance measurement lives in test-wpt-base-relative.R; these are the
# axis-by-axis assertions.

test_that("whatwg reads the base's own special scheme as relative", {
  wbase <- "http://example.org/foo/bar"
  # The worked example from P2.7 D-B section 3.
  expect_identical(
    resolve_url("http:foo.com", wbase, url_standard = "whatwg",
                output = "serialized"),
    "http://example.org/foo/foo.com"
  )
  # An absolute-path remainder roots against the BASE's authority, not its own.
  expect_identical(
    resolve_url("http:/example.com/", wbase, url_standard = "whatwg",
                output = "serialized"),
    "http://example.org/example.com/"
  )
  # A bare "scheme:" is the empty reference: base path AND base query survive.
  expect_identical(
    resolve_url("http:", wbase, url_standard = "whatwg",
                output = "serialized"),
    "http://example.org/foo/bar"
  )
  # The scheme match is ASCII case-insensitive on both sides.
  expect_identical(
    resolve_url("HTTP:g", "http://example.org/foo/bar",
                url_standard = "whatwg", output = "serialized"),
    "http://example.org/foo/g"
  )
})

test_that("the consumed scheme is not re-read out of the remainder", {
  # `.split_after_scheme()` drops the scheme production deliberately: re-running
  # the full splitter would re-read "C:" / ":" as a scheme of the remainder.
  expect_identical(
    resolve_url("file:C:/", "file://host/", url_standard = "whatwg",
                output = "serialized"),
    "file://host/C:/"
  )
  expect_identical(
    resolve_url("http::@c:29", "http://example.org/foo/bar",
                url_standard = "whatwg", output = "serialized"),
    "http://example.org/foo/:@c:29"
  )
})

test_that("only the base's OWN special scheme is consumed", {
  wbase <- "http://example.org/foo/bar"
  # A DIFFERENT scheme stays absolute even when it is also special ...
  expect_identical(
    resolve_url("https:foo.com", wbase, url_standard = "whatwg",
                output = "serialized"),
    "https://foo.com/"
  )
  # ... and so does a matching scheme that is not special. `ftps` is rurl's own
  # addition and is NOT a WHATWG special scheme, so the rule must not fire.
  expect_identical(
    resolve_url("ftps:foo.com", "ftps://example.org/foo/bar",
                url_standard = "whatwg", output = "serialized"),
    "ftps:foo.com"
  )
})

test_that("file:// keeps its own two-slash authority entry", {
  # The five non-file special schemes reach "special authority ignore slashes"
  # and skip a run of any length; `file` has its own state machine that
  # consumes exactly two, so a third slash is an EMPTY host plus a path.
  expect_identical(
    resolve_url("file:///foo/bar.txt", "file:///tmp/mock/path",
                url_standard = "whatwg", output = "serialized"),
    "file:///foo/bar.txt"
  )
  expect_identical(
    resolve_url("http:///example.com/p", "http://example.org/foo/bar",
                url_standard = "whatwg", output = "serialized"),
    "http://example.com/p"
  )
})

test_that("rfc3986 keeps the same-scheme reference ABSOLUTE", {
  wbase <- "http://example.org/foo/bar"
  # The other half of the axis: under rfc3986 the reference is absolute and the
  # base is irrelevant, which is RFC 3986 section 5.2.2's first branch.
  expect_identical(
    resolve_url("http:foo.com", wbase, url_standard = "rfc3986",
                output = "serialized"),
    "http:foo.com"
  )
  # The clean surface also agrees with a direct parse of the rootless path.
  expect_identical(
    resolve_url("http:foo.com", wbase, url_standard = "rfc3986",
                output = "clean"),
    get_clean_url("http:foo.com", url_standard = "rfc3986")
  )
  # ... and the raw merge itself, one layer below the serializer.
  expect_identical(
    rurl:::.resolve_raw_vec("http:foo.com", wbase, "rfc3986"),
    "http:foo.com"
  )
  expect_identical(
    rurl:::.resolve_raw_vec("http:foo.com", wbase, "whatwg"),
    "http://example.org/foo/foo.com"
  )
})

test_that("the default and NULL read the base's own special scheme as whatwg", {
  # ADR 0020 D3/D4: the default is "whatwg" and NULL reads as "whatwg", so the
  # same-special-scheme rule applies without naming the selector.
  wbase <- "http://example.org/foo/bar"
  # The internal's default argument is the whatwg path too.
  expect_identical(
    rurl:::.resolve_raw_vec("http:foo.com", wbase),
    "http://example.org/foo/foo.com"
  )
  expect_identical(
    resolve_url("http:foo.com", wbase,
                output = "clean"), "http://example.org/foo/foo.com"
  )
  expect_identical(
    resolve_url("http:foo.com", wbase, url_standard = NULL, output = "clean"),
    "http://example.org/foo/foo.com"
  )
  expect_identical(
    resolve_url("file:test", "file:///tmp/mock/path",
                output = "clean"), "file:///tmp/mock/test"
  )
  expect_identical(
    resolve_url("http:foo.com", wbase, url_standard = "whatwg",
                output = "clean"),
    "http://example.org/foo/foo.com"
  )
  expect_identical(
    resolve_url("file:test", "file:///tmp/mock/path", url_standard = "whatwg",
                output = "clean"),
    "file:///tmp/mock/test"
  )
})

# --- P2.7 D-B: reference PREPROCESSING under whatwg (RURL-fupsemxr T2.4) ------
#
# Two more rules WHATWG applies while parsing the REFERENCE that RFC 3986
# section 5 has no equivalent for, both reachable through the "whatwg" selector
# only. The 274-row conformance measurement lives in test-wpt-base-relative.R;
# these are the axis-by-axis assertions.

test_that("under a special base a leading backslash is a slash", {
  wbase <- "http://example.org/foo/bar"
  # WHATWG "relative slash state": one leading `\` roots the path exactly as
  # `/` does -- it does NOT merge against the base path as a normal byte would.
  expect_identical(
    resolve_url("\\x", wbase, url_standard = "whatwg", output = "serialized"),
    "http://example.org/x"
  )
  # And it is the state, not a blanket byte rewrite: a `\` that is not in the
  # leading run stays a path byte here and is recognized downstream instead.
  expect_identical(
    resolve_url("\\?q", wbase, url_standard = "whatwg", output = "serialized"),
    "http://example.org/?q"
  )
  expect_identical(
    resolve_url("\\#f", wbase, url_standard = "whatwg", output = "serialized"),
    "http://example.org/#f"
  )
})

test_that("a leading run of slash-or-backslash introduces an authority", {
  wbase <- "http://example.org/foo/bar"
  # A SECOND slash-or-backslash enters the authority, and for the five
  # non-`file` special schemes "special authority ignore slashes" then skips the
  # whole run: these two references differ only in which byte was typed.
  expect_identical(
    resolve_url("\\\\x\\hello", wbase, url_standard = "whatwg",
                output = "serialized"),
    "http://x/hello"
  )
  expect_identical(
    resolve_url("/\\/\\//example.org/../path", "http://example.org/",
                url_standard = "whatwg", output = "serialized"),
    "http://example.org/path"
  )
  expect_identical(
    resolve_url("///example.org/../path", "http://example.org/",
                url_standard = "whatwg", output = "serialized"),
    "http://example.org/path"
  )
  # `file` consumes exactly TWO (its own file-slash chain), so a third slash is
  # an EMPTY host plus a path -- the same asymmetry `file:` references have.
  expect_identical(
    resolve_url("/\\server/file", "file:///tmp/mock/path",
                url_standard = "whatwg", output = "serialized"),
    "file://server/file"
  )
  expect_identical(
    resolve_url("///foo/bar", "file:///tmp/mock/path",
                url_standard = "whatwg", output = "serialized"),
    "file:///foo/bar"
  )
})

test_that("a NON-special base gets neither rule", {
  # Every rule here is a state WHATWG reaches only from a special scheme, so a
  # non-special base keeps RFC 3986's reading even under the whatwg selector.
  expect_identical(
    rurl:::.resolve_raw_vec("\\x", "non-spec://h/p", "whatwg"),
    "non-spec://h/\\x"
  )
  expect_identical(
    rurl:::.resolve_raw_vec("///a/b", "non-spec://h/p", "whatwg"),
    "non-spec:///a/b"
  )
})

test_that("whatwg strips C0-or-space from the reference before reading it", {
  wbase <- "http://example.org/foo/bar"
  # Step 1a: a leading/trailing C0-control-or-SPACE run is removed, so this
  # resolves exactly as the unpadded reference does.
  expect_identical(
    resolve_url("  foo.com  ", wbase, url_standard = "whatwg",
                output = "serialized"),
    "http://example.org/foo/foo.com"
  )
  # Step 1b: every ASCII tab/LF/CR, anywhere in the reference.
  expect_identical(
    resolve_url("\tg\nh\r", wbase, url_standard = "whatwg",
                output = "serialized"),
    "http://example.org/foo/gh"
  )
  # A reference that strips to EMPTY is the empty reference -- base minus its
  # fragment (RFC 3986 section 5.2.2), not a merge of the whitespace.
  expect_identical(
    resolve_url("   \t", wbase, url_standard = "whatwg",
                output = "serialized"),
    "http://example.org/foo/bar"
  )
  expect_identical(
    resolve_url("   \t", "http://example.org/foo/bar?q#old",
                url_standard = "whatwg", output = "serialized"),
    "http://example.org/foo/bar?q"
  )
  # The strip happens BEFORE the scheme is read, so a padded `:` is not one.
  expect_identical(
    resolve_url("\t   :foo.com   \n", wbase, url_standard = "whatwg",
                output = "serialized"),
    "http://example.org/foo/:foo.com"
  )
})

test_that("rfc3986 is unaffected by BOTH new rules", {
  # P2.7 D-C. Asserted on the raw merge, which is the locus of the
  # change: `\` stays an ordinary path byte, `//` is the whole authority
  # production, and no byte is stripped from the reference.
  wbase <- "http://example.org/foo/bar"
  frozen <- list(
    c("\\x", "http://example.org/foo/\\x"),
    c("\\\\x\\hello", "http://example.org/foo/\\\\x\\hello"),
    c("///example.org/../path", "http:///path"),
    c("  foo.com  ", "http://example.org/foo/  foo.com  "),
    c("   \t", "http://example.org/foo/   \t")
  )
  for (case in frozen) {
    expect_identical(
      rurl:::.resolve_raw_vec(case[[1L]], wbase, "rfc3986"), case[[2L]]
    )
  }
  # The default (and NULL) is "whatwg" (ADR 0020), so both rules fire there.
  expect_identical(resolve_url("  foo.com  ", wbase, output = "clean"),
                   "http://example.org/foo/foo.com")
  expect_identical(resolve_url("\\x", wbase,
                               output = "clean"), "http://example.org/x")
  expect_identical(resolve_url("\\x", wbase, url_standard = NULL,
                               output = "clean"),
                   "http://example.org/x")
})

# --- the scheme production (RURL-fupsemxr T2.4b) -----------------------------
#
# Unlike every other rule in this section, this one is NOT WHATWG-only. The
# production `ALPHA *( ALPHA / DIGIT / "+" / "-" / "." )` is RFC 3986 section
# 3.1's own scheme grammar, and byte-identical to WHATWG's scheme-start/scheme
# states -- the two standards do not disagree. What the resolver had been
# reading is Appendix B's *non-validating* `[^:/?#]+`, which the RFC itself
# describes as deliberately permissive. So the fix ships on BOTH standards;
# the frozen `url_standard = NULL` profile that kept the loose group was
# retired by ADR 0020, and NULL now reads as "whatwg".

test_that("a colon in a relative path's first segment is not a scheme", {
  wbase <- "http://example.org/foo/bar"
  fbase <- "file:///some/dir/bar.html"
  # Neither "10.0.0.7" nor "[61" can be a scheme, so both references are
  # relative and must merge against the base. Under Appendix B's group each was
  # read as absolute and the base was discarded entirely. Both are upstream WPT
  # rows (test-wpt-base-relative.R, ex-WPT_REL_SCHEME_PRODUCTION) and these are
  # upstream's own `href`s.
  for (std in c("rfc3986", "whatwg")) {
    expect_identical(
      rurl:::.resolve_raw_vec("[61:24:74]:98", wbase, std),
      "http://example.org/foo/[61:24:74]:98"
    )
    expect_identical(
      rurl:::.resolve_raw_vec("10.0.0.7:8080/foo.html", fbase, std),
      "file:///some/dir/10.0.0.7:8080/foo.html"
    )
  }
  # A first segment that is a syntactically VALID scheme still makes the
  # reference absolute -- the production was tightened, not removed.
  for (std in c("rfc3986", "whatwg")) {
    expect_identical(
      rurl:::.resolve_raw_vec("a+b-c.d:x", wbase, std), "a+b-c.d:x"
    )
    expect_identical(rurl:::.resolve_raw_vec("A1:x", wbase, std), "A1:x")
  }
})

test_that("the tightened production is exactly the RFC 3986 §3.1 grammar", {
  # Each spelling below fails the production for one reason, so each is a
  # relative path: a leading DIGIT, a leading `+`/`-`/`.`, an out-of-class byte
  # (`_`, SPACE, `!`, `%`, non-ASCII). A single case would not distinguish
  # "ALPHA-first" from "ASCII-only" from "no punctuation".
  wbase <- "http://example.org/foo/bar"
  not_schemes <- c(
    "1foo:bar", "9:00/am", "-x:y", "+x:y", ".x:y", "_foo:bar", "fo o:bar",
    "foo!:bar", "f%6fo:bar", "\u00e9:bar"
  )
  for (ref in not_schemes) {
    for (std in c("rfc3986", "whatwg")) {
      expect_identical(
        rurl:::.resolve_raw_vec(ref, wbase, std),
        paste0("http://example.org/foo/", ref)
      )
    }
  }
})

test_that("a re-routed reference keeps its colon-bearing first segment", {
  # Regression guard for the re-route this fix causes, not for the fix itself.
  # Tightening the production moves these references OUT of the absolute branch
  # and INTO `.split_after_scheme()` (scheme-less reference, special base) --
  # whose leading strip used to be Appendix B's group too. Left loose, that
  # strip would eat `10.0.0.7:` off a path it is supposed to leave alone and
  # yield "file:///some/dir/8080/foo.html". The path must survive whole.
  expect_identical(
    rurl:::.resolve_raw_vec(
      "10.0.0.7:8080/foo.html", "file:///some/dir/bar.html", "whatwg"
    ),
    "file:///some/dir/10.0.0.7:8080/foo.html"
  )
  expect_identical(
    resolve_url("10.0.0.7:8080/foo.html", "file:///some/dir/bar.html",
                url_standard = "whatwg", output = "serialized"),
    "file:///some/dir/10.0.0.7:8080/foo.html"
  )
})

test_that("the BASE is read with the same production as the reference", {
  # "10.0.0.7:8080/dir/x" is not an absolute URL: its "scheme" exists only under
  # Appendix B's group. A base that is not absolute cannot resolve a relative
  # reference, so the answer is NA -- the same production, applied at the same
  # seam, for both operands.
  loose_base <- "10.0.0.7:8080/dir/x"
  expect_true(is.na(rurl:::.resolve_raw_vec("g", loose_base, "rfc3986")))
  expect_true(is.na(rurl:::.resolve_raw_vec("g", loose_base, "whatwg")))
  # ... and so does the default, which is "whatwg" (ADR 0020).
  expect_true(is.na(rurl:::.resolve_raw_vec("g", loose_base)))
})

test_that("the default reads the real production, as both standards do", {
  # ADR 0020 retired the frozen NULL profile that kept Appendix B's loose
  # group; the default and NULL are "whatwg".
  wbase <- "http://example.org/foo/bar"
  fbase <- "file:///some/dir/bar.html"
  for (ref in c("[61:24:74]:98", "1foo:bar", "_foo:bar", "9:00/am", "-x:y",
                "fo o:bar")) {
    expect_identical(rurl:::.resolve_raw_vec(ref, wbase),
                     paste0("http://example.org/foo/", ref))
  }
  expect_identical(
    resolve_url("10.0.0.7:8080/foo.html", fbase, output = "serialized"),
    "file:///some/dir/10.0.0.7:8080/foo.html"
  )
  expect_identical(
    resolve_url("10.0.0.7:8080/foo.html", fbase, url_standard = NULL,
                output = "serialized"),
    "file:///some/dir/10.0.0.7:8080/foo.html"
  )
  # Both standards read the reference as scheme-less. whatwg resolves it as a
  # path.
  expect_identical(
    resolve_url("10.0.0.7:8080/foo.html", fbase, url_standard = "whatwg",
                output = "serialized"),
    "file:///some/dir/10.0.0.7:8080/foo.html"
  )
  # rfc3986 refuses it: section 4.2 bars a first segment holding a colon from
  # a relative-path reference (`path-noscheme` = `segment-nz-nc ...`), so it
  # is no RFC 3986 URI-reference (section 4.1) and the row is NA. Its
  # dot-segment spelling is one, and resolves (RURL-pntbujzc).
  expect_identical(
    resolve_url("10.0.0.7:8080/foo.html", fbase, url_standard = "rfc3986",
                output = "serialized"),
    NA_character_
  )
  expect_identical(
    resolve_url("./10.0.0.7:8080/foo.html", fbase, url_standard = "rfc3986",
                output = "serialized"),
    "file:///some/dir/10.0.0.7:8080/foo.html"
  )
})

test_that("resolved output equals a direct parse of the resolved URL", {
  # The composition contract: resolving then reading clean_url is identical to
  # parsing the RFC-recomposed URL directly, for every governed axis.
  expect_identical(
    resolve_url("../g?x=1", base, query_handling = "keep",
                url_standard = "rfc3986", output = "clean"),
    get_clean_url("http://a/b/g?x=1", query_handling = "keep",
                  url_standard = "rfc3986")
  )
})

# --- url_standard conflict check across the `...` seam -----------------------

test_that("a governed knob conflicting with url_standard errors", {
  expect_error(
    resolve_url("g", base, url_standard = "whatwg", case_handling = "keep",
                output = "clean"),
    "governs `case_handling`"
  )
  # D4a (ADR 0020): under whatwg "upper" shapes clean_url only.
  expect_identical(
    resolve_url("g", base, url_standard = "whatwg", case_handling = "upper",
                output = "clean"),
    "HTTP://A/B/C/G"
  )
  expect_error(
    resolve_url("g", base, url_standard = "rfc3986",
                path_normalization = "collapse_slashes", output = "clean"),
    "governs `path_normalization`"
  )
  # The value the profile would pick is accepted.
  expect_identical(
    resolve_url("g", base, url_standard = "rfc3986",
                path_normalization = "dot_segments", output = "clean"),
    "http://a/b/c/g"
  )
})

# --- Vectorization, recycling, and NA handling -------------------------------

test_that("resolve_url() is vectorized and recycles the base", {
  expect_identical(
    resolve_url(c("g", "../h", "/i", "//j/k"), "http://a/b/c/",
                output = "clean"),
    c("http://a/b/c/g", "http://a/b/h", "http://a/i", "http://j/k")
  )
  # A vector of bases, recycled against a scalar reference.
  expect_identical(
    resolve_url("g", c("http://a/b/", "http://x/y/"), output = "clean"),
    c("http://a/b/g", "http://x/y/g")
  )
})

test_that("NA and empty inputs propagate to NA / empty output", {
  expect_identical(
    resolve_url(c("g", NA_character_), "http://a/b/c/", output = "clean"),
    c("http://a/b/c/g", NA_character_)
  )
  expect_identical(
    resolve_url(character(0), "http://a/b/", output = "clean"), character(0)
  )
})

# --- output = "serialized": the standards surface (P2.7 D-A) -----------------
#
# `clean_url` (surface c) is intentionally lossy and is barred from carrying a
# conformance claim; `serialize_url()` (surface b) is the standards surface.
# `output = "serialized"` routes the RESOLVED ABSOLUTE STRING to the latter, so
# RFC 3986 §5.4's own expectations are reproducible verbatim -- which they are
# not on the clean surface, where the query and fragment are dropped. It is the
# default since rurl 4.0.0 (#105).

test_that("RFC 3986 §5.4 query/fragment cases are exact under serialized", {
  # The three cases the clean surface cannot express. RFC 3986 §5.4.1 gives
  # "?y" -> http://a/b/c/d;p?y, "#s" -> http://a/b/c/d;p?q#s, and the empty
  # reference -> http://a/b/c/d;p?q.
  expect_identical(
    resolve_url("?y", base, url_standard = "rfc3986", output = "serialized"),
    "http://a/b/c/d;p?y"
  )
  expect_identical(
    resolve_url("#s", base, url_standard = "rfc3986", output = "serialized"),
    "http://a/b/c/d;p?q#s"
  )
  expect_identical(
    resolve_url("", base, url_standard = "rfc3986", output = "serialized"),
    "http://a/b/c/d;p?q"
  )
  # The same three under whatwg: this trio is merge-only, so both standards
  # serialize it identically.
  expect_identical(
    resolve_url(c("?y", "#s", ""), base, url_standard = "whatwg",
                output = "serialized"),
    c("http://a/b/c/d;p?y", "http://a/b/c/d;p?q#s", "http://a/b/c/d;p?q")
  )
})

test_that("output = \"serialized\" serializes the default and NULL as whatwg", {
  # ADR 0020 D4: NULL means "whatwg", so there is always a standard to
  # serialize to.
  expect_identical(
    resolve_url("g", base, url_standard = "whatwg", output = "serialized"),
    "http://a/b/c/g"
  )
  expect_identical(resolve_url("g", base, output = "serialized"),
                   "http://a/b/c/g")
  expect_identical(
    resolve_url("g", base, url_standard = NULL, output = "serialized"),
    "http://a/b/c/g"
  )
})

test_that("a presentation dial cannot be silently discarded by serialized", {
  # serialize_url() takes NO presentation arguments, so a `...` dial provably
  # cannot apply; accepting and dropping it would misreport the return.
  expect_error(
    resolve_url("g", base, url_standard = "whatwg", output = "serialized",
                port_handling = "keep"),
    "takes no option to clean it: `port_handling`"
  )
  expect_error(
    resolve_url("g", base, url_standard = "rfc3986", output = "serialized",
                query_handling = "keep"),
    "takes no option to clean it: `query_handling`"
  )
  # The same dial is honored on the clean surface, which is what makes the
  # error above a refusal rather than a limitation.
  expect_identical(
    resolve_url("g?a=1", base, url_standard = "rfc3986",
                query_handling = "keep", output = "clean"),
    "http://a/b/c/g?a=1"
  )
})

test_that("form passes through for rfc3986 and is inert for whatwg", {
  # Source-preserving keeps the %7E triplet and the source case of the host
  # AND of the scheme the base contributes (§5.2.2 `T.scheme = Base.scheme`;
  # the fold is §6.2.2.1's, so `normalized`'s -- RUL-007, RURL-gkmwqpos);
  # normalized applies RFC 3986 §6.2.2/§6.2.3 (case, unreserved decoding,
  # default-port elision).
  expect_identical(
    resolve_url("%7Euser/x", "HTTP://Example.COM:80/b/",
                url_standard = "rfc3986", output = "serialized"),
    "HTTP://Example.COM:80/b/%7Euser/x"
  )
  expect_identical(
    resolve_url("%7Euser/x", "HTTP://Example.COM:80/b/",
                url_standard = "rfc3986", output = "serialized",
                form = "normalized"),
    "http://example.com/b/~user/x"
  )
  # The default is "source".
  expect_identical(
    resolve_url("%7Euser/x", "HTTP://Example.COM:80/b/",
                url_standard = "rfc3986", output = "serialized",
                form = "source"),
    resolve_url("%7Euser/x", "HTTP://Example.COM:80/b/",
                url_standard = "rfc3986", output = "serialized")
  )
  # whatwg has a single spec-defined serializer form, so `form` is inert --
  # exactly serialize_url()'s own contract.
  expect_identical(
    resolve_url("%7Euser/x", "HTTP://Example.COM:80/b/",
                url_standard = "whatwg", output = "serialized",
                form = "source"),
    resolve_url("%7Euser/x", "HTTP://Example.COM:80/b/",
                url_standard = "whatwg", output = "serialized",
                form = "normalized")
  )
})

test_that("serialized keeps the fragment and credentials clean_url drops", {
  # ONE input, both surfaces, side by side: this is the whole observable
  # difference between surface (b) and surface (c).
  cred_base <- "http://u:pw@example.com/a?q=1"
  expect_identical(
    resolve_url("#frag", cred_base, url_standard = "whatwg",
                output = "serialized"),
    "http://u:pw@example.com/a?q=1#frag"
  )
  expect_identical(
    resolve_url("#frag", cred_base, output = "clean"),
    "http://example.com/a"
  )
})

test_that("serialized is vectorized, recycles, and propagates NA", {
  expect_identical(
    resolve_url(c("g", "../h", "/i", "//j/k"), "http://a/b/c/",
                url_standard = "whatwg", output = "serialized"),
    c("http://a/b/c/g", "http://a/b/h", "http://a/i", "http://j/k")
  )
  # Scalar reference recycled against a vector of bases.
  expect_identical(
    resolve_url("g", c("http://a/b/", "http://x/y/"),
                url_standard = "rfc3986", output = "serialized"),
    c("http://a/b/g", "http://x/y/g")
  )
  # NA reference, and a relative reference with no absolute base, both NA.
  expect_identical(
    resolve_url(c("g", NA_character_, "../x"),
                c("http://a/b/c/", "http://a/b/c/", "//host/only"),
                url_standard = "whatwg", output = "serialized"),
    c("http://a/b/c/g", NA_character_, NA_character_)
  )
  expect_identical(
    resolve_url(character(0), "http://a/b/", url_standard = "whatwg",
                output = "serialized"),
    character(0)
  )
  # Names are not data on this surface either (RURL-vhdsqaln).
  expect_null(names(
    resolve_url(c(a = "/p", b = "q.html"), "http://example.com/base/",
                url_standard = "whatwg", output = "serialized")
  ))
})

test_that("the clean output takes options, and `form` changes nothing there", {
  refs <- c("g", "./g", "g/", "/g", "//g", "g?y", "g#s", ".", "..", "../g", "")
  # `form` is inert on the clean surface.
  expect_identical(
    resolve_url(refs, base, output = "clean"),
    resolve_url(refs, base, form = "normalized", output = "clean")
  )
  expect_identical(
    resolve_url("/p", "http://a:80/b", port_handling = "keep",
                url_standard = "whatwg", output = "clean"),
    "http://a:80/p"
  )
})

test_that("the default reads as whatwg on both output surfaces", {
  # ADR 0020 D3/D4: the default and NULL are "whatwg", clean and serialized.
  expect_identical(resolve_url("g\\h", "http://a/b/c/"), "http://a/b/c/g/h")
  expect_identical(
    resolve_url("g\\h", "http://a/b/c/", output = "clean"),
    "http://a/b/c/g/h"
  )
  expect_identical(
    resolve_url("g\\h", "http://a/b/c/", output = "serialized"),
    resolve_url("g\\h", "http://a/b/c/", url_standard = "whatwg",
                output = "serialized")
  )
})

test_that("an invalid output value is rejected by match.arg", {
  expect_error(resolve_url("g", base, output = "raw"))
})

# --- IDN / host model pass-through -------------------------------------------

test_that("host encoding and IDN handling flow through to the resolved host", {
  # host_encoding governs the resolved host spelling as in safe_parse_url.
  expect_identical(
    resolve_url("/p", "http://münchen.de/x", host_encoding = "idna",
                output = "clean"),
    get_clean_url("http://münchen.de/p", host_encoding = "idna")
  )
  expect_identical(
    resolve_url("/p", "http://münchen.de/x", host_encoding = "unicode",
                output = "clean"),
    get_clean_url("http://münchen.de/p", host_encoding = "unicode")
  )
})

# --- RURL-bedensww: the `/.` guard at the recomposition seam -----------------

test_that("a resolved path whose first segment is empty keeps its `/.` guard", {
  # RFC 3986 section 5.2.4 merges `/..//path` against `non-spec:/p` to the
  # path `//path`, and section 3.3 forbids writing that after no authority: it
  # re-reads as the authority `path`. WHATWG's serializer emits `/.` for the
  # same shape (test-wpt-full-suite.R). Under whatwg the resolver only merges,
  # and the parse of the merged string removes the dots (#79).
  refs <- c("/.//path", "/..//path", "..//path", "a/..//path")
  for (std in c("whatwg", "rfc3986")) {
    for (ref in refs) {
      expect_identical(
        resolve_url(ref, "non-spec:/p", std, "serialized"), "non-spec:/.//path",
        label = paste(std, ref)
      )
    }
    expect_identical(
      resolve_url("path", "non-spec:/..//p", std, "serialized"),
      "non-spec:/.//path"
    )
    # An absolute reference recomposes through the same seam under rfc3986.
    # Under whatwg its path reaches the re-parse as written (RURL-rdkewxlx),
    # and the serializer emits the same guard.
    expect_identical(
      rurl:::.resolve_raw_vec("non-spec:/..//x", "http://a/b", std),
      if (std == "rfc3986") "non-spec:/.//x" else "non-spec:/..//x"
    )
    expect_identical(
      resolve_url("non-spec:/..//x", "http://a/b", url_standard = std,
                  output = "serialized"),
      "non-spec:/.//x"
    )
    # The guarded string round-trips through the standard's own serializer.
    expect_identical(
      resolve_url("/..//path", "non-spec:/p", url_standard = std,
                  output = "serialized"),
      "non-spec:/.//path"
    )
  }
  # Only a path that BEGINS with `//` and has no authority is guarded.
  expect_identical(
    rurl:::.resolve_raw_vec("//h//x", "non-spec:/p", "whatwg"),
    "non-spec://h//x"
  )
  expect_identical(
    rurl:::.resolve_raw_vec("/a//x", "non-spec:/p", "whatwg"), "non-spec:/a//x"
  )
})

test_that("the default recomposes the guarded string", {
  # The frozen NULL selector's unguarded recomposition was retired with it
  # (ADR 0020); the default and NULL are "whatwg".
  for (ref in c("/.//path", "/..//path", "..//path", "a/..//path")) {
    expect_identical(
      resolve_url(ref, "non-spec:/p", url_standard = NULL,
                  output = "serialized"),
      "non-spec:/.//path"
    )
  }
})

# --- RURL-ufsltsit: WHATWG `file:` drive-letter rules in resolution ----------

test_that("WHATWG file state rules apply to a drive letter in the reference", {
  # Each row is a WPT base-relative row (tests/testthat/fixtures/
  # wpt-url-base-relative.json), scored exactly as that instrument scores it.
  whatwg <- function(ref, base) {
    serialize_url(rurl:::.resolve_raw_vec(ref, base, "whatwg"),
                  standard = "whatwg")
  }
  # "file state": a remainder that STARTS with a drive letter empties the base
  # path instead of shortening it, and "path state" normalizes `|` to `:`.
  expect_identical(whatwg("C|/foo/bar", "file:///tmp/mock/path"),
                   "file:///C:/foo/bar")
  expect_identical(whatwg("C|", "file://host/dir/file"), "file://host/C:")
  expect_identical(whatwg("C|", "file://host/D:/dir1/dir2/file"),
                   "file://host/C:")
  expect_identical(whatwg("C|#", "file://host/dir/file"), "file://host/C:#")
  expect_identical(whatwg("C|?", "file://host/dir/file"), "file://host/C:?")
  expect_identical(whatwg("C|/", "file://host/dir/file"), "file://host/C:/")
  expect_identical(whatwg("C|\\", "file://host/dir/file"), "file://host/C:/")
  # ...through the consumed-scheme entry as well.
  expect_identical(whatwg("file:c:\\foo\\bar.html", "file:///tmp/mock/path"),
                   "file:///c:/foo/bar.html")
  expect_identical(
    whatwg("  File:c|////foo\\bar.html", "file:///tmp/mock/path"),
    "file:///c:////foo/bar.html"
  )
  # "shorten a URL's path": `..` never removes a lone normalized drive letter.
  expect_identical(whatwg("..", "file:///C:/"), "file:///C:/")
  expect_identical(whatwg("..", "file://x/C:/"), "file://x/C:/")
  expect_identical(whatwg("../..", "file:///C:/a/b"), "file:///C:/")
  # ...and the base path `/C:` (size 1) is not shortened before the merge.
  expect_identical(whatwg("foo", "file:///C:"), "file:///C:/foo")
  # "file slash state": a rooted reference inherits the base's drive letter
  # unless it carries its own.
  expect_identical(whatwg("/", "file:///C:/a/b"), "file:///C:/")
  expect_identical(whatwg("/", "file://h/C:/a/b"), "file://h/C:/")
  expect_identical(whatwg("/x", "file:///C:/a/b"), "file:///C:/x")
  expect_identical(whatwg("/D|/x", "file:///C:/a/b"), "file:///D:/x")
  expect_identical(whatwg("/x", "file:///a/b"), "file:///x")
  # "file host state" (absolute parser): a drive-letter authority is an empty
  # host plus a path segment, so `//d:` resolves through it.
  expect_identical(whatwg("//d:", "file:///C:/a/b"), "file:///d:")
  expect_identical(whatwg("//d:/..", "file:///C:/a/b"), "file:///d:/")
  expect_identical(whatwg("//C:/", "file://host/"), "file:///C:/")
  expect_identical(whatwg("file://C:/", "file://host/"), "file:///C:/")
  # The rules are the `file:` chain's and nothing else's: an `http:` base with
  # the same references merges per RFC 3986 section 5.2.
  expect_identical(whatwg("C|/foo", "http://h/a/b"), "http://h/a/C|/foo")
  expect_identical(whatwg("..", "http://h/C:/"), "http://h/")
})

test_that("the file: drive-letter rules are unreachable from rfc3986", {
  # RFC 3986 section 5 has no drive-letter concept, so it keeps the plain
  # section 5.2 merge.
  frozen <- list(
    list("C|/foo/bar", "file:///tmp/mock/path", "file:///tmp/mock/C|/foo/bar"),
    list("..", "file:///C:/", "file:///"),
    list("/", "file:///C:/a/b", "file:///"),
    list("C|", "file://host/dir/file", "file://host/dir/C|"),
    list("foo", "file:///C:", "file:///foo"),
    list("//d:", "file:///C:/a/b", "file://d:")
  )
  for (case in frozen) {
    expect_identical(
      rurl:::.resolve_raw_vec(case[[1L]], case[[2L]], "rfc3986"), case[[3L]],
      label = paste(case[[1L]], case[[2L]], "rfc3986")
    )
  }
})

# --- RURL-dglgcwit: a U+FEFF that starts a path segment in a file: result ----

test_that("whatwg file: dot removal keeps a segment-leading U+FEFF", {
  # The WHATWG URL Standard's "path state" removes only `.` and `..`
  # segments; a segment that starts with U+FEFF is an ordinary segment. The
  # `http:` and U+200B twins of each `file:` row sit beside it.
  whatwg <- function(ref, base) {
    resolve_url(ref, base, url_standard = "whatwg", output = "clean")
  }
  expect_identical(whatwg("/\ufeffa/./b", "file:///x"), "file:///\ufeffa/b")
  expect_identical(whatwg("/\ufeffa/./b", "http://h/x"), "http://h/\ufeffa/b")
  expect_identical(whatwg("/\u200ba/./b", "file:///x"), "file:///\u200ba/b")
  expect_identical(whatwg("/\u00e9a/./b", "file:///x"), "file:///\u00e9a/b")

  expect_identical(whatwg("\ufeffa/./b", "file:///"), "file:///\ufeffa/b")
  expect_identical(whatwg("\ufeffa/./b", "http://h/"), "http://h/\ufeffa/b")
  expect_identical(whatwg("\u200ba/./b", "file:///"), "file:///\u200ba/b")

  expect_identical(whatwg("/\ufeffa/b/../c", "file:///x"), "file:///\ufeffa/c")
  expect_identical(whatwg("/\ufeffa/b/../c", "http://h/x"),
                   "http://h/\ufeffa/c")
  expect_identical(whatwg("/\u200ba/b/../c", "file:///x"), "file:///\u200ba/c")

  # A segment that is only the mark.
  expect_identical(whatwg("/\ufeff/./b", "file:///x"), "file:///\ufeff/b")
  expect_identical(whatwg("/\ufeff/./b", "http://h/x"), "http://h/\ufeff/b")
  expect_identical(whatwg("/\u200b/./b", "file:///x"), "file:///\u200b/b")
  expect_identical(whatwg("\ufeff", "file:///x"), "file:///\ufeff")
  expect_identical(whatwg("\ufeff", "http://h/x"), "http://h/\ufeff")
  expect_identical(whatwg("\u200b", "file:///x"), "file:///\u200b")

  # The mark starting a NON-first segment, or after an inherited drive letter,
  # is not at the start of the split input and already survives.
  expect_identical(whatwg("/x/\ufeffa/./b", "file:///x"), "file:///x/\ufeffa/b")
  expect_identical(whatwg("/x/\ufeff", "file:///x"), "file:///x/\ufeff")
  expect_identical(whatwg("/\ufeffa/./b", "file:///C:/x"),
                   "file:///C:/\ufeffa/b")
  expect_identical(whatwg("\ufeffa/./b", "file:///C:/x"),
                   "file:///C:/\ufeffa/b")

  # The serialized form is the WHATWG href (`new URL(ref, base).href` in
  # Node 26), byte for byte.
  expect_identical(
    resolve_url("/\ufeffa/./b", "file:///x", url_standard = "whatwg",
                output = "serialized"),
    "file:///%EF%BB%BFa/b"
  )
  expect_identical(
    resolve_url("\ufeff", "file:///x", url_standard = "whatwg",
                output = "serialized"),
    "file:///%EF%BB%BF"
  )
  expect_identical(
    resolve_url("/\ufeffa/./b", "http://h/x", url_standard = "whatwg",
                output = "serialized"),
    "http://h/%EF%BB%BFa/b"
  )
  # A BASE whose first segment starts with the mark goes through the same
  # walk: it was `file:///x/z`.
  serialized <- function(ref, base) {
    resolve_url(ref, base, url_standard = "whatwg", output = "serialized")
  }
  expect_identical(serialized("z", "file:///\ufeffx/y"), "file:///%EF%BB%BFx/z")
  expect_identical(serialized("z", "http://h/\ufeffx/y"),
                   "http://h/%EF%BB%BFx/z")
  expect_identical(serialized("z", "file:///\u200bx/y"), "file:///%E2%80%8Bx/z")

  # The helper itself, rooted and not.
  expect_identical(
    rurl:::.whatwg_file_remove_dot_segments("\ufeffa/./b"), "\ufeffa/b"
  )
  expect_identical(
    rurl:::.whatwg_file_remove_dot_segments("/\ufeffa/b/../c"), "/\ufeffa/c"
  )
})

test_that("rfc3986 rejects a segment-leading U+FEFF", {
  # The default whatwg arm is pinned above. Under rfc3986 a reference holding a
  # raw U+FEFF is not a
  # URI reference at all (RFC 3986 sections 2, 2.5: US-ASCII only, non-ASCII
  # percent-encoded; RUL-030, RURL-pntbujzc), so it resolves to NA; its
  # percent-encoded twin still takes section 5.2.4's dot removal.
  frozen <- list(
    list("/\ufeffa/./b", "file:///x", "file:///\ufeffa/b"),
    list("\ufeffa/./b", "file:///", "file:///\ufeffa/b"),
    list("/\ufeffa/b/../c", "file:///x", "file:///\ufeffa/c"),
    list("/\ufeff/./b", "file:///x", "file:///\ufeff/b"),
    list("\ufeff", "file:///x", "file:///\ufeff"),
    list("/\ufeffa/./b", "file:///C:/x", "file:///\ufeffa/b")
  )
  for (case in frozen) {
    expect_identical(
      resolve_url(case[[1L]], case[[2L]], url_standard = "rfc3986",
                  output = "clean"),
      NA_character_,
      label = paste(case[[1L]], case[[2L]], "rfc3986")
    )
  }
  expect_identical(
    resolve_url("/%EF%BB%BFa/./b", "file:///x", url_standard = "rfc3986",
                output = "clean"),
    "file:///%EF%BB%BFa/b"
  )
})

test_that("each distinct base is split once, whatever the links (#51)", {
  bases <- c("http://h.example/a/b", "file:///C:/x", "mailto:x", NA)
  split_ref <- .split_uri_ref
  log <- new.env()
  local_mocked_bindings(.split_uri_ref = function(ref) {
    log$seen <- c(log$seen, ref)
    split_ref(ref)
  })
  refs <- rep(c("../g", "?y", "#s", "x:y"), each = 4L)
  for (std in c("whatwg", "rfc3986")) {
    log$seen <- character(0)
    .resolve_raw_vec(refs, rep(bases, 4L), std)
    expect_identical(
      vapply(1:3, function(i) sum(log$seen %in% bases[[i]]), 0L),
      rep(1L, 3L)
    )
  }
  # Under "rfc3986" an absolute reference never reads the base.
  log$seen <- character(0)
  .resolve_raw_vec(c("x:y", "http://k/"), rep(bases[[1L]], 2L), "rfc3986")
  expect_false(bases[[1L]] %in% log$seen)
})

test_that("a vector of links resolves as each link does alone (#51)", {
  refs <- c(
    "../g", " g\t", "", NA, "//k/p", "http:g", "C|/x", "\\x", "#s", "?y",
    "x:a/../b", "\u00e9", "%zz"
  )
  bases <- c(
    "http://h.example/a/b?q#f", "file:///C:/a/b", "mailto:x", "non-spec:/p",
    "http:\\\\a\\b", "no-scheme/x", NA, "http://[bad/"
  )
  grid <- expand.grid(ref = refs, base = bases, stringsAsFactors = FALSE)
  for (std in c("whatwg", "rfc3986")) {
    for (out in c("clean", "serialized")) {
      alone <- vapply(seq_len(nrow(grid)), function(i) {
        resolve_url(grid$ref[[i]], grid$base[[i]],
                    url_standard = std, output = out)
      }, character(1))
      together <- resolve_url(grid$ref, grid$base,
                              url_standard = std, output = out)
      expect_identical(together, alone, label = paste(std, out))
      expect_false(all(is.na(alone)))
    }
  }
})

# WHATWG URL section 4.4, path state: under a special scheme a "\\" ends a
# segment, so a ".." behind one removes only what is behind it (#73). Expected
# values are Node's.
test_that("whatwg reads a backslash as a slash before it resolves dots", {
  ref <- c(
    "x\\y/..", "x\\/../z", "/x\\/..", "http://h/x\\/..", "//h\\x\\/..",
    "x//..", "x\\\\..", "x\\y?a\\/..#b\\/.."
  )
  expect_identical(
    resolve_url(ref, "http://b.test/a/b", output = "serialized"),
    c(
      "http://b.test/a/x/", "http://b.test/a/x/z", "http://b.test/x/",
      "http://h/x/", "http://h/x/", "http://b.test/a/x/",
      "http://b.test/a/x/", "http://b.test/a/x/y?a\\/..#b\\/.."
    )
  )
  expect_identical(
    resolve_url(c("C|\\a\\/..", "\\x\\/.."), "file:///D:/p/q",
                output = "serialized"),
    c("file:///C:/a/", "file:///D:/x/")
  )
  # Behind a `file:` host the path lost its root, and with it the host's end.
  expect_identical(
    resolve_url(
      c("//good.com\\/../x", "//good.com\\a/../evil.com/",
        "//\\good.com\\/../evil.com/", "\\\\\\a/../.\\evil.com\\"),
      "file://base.org/a", output = "serialized"
    ),
    c("file://good.com/x", "file://good.com/evil.com/",
      "file:///good.com/evil.com/", "file:///evil.com/")
  )
  # Another scheme's path keeps its "\\".
  expect_identical(
    resolve_url("x\\y/..", "foo://b.test/a/b", output = "serialized"),
    "foo://b.test/a/"
  )
})

# The path state reads `.` and `%2e` in one pass (WHATWG URL section 4.4), so
# the two spellings mix (#79). Expected values are Node's.
test_that("whatwg resolves %2e and literal dots in one pass", {
  ref <- c("a/%2e%2e/../x", "a/%2E/../x", "%2e%2e/../x", "../%2e%2e/x",
           "a\\%2e%2e\\..\\x", "x/.%2E")
  want <- c("http://b.test/p/x", "http://b.test/p/q/x", "http://b.test/x",
            "http://b.test/x", "http://b.test/p/x", "http://b.test/p/q/")
  base <- "http://b.test/p/q/r"
  expect_identical(resolve_url(ref, base, output = "serialized"), want)
  expect_identical(resolve_url(ref, base, output = "clean"), want)
  expect_identical(
    resolve_url(ref, "foo://b.test/p/q/r", output = "serialized")[1:4],
    sub("http", "foo", want[1:4], fixed = TRUE)
  )
  # RFC 3986 decodes `%2e` only when it normalizes, after the merge.
  expect_identical(
    resolve_url("a/%2e%2e/../x", base, url_standard = "rfc3986",
                output = "serialized"),
    "http://b.test/p/q/a/x"
  )
})

# A drive letter where a host would stand is the first segment of the path, so
# it is the one `..` must keep (#80). Expected value is Node's.
test_that("whatwg keeps the drive letter that stands where a host would", {
  expect_identical(
    resolve_url("//D:/x/../C:/../p",
                c("file:///", "file:///C:/a", "file://h/a"),
                output = "serialized"),
    rep("file:///D:/p", 3L)
  )
})
