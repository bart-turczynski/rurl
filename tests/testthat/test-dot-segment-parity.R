skip_on_cran()

# Parity of the dot-segment removers with the ones they replaced (#30). The
# rules did not move, only the mechanism: the former removers tried up to eight
# regexes per segment and re-cut the rest of the path each time. They are kept
# here as the reference, verbatim but for the name and `dot_ref_pop()`.

# The former removers called sub() here. Before R 4.3.0, sub() drops the mark
# "bytes", and in a UTF-8 session the next call read those octets as UTF-8:
# `\xe9` came back as six other octets.
dot_ref_pop <- function(output) {
  popped <- sub("/?[^/]*$", "", output)
  if (Encoding(output) == "bytes") {
    Encoding(popped) <- "bytes"
  }
  popped
}

dot_ref_rfc <- function(path) {
  if (is.na(path) || !nzchar(path)) {
    return(path)
  }

  input <- path
  output <- ""

  while (nzchar(input)) {
    if (startsWith(input, "../")) {
      input <- substring(input, 4L, .Machine$integer.max)
    } else if (startsWith(input, "./")) {
      input <- substring(input, 3L, .Machine$integer.max)
    } else if (startsWith(input, "/./")) {
      input <- paste0("/", substring(input, 4L, .Machine$integer.max))
    } else if (identical(input, "/.")) {
      input <- "/"
    } else if (startsWith(input, "/../")) {
      input <- paste0("/", substring(input, 5L, .Machine$integer.max))
      output <- dot_ref_pop(output)
    } else if (identical(input, "/..")) {
      input <- "/"
      output <- dot_ref_pop(output)
    } else if (identical(input, ".") || identical(input, "..")) {
      input <- ""
    } else {
      match <- regexpr("^(/?[^/]*)", input, perl = TRUE)
      segment <- regmatches(input, match)
      output <- paste0(output, segment)
      input <- substring(
        input, attr(match, "match.length") + 1, .Machine$integer.max
      )
    }
  }

  output
}

dot_ref_whatwg <- function(path) {
  if (is.na(path) || !nzchar(path)) {
    return(path)
  }

  dot <- "(?:\\.|%2[eE])"
  dotdot <- paste0(dot, "{2}")
  match_len <- function(pattern, x) {
    m <- regexpr(pattern, x, perl = TRUE)
    if (m == -1L) NA_integer_ else attr(m, "match.length")
  }

  input <- path
  output <- ""

  while (nzchar(input)) {
    len <- match_len(paste0("^", dotdot, "/"), input)
    if (!is.na(len)) {
      input <- substring(input, len + 1L, .Machine$integer.max)
      next
    }
    len <- match_len(paste0("^", dot, "/"), input)
    if (!is.na(len)) {
      input <- substring(input, len + 1L, .Machine$integer.max)
      next
    }
    len <- match_len(paste0("^/", dot, "/"), input)
    if (!is.na(len)) {
      input <- paste0("/", substring(input, len + 1L, .Machine$integer.max))
      next
    }
    len <- match_len(paste0("^/", dot, "$"), input)
    if (!is.na(len)) {
      input <- "/"
      next
    }
    len <- match_len(paste0("^/", dotdot, "/"), input)
    if (!is.na(len)) {
      input <- paste0("/", substring(input, len + 1L, .Machine$integer.max))
      output <- dot_ref_pop(output)
      next
    }
    len <- match_len(paste0("^/", dotdot, "$"), input)
    if (!is.na(len)) {
      input <- "/"
      output <- dot_ref_pop(output)
      next
    }
    len <- match_len(paste0("^", dot, "$"), input)
    if (!is.na(len)) {
      input <- ""
      next
    }
    len <- match_len(paste0("^", dotdot, "$"), input)
    if (!is.na(len)) {
      input <- ""
      next
    }
    match <- regexpr("^(/?[^/]*)", input, perl = TRUE)
    segment <- regmatches(input, match)
    output <- paste0(output, segment)
    input <- substring(
      input, attr(match, "match.length") + 1, .Machine$integer.max
    )
  }

  output
}

dot_removers <- list(
  rfc = list(ref = dot_ref_rfc, new = ._remove_dot_segments),
  whatwg = list(ref = dot_ref_whatwg, new = ._remove_dot_segments_whatwg)
)

# One path at a time, with an error folded to a sentinel. The reference warns
# before it stops on text it cannot decode, and so does the replacement.
dot_each <- function(f, x) {
  vapply(x, function(s) {
    tryCatch(suppressWarnings(f(s)), error = function(e) "<error>")
  }, character(1), USE.NAMES = FALSE)
}

# How many results differ, in bytes or in encoding mark. Marked "bytes", two
# strings are identical only when their octets are.
dot_differ <- function(a, b) {
  octets <- function(x) {
    Encoding(x) <- "bytes"
    x
  }
  sum(octets(a) != octets(b) | Encoding(a) != Encoding(b))
}

# Every path of up to `depth` segments over `alphabet`. An empty segment is a
# member, so rooted paths, trailing slashes and `//` runs come up at every
# position, beside every other kind.
dot_paths <- function(alphabet, depth) {
  out <- lapply(seq_len(depth), function(k) {
    do.call(paste, c(
      expand.grid(rep(list(alphabet), k), stringsAsFactors = FALSE),
      sep = "/"
    ))
  })
  unique(unlist(out))
}

dot_alphabet <- c(
  "", ".", "..", "%2e", "%2E", ".%2e", "%2e%2E", "a", "%2eb", "...", "%2F",
  "\ufeff", "\u00e9"
)
dot_corpus <- unique(c(
  dot_paths(dot_alphabet, 3L),
  paste0("/", dot_paths(dot_alphabet, 2L), "/"),
  # Fewer kinds, longer: more than one pop, over and past what is there.
  dot_paths(c("", ".", "..", "a"), 5L),
  sprintf("/%s/c", dot_paths(c("", "..", "b", "\u00e9"), 4L)),
  # A mark or a dot atom that shares its segment, and a line terminator
  # inside the path and at its end. PCRE's `$` matches before a final LF.
  sprintf("/x/%s", dot_paths(
    c("..", "x", "\ufeff..", "\u200b..", ".\n", "%2e.\n", "\n", "..\n\n",
      ".\r", "..\u0085", ".\u2028", "..\u2029", "%2", "%2e%2f", "....",
      ".%2e.", " ..", "..\\"),
    2L
  )),
  ".\n", "..\n", "%2e%2E\n", "./\n", "a/..\n", "/.\n", "/..\n", "/.\n/a"
))
dot_expected <- lapply(dot_removers, function(r) dot_each(r$ref, dot_corpus))

test_that("the dot removers agree with the ones they replaced", {
  expect_gt(length(dot_corpus), 4000L)
  for (family in names(dot_removers)) {
    want <- dot_expected[[family]]
    new <- dot_removers[[family]]$new
    # The corpus is not vacuous: many rows hold something to remove.
    expect_gt(mean(want != dot_corpus), 0.4)
    expect_false(any(want == "<error>"))
    # In one call, as .normalize_path_vec() makes it, and row by row.
    expect_identical(dot_differ(new(dot_corpus), want), 0L, label = family)
    expect_identical(
      dot_differ(dot_each(new, dot_corpus), want), 0L, label = family
    )
  }
})

test_that("the parity check fails on a remover that is wrong", {
  # Each breaks one rule of the reference.
  mutants <- function(ref) {
    list(
      reserved_slash_is_a_slash = function(p) {
        ref(gsub("%2F", "/", p, fixed = TRUE))
      },
      pop_takes_the_empty_segments = function(p) {
        ref(gsub("/+(/\\.\\.)", "\\1", p))
      },
      final_double_dot_leaves_no_slash = function(p) {
        r <- ref(p)
        if (endsWith(p, "/..")) sub("/$", "", r) else r
      },
      final_single_dot_leaves_no_slash = function(p) {
        r <- ref(p)
        if (endsWith(p, "/.")) sub("/$", "", r) else r
      },
      leading_mark_is_skipped = function(p) ref(sub("^\ufeff", "", p)),
      rootless_start_is_rooted = function(p) {
        ref(if (startsWith(p, "/")) p else paste0("/", p))
      },
      encoding_mark_is_lost = function(p) {
        r <- ref(p)
        Encoding(r) <- "unknown"
        r
      }
    )
  }
  wrong <- list(
    rfc = c(mutants(dot_ref_rfc),
            encoded_dot_is_a_dot = dot_ref_whatwg),
    whatwg = c(mutants(dot_ref_whatwg),
               encoded_dot_is_data = dot_ref_rfc,
               final_lf_is_data = function(p) {
                 if (endsWith(p, "\n")) dot_ref_rfc(p) else dot_ref_whatwg(p)
               })
  )
  # A sample keeps this quick. Rows that differ show that it reaches each rule.
  some <- seq(1L, length(dot_corpus), by = 12L)
  for (family in names(wrong)) {
    want <- dot_expected[[family]][some]
    for (m in names(wrong[[family]])) {
      got <- dot_each(wrong[[family]][[m]], dot_corpus[some])
      expect_gt(dot_differ(got, want), 0L, label = paste(family, m))
    }
  }
})

test_that("the dot removers agree under every mark, in C and UTF-8", {
  octets <- list(
    c(0xc3, 0xa9), # U+00E9 in UTF-8
    0xe9, # U+00E9 in latin1, undecodable in UTF-8
    c(0xef, 0xbb, 0xbf) # U+FEFF
  )
  shapes <- c(
    "@", "/@", "@/", "/@/./b", "/@/b/../c", "/b/../@", "/@/../c", "/@/../@",
    "/a/@/b/..", "/a/./b", "./@", "../@/x", "/x/..@", "/a/../b/@/.",
    "@/../b", "/@/b/../@/c/../..", "/b/@/../../@", "@/%2e%2E/@/.", "/@/a/..\n"
  )
  marks <- c("UTF-8", "unknown", "latin1", "bytes")
  rows <- expand.grid(o = seq_along(octets), s = shapes, m = marks,
                      stringsAsFactors = FALSE)
  x <- vapply(seq_len(nrow(rows)), function(i) {
    s <- gsub("@", rawToChar(as.raw(octets[[rows$o[i]]])), rows$s[i],
              fixed = TRUE, useBytes = TRUE)
    Encoding(s) <- rows$m[i]
    s
  }, character(1))
  for (locale in c("C", "C.UTF-8", "en_US.UTF-8")) {
    ran <- suppressWarnings(
      withr::with_locale(c(LC_CTYPE = locale), Sys.getlocale("LC_CTYPE"))
    )
    if (!identical(ran, locale)) next
    withr::with_locale(c(LC_CTYPE = locale), {
      for (family in names(dot_removers)) {
        want <- dot_each(dot_removers[[family]]$ref, x)
        got <- dot_each(dot_removers[[family]]$new, x)
        expect_identical(dot_differ(got, want), 0L,
                         label = paste(family, locale))
        # Undecodable text stops both, except where no locale reads it.
        expect_true(any(want == "<error>"))
        # Mixed marks in one call do not reach across rows.
        ok <- want != "<error>"
        expect_identical(
          dot_differ(dot_removers[[family]]$new(x[ok]), want[ok]), 0L,
          label = paste(family, locale, "in one call")
        )
      }
    })
  }
})

test_that("the dot removers take NA, empty and zero-length input", {
  for (r in dot_removers) {
    expect_identical(r$new(NA_character_), NA_character_)
    expect_identical(r$new(NA), NA)
    expect_identical(r$new(""), "")
    expect_identical(r$new(character(0)), character(0))
    expect_identical(
      r$new(c("/a/../b", NA, "", "/.", "x")), c("/b", NA, "", "/", "x")
    )
    expect_identical(r$new(c(n = "/a/../b")), r$ref(c(n = "/a/../b")))
  }
})

test_that("the dot removers take a path of very many segments", {
  k <- 3e5
  climb <- paste0(strrep("/a", k), strrep("/..", k - 1), "/b")
  zigzag <- paste0(strrep("/a/./../b//..", 1e5), "/")
  for (r in dot_removers) {
    expect_identical(r$new(climb), "/a/b")
    expect_identical(r$new(zigzag), paste0(strrep("/b", 1e5), "/"))
    # The same shape, short enough for the reference.
    short <- paste0(strrep("/a/./../b//..", 20L), "/")
    expect_identical(r$new(short), r$ref(short))
  }
})
