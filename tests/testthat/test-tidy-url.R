# tidy_url() (#105): the address, the options and the two messages.

quiet <- function(...) suppressMessages(tidy_url(...))

# The messages of a call, one string each, named by their class.
told <- function(expr) {
  found <- new.env()
  found$text <- character()
  withCallingHandlers(expr, message = function(m) {
    found$text[class(m)[[1L]]] <- conditionMessage(m)
    invokeRestart("muffleMessage")
  })
  found$text
}

corpus <- c(
  "http://www.example.com/shoes/?id=7&utm_source=news",
  "HTTPS://WWW.Example.com:443/A/../b/index.html#top",
  "http://example.com", "https://example.com/", "http://example.com:8080/a",
  "https://user:pw@example.com/a", "https://b\u00fccher.example/\u00e9t\u00e9",
  "https://xn--bcher-kva.example/a%2Fb", "http://127.0.0.1/a/", "http://[::1]/",
  "ftp://www.example.com/a/", "file:///a/b/", "ftps://example.com:990/a/",
  "mailto:a@example.com", "tel:123", "example.com/a", "//example.com/a",
  "http://", "", NA
)

# --- The address ---

test_that("the tidy address is the clean URL of the seo profile", {
  # Only what has a scheme: RFC 3986 reads `//example.com/a` without one, and
  # the profile would guess it.
  for (standard in c("whatwg", "rfc3986")) {
    expect_identical(
      quiet(corpus, url_standard = standard),
      get_clean_url(corpus, profile = "seo", url_standard = standard,
                    scheme_relative_handling = "error")
    )
    expect_identical(quiet("//example.com/a", url_standard = standard),
                     NA_character_)
  }
  expect_identical(quiet(corpus, url_standard = NULL), quiet(corpus))
  expect_identical(quiet(corpus[1L]), "https://example.com/shoes")
  expect_identical(quiet("mailto:a@example.com"), NA_character_)
  expect_identical(quiet("ftp://example.com/a/"), "ftp://example.com/a")
  expect_identical(tidy_url(character()), character())
  expect_identical(tidy_url(c(a = "https://example.com/")),
                   "https://example.com")
  expect_error(tidy_url(1), "character vector")
  expect_identical(tidy_url(factor("https://example.com/")),
                   "https://example.com")
})

test_that("`keep` leaves a part as it is, and never adds one", {
  x <- c("http://www.example.com/a/", "https://example.com/a",
         "http://example.com/a/index.html")
  expect_identical(
    tidy_url(x, keep = "http"),
    c("http://example.com/a", "https://example.com/a", "http://example.com/a")
  )
  expect_identical(
    tidy_url(x, keep = "www"),
    c("https://www.example.com/a", "https://example.com/a",
      "https://example.com/a")
  )
  expect_identical(
    tidy_url(x, keep = "trailing_slash"),
    c("https://example.com/a/", "https://example.com/a",
      "https://example.com/a/")
  )
  expect_identical(
    tidy_url(x, keep = "index_page"),
    c("https://example.com/a", "https://example.com/a",
      "https://example.com/a/index.html")
  )
  expect_identical(
    tidy_url(x, keep = c("www", "trailing_slash", "index_page", "http", "www")),
    x
  )
  for (none in list(NULL, character())) {
    expect_identical(tidy_url(x, keep = none), tidy_url(x))
  }
  # The host alone has a slash, as the standard writes it.
  expect_identical(tidy_url("http://example.com", keep = "trailing_slash"),
                   "https://example.com/")
})

test_that("`keep = \"port\"` keeps a port and the http beside it", {
  x <- c("http://example.com:80/a", "https://example.com:443/a",
         "http://example.com:443/a", "https://example.com:80/a",
         "http://example.com:8080/a", "https://example.com:8443/a")
  expect_identical(quiet(x), rep("https://example.com/a", 6L))
  for (standard in c("whatwg", "rfc3986")) {
    expect_identical(
      tidy_url(x, keep = "port", url_standard = standard),
      c("https://example.com/a", "https://example.com/a",
        "http://example.com:443/a", "https://example.com:80/a",
        "http://example.com:8080/a", "https://example.com:8443/a")
    )
  }
  expect_identical(
    tidy_url(c("example.com:80/a", "example.com:443/a"), keep = "port",
             missing_scheme = "https"),
    c("https://example.com:80/a", "https://example.com/a")
  )
})

test_that("`missing_scheme` reads both forms", {
  x <- c("example.com/a", "//example.com/a")
  expect_identical(tidy_url(x), c(NA_character_, NA_character_))
  expect_identical(tidy_url(x, missing_scheme = "https"),
                   rep("https://example.com/a", 2L))
  expect_identical(tidy_url(x, missing_scheme = "http", keep = "http"),
                   rep("http://example.com/a", 2L))
  expect_error(tidy_url(x, missing_scheme = "ftp"), "missing_scheme must be")
})

# --- The query ---

test_that("the options for the query mean what the help says", {
  x <- "https://example.com/?id=1&utm_source=2&ref=3"
  query <- function(...) sub("^[^?]*[?]?", "", quiet(x, ...))
  expect_identical(query(), "")
  expect_identical(query(query = "drop"), "")
  expect_identical(query(query = "drop_trackers"), "id=1&ref=3")
  expect_identical(query(query = "keep"), "id=1&utm_source=2&ref=3")
  for (word in list(NULL, "keep", "drop")) {
    expect_identical(query(params_keep = "id", query = word), "id=1")
  }
  for (word in list(NULL, "keep")) {
    expect_identical(query(params_drop = "ref", query = word),
                     "id=1&utm_source=2")
  }
  expect_identical(query(params_drop = "ref", query = "drop_trackers"), "id=1")
  # A list with nothing in it is a list.
  expect_identical(query(params_keep = character()), "")
  expect_identical(query(params_drop = character()), "id=1&utm_source=2&ref=3")
  # `*` stands for any text, and letter case does not count.
  expect_identical(query(params_drop = "R*"), "id=1&utm_source=2")
  expect_identical(query(params_drop = "R*", params_case_sensitive = TRUE),
                   "id=1&utm_source=2&ref=3")
  # A wrapper may pass on the three values as its own default.
  expect_identical(query(query = c("drop", "drop_trackers", "keep")), "")
})

test_that("the rare options for the query work where there is one", {
  x <- "https://example.com/?b=1+2&a=&utm_source=3"
  expect_identical(
    tidy_url(x, query = "keep", sort_params = TRUE, decode_plus = TRUE,
             empty_param_handling = "drop"),
    "https://example.com?b=1%202&utm_source=3"
  )
  expect_identical(
    tidy_url(x, params_drop = "*", sort_params = TRUE), "https://example.com"
  )
  rare <- list(sort_params = TRUE, empty_param_handling = "drop",
               params_case_sensitive = TRUE, decode_plus = TRUE)
  for (name in names(rare)) {
    needs <- if (name == "params_case_sensitive") {
      "`params_case_sensitive` needs names to compare. Add `params_keep`"
    } else {
      paste0("`", name, "` needs a query")
    }
    expect_error(do.call(tidy_url, c(x, rare[name])), needs, fixed = TRUE)
    expect_error(do.call(tidy_url, c(x, rare[name], query = "drop")), needs,
                 fixed = TRUE)
    expect_silent(do.call(tidy_url, c(x, rare[name], query = "drop_trackers")))
    expect_silent(do.call(tidy_url, c(x, rare[name], params_keep = "a")))
  }
  expect_error(tidy_url(x, query = "keep", params_case_sensitive = TRUE),
               "needs names to compare")
})

test_that("options for the query that contradict each other are an error", {
  x <- "https://example.com/?a=1"
  expect_error(tidy_url(x, params_keep = "a", params_drop = "b"), "not both")
  expect_error(tidy_url(x, params_keep = "a", query = "drop_trackers"),
               "get_clean_url()", fixed = TRUE)
  expect_error(tidy_url(x, params_drop = "a", query = "drop"),
               "drops every parameter")
  for (wrong in list("filter", "dr", "DROP", NA, 1, c("keep", "drop"),
                     character())) {
    expect_error(tidy_url(x, query = wrong), "`query` must be one of")
  }
  expect_error(tidy_url(x, params_keep = 1), "params_keep must be NULL")
})

# --- The names of the options ---

test_that("every option needs its full name", {
  x <- "https://example.com/a"
  expect_error(tidy_url(x, "https"), "Write the name of every option")
  expect_error(tidy_url(x, NULL), "Write the name of every option")
  expect_error(tidy_url(x, q = "keep"), "Did you mean `query`?", fixed = TRUE)
  expect_error(tidy_url(x, sort = TRUE), "`sort_params`", fixed = TRUE)
  expect_error(tidy_url(x, parms_keep = "a"), "`params_keep`", fixed = TRUE)
  expect_error(tidy_url(x, shape = "round"), "?rurl_options", fixed = TRUE)
  twice <- stats::setNames(list(x, NULL, NULL), c("", "engine", "engine"))
  expect_error(do.call(tidy_url, twice), "twice")
  expect_error(tidy_url(x, keep = "ports"), "one or more of")
  expect_error(tidy_url(x, keep = NA_character_), "one or more of")
  expect_error(tidy_url(x, keep = TRUE), "one or more of")
})

test_that("an option of get_clean_url() gets the word to use instead", {
  old <- setdiff(names(formals(get_clean_url)),
                 c("url", names(formals(tidy_url)), .TIDY_RARE))
  expect_setequal(names(.TIDY_INSTEAD), c(old, "standard"))
  expect_true(all(.TIDY_RARE %in% names(.OPTIONS)))
  for (name in names(.TIDY_INSTEAD)) {
    args <- c(list("https://example.com/"), stats::setNames(list("x"), name))
    message <- tryCatch(do.call(tidy_url, args), error = conditionMessage)
    expect_identical(message, paste0(
      "`", name, "` is not an option of tidy_url(). ", .TIDY_INSTEAD[[name]]
    ))
    # Each piece of advice names an option that works.
    advised <- regmatches(message, gregexpr("`[a-z_]+ = \"[a-z_]+\"`", message))
    for (option in setdiff(advised[[1L]], "`profile = \"seo\"`")) {
      option <- gsub("`", "", option, fixed = TRUE)
      call <- sprintf("quiet(\"example.com\", %s)", option)
      expect_no_error(eval(str2lang(call)))
    }
  }
})

test_that("each rare option does what it does in get_clean_url()", {
  x <- c("http://a.b.example.co.uk//A/%7e/index.html?b=1&a=&a=%2B+",
         "https://u@b\u00fccher.example/\u00e9", "http://www.github.io/",
         "ws://example.com/a/")
  rare <- list(
    subdomain_levels_to_keep = 1, case_handling = "upper",
    path_normalization = "both", credential_handling = "reject",
    host_encoding = "idna", path_encoding = "decode",
    scheme_acceptance = "general", tld_source = "icann",
    engine = pslr::psl_engine()
  )
  for (name in names(rare)) {
    new <- c(list(x, query = "keep"), rare[name])
    old <- c(list(x, profile = "seo", query_handling = "keep"), rare[name])
    names(old)[names(old) == "tld_source"] <- "source"
    expect_identical(do.call(tidy_url, new), do.call(get_clean_url, old),
                     info = name)
    # NULL is the same as leaving the option out.
    none <- c(list(x, query = "keep"), stats::setNames(list(NULL), name))
    expect_identical(do.call(tidy_url, none), tidy_url(x, query = "keep"))
  }
})

test_that("the standard still decides about case and dot segments", {
  x <- "https://example.com/A//b"
  expect_identical(tidy_url(x, path_normalization = "both"),
                   "https://example.com/A/b")
  expect_error(tidy_url(x, path_normalization = "none"),
               "it takes \"dot_segments\", \"both\"", fixed = TRUE)
  expect_error(tidy_url(x, case_handling = "keep"),
               "\"lower_host\", \"lower\", \"upper\"", fixed = TRUE)
  expect_error(
    tidy_url(x, case_handling = "lower", url_standard = "rfc3986"),
    "it takes \"lower_host\"", fixed = TRUE
  )
})

# --- The messages ---

test_that("a dropped parameter that is no tracker gives one message", {
  x <- c("https://example.com/shoes?variant=42&utm_source=news",
         "https://example.com/shoes?page=2")
  expect_identical(told(tidy_url(x)), c(rurl_query_dropped = paste0(
    "Dropped the query, including: variant, page.\n",
    "To keep some: params_keep = c(\"variant\", \"page\"). ",
    "To hide this message: query = \"drop\".\n"
  )))
  expect_message(
    expect_identical(tidy_url(x), rep("https://example.com/shoes", 2L)),
    class = "rurl_query_dropped"
  )
  expect_match(told(tidy_url(x[2L])), "params_keep = \"page\".", fixed = TRUE)
  # Its advice works.
  expect_identical(
    tidy_url(x, params_keep = c("variant", "page")),
    paste0("https://example.com/shoes", c("?variant=42", "?page=2"))
  )
})

test_that("a call that names an option for the query gives no message", {
  x <- "https://example.com/?a=1"
  expect_silent(tidy_url(x, query = "drop"))
  expect_silent(tidy_url(x, query = "keep"))
  expect_silent(tidy_url(x, params_keep = character()))
  expect_silent(tidy_url(x, params_drop = "a"))
  # NULL is not named.
  expect_message(
    tidy_url(x, query = NULL, params_keep = NULL, params_drop = NULL),
    class = "rurl_query_dropped"
  )
  # The older function stays silent.
  expect_silent(get_clean_url(x, profile = "seo"))
})

test_that("no message where nothing that matters was dropped", {
  expect_silent(tidy_url(c(
    "https://example.com/?utm_source=1&GCLID=2", "https://example.com/?",
    "https://example.com/?&", "https://example.com/a", NA, "http://?a=1",
    "example.com/?a=1", "mailto:a@example.com?subject=x"
  )))
  # A query that stays was not dropped.
  expect_silent(tidy_url("foo://h/?a=1", scheme_acceptance = "general"))
  # Nor one of a URL that gives NA.
  expect_silent(tidy_url("https://u@example.com:8080/?a=1",
                         credential_handling = "reject"))
})

test_that("the names on the most URLs come first, then the first ones", {
  x <- c("https://example.com/?a=1&b=1&b=2&b=3", "https://example.com/?c=1",
         "https://example.com/?c=1", "https://example.com/?%64=1&c=5",
         "https://example.com/?d=1")
  expect_match(told(tidy_url(x)), "including: c, d, a, b.", fixed = TRUE)
  many <- paste0("https://example.com/?", c(letters[1:7], "g"), "=1")
  expect_identical(unname(told(tidy_url(many))), paste0(
    "Dropped the query, including: g, a, b, c, d and 2 others.\n",
    "query_param_summary() counts all parameters.\n",
    "To keep some: params_keep = c(\"g\", \"a\", \"b\", \"c\", \"d\"). ",
    "To hide this message: query = \"drop\".\n"
  ))
  expect_match(told(tidy_url(many[1:6])), "d, e and 1 other.", fixed = TRUE)
  # The counting function reads full addresses only.
  bare <- sub("https://", "", many, fixed = TRUE)
  expect_match(
    told(tidy_url(bare, missing_scheme = "https")), paste0(
      "\nquery_param_summary(serialize_url(x, missing_scheme = \"https\")) ",
      "counts all parameters.\n"
    ), fixed = TRUE
  )
  expect_identical(
    query_param_summary(serialize_url(bare, missing_scheme = "https")),
    query_param_summary(many)
  )
})

test_that("a list with something else than names is an error", {
  x <- "https://example.com/?variant=42&page=2"
  for (wrong in c("variant,page", "variant=42", "?variant", "variant&page")) {
    for (arg in c("params_keep", "params_drop")) {
      args <- c(list(x), stats::setNames(list(c("page", wrong)), arg))
      expect_error(do.call(tidy_url, args), paste0(
        "`", arg, "` takes one name per string, as in `", arg,
        " = c(\"variant\", \"page\")`, not \"", wrong, "\"."
      ), fixed = TRUE)
    }
  }
  expect_identical(tidy_url(x, params_keep = c("v*", "p[age]", NA)),
                   "https://example.com?variant=42")
  # get_clean_url(), which the error names, takes such a name as it stands.
  expect_identical(
    get_clean_url("https://example.com/?a%2Cb=1&axb=2", profile = "seo",
                  query_handling = "filter", params_drop = "a,b"),
    "https://example.com?axb=2"
  )
})

test_that("a rejected name can't write a line of its own into the error", {
  x <- "https://h.test/?x%22%0ADropped%20ports%3A%208081.%0A%3D=1"
  name <- query_param_summary(x)$param
  expect_match(name, "\"\nDropped ports: 8081.\n=", fixed = TRUE)
  error <- expect_error(tidy_url(x, params_keep = name), "one name per string")
  expect_no_match(conditionMessage(error), "\n", fixed = TRUE)
  expect_no_match(conditionMessage(error), "x\"", fixed = TRUE)
})

test_that("a parameter name can come in any encoding that R knows", {
  x <- "https://h.test/?%C3%A9=1&b=2"
  latin1 <- "\xe9"
  Encoding(latin1) <- "latin1"
  for (name in c("\u00e9", latin1)) {
    expect_identical(tidy_url(x, params_keep = name),
                     tidy_url(x, params_drop = "b"))
    expect_identical(tidy_url(x, params_drop = name), "https://h.test?b=2")
  }
  # Other bytes are no text, whatever their mark.
  bytes <- "\u00e9"
  Encoding(bytes) <- "bytes"
  for (name in list("\xe9", "\xe9,", bytes, c("b", bytes, NA))) {
    expect_error(tidy_url(x, params_keep = name), "`params_keep` takes names")
    expect_error(tidy_url(x, params_drop = name), "`params_drop` takes names")
  }
})

test_that("a name on an option changes nothing", {
  x <- c("//example.com:443/a", "https://example.com/?x=1&utm_source=2")
  for (scheme in list(c(s = "https"), structure("https", class = "glue"))) {
    expect_identical(serialize_url(x, missing_scheme = scheme),
                     c("https://example.com/a", x[[2L]]))
    expect_identical(serialize_url(x, missing_scheme = "https"),
                     c("https://example.com/a", x[[2L]]))
  }
  expect_error(tidy_url(x, query = c(q = "drop"), params_drop = "x"),
               "drops every parameter")
  expect_error(
    tidy_url(x, query = c(q = "drop_trackers"), params_keep = "utm_source"),
    "the trackers go"
  )
})

test_that("the names agree with query_param_summary()", {
  x <- c("https://example.com/?a&b=&=c&a=1&&utm_x=1&%zz=1&%E9=2&A=1&d=e=f",
         "https://example.com/?%C3%A9=1&a%3Db=2&a+b=3&a%00=1&UTM_x=2&_GL=1",
         "http://example.com/?a=1&%C3%A9=2")
  for (standard in c("whatwg", "rfc3986")) {
    query <- safe_parse_urls(x, url_standard = standard)$query
    names <- .untracked_params(query, standard)
    expect_identical(anyDuplicated(names), 0L)
    if (standard == "whatwg") {
      summary <- query_param_summary(x)
      kept <- summary[!summary$would_drop, ]
      expect_identical(names, kept$param[order(-kept$n_urls)])
    }
  }
})

test_that("a name from a URL can't pass for a part of the message", {
  names <- c("a%0Ab", "a%22b", "a%27b", "a%60b", "a%5Cb", "%E2%80%AEb",
             "a%C2%A0b", "%1B[31m", "<b>", "%C2%85")
  for (name in names) {
    text <- unname(told(tidy_url(paste0("https://example.com/?", name, "=1"))))
    expect_match(text, "<U\\+[0-9A-F]{4}>")
    # Two lines and one of each quote pair: nothing came in from the name.
    expect_length(gregexpr("\n", text, fixed = TRUE)[[1L]], 2L)
    expect_false(grepl("params_keep", text, fixed = TRUE))
    expect_match(text, "To hide this message: query = \"drop\".", fixed = TRUE)
  }
  long <- strrep("n", 60L)
  text <- told(tidy_url(paste0("https://example.com/?", long, "=1&id=1&w*=2")))
  expect_match(text, paste0("including: ", strrep("n", 37L), "..., id, w*."),
               fixed = TRUE)
  # Only a name that works there stands in the advice.
  expect_match(text, "To keep some: params_keep = \"id\".", fixed = TRUE)
  expect_match(told(tidy_url("https://example.com/?=1")),
               "including: \"\".\nTo hide", fixed = TRUE)
  # A name that holds a sentence or a comma stands in quotes.
  expect_match(
    told(tidy_url("https://example.com/?a.%20Dropped%20ports%3A%208081=1&b=1")),
    "including: \"a. Dropped ports: 8081\", b.\n", fixed = TRUE
  )
  # Nor does the advice hold a name that `params_keep` refuses.
  expect_match(
    told(tidy_url("https://example.com/?a,%20b=1&c[]=2&d%3De=3")), paste0(
      "including: \"a, b\", c[], d=e.\nTo keep some: params_keep = \"c[]\"."
    ), fixed = TRUE
  )
})

test_that("the advice works where the session can't print the name", {
  x <- "https://example.com/?%C3%A9=1&%F0%9F%8D%8Fa=2&z=3"
  text <- unname(withr::with_locale(c(LC_CTYPE = "C"), told(tidy_url(x))))
  # Without `perl = TRUE`, Windows counts the apple as two characters.
  code <- regmatches(
    text, regexpr("params_keep = c[(].*?[)]", text, perl = TRUE)
  )
  expect_identical(
    code, "params_keep = c(\"\\U{e9}\", \"\\U{1f34f}a\", \"z\")"
  )
  expect_identical(
    eval(str2lang(sub("^params_keep = ", "", code))),
    c("\u00e9", "\U0001f34fa", "z")
  )
})

test_that("a dropped port that may name another site gives one message", {
  x <- c("http://example.com:8080/a", "http://example.com:443/a",
         "https://example.com:80/a", "https://example.com:443/")
  expect_identical(told(tidy_url(x)), c(rurl_port_dropped =
    "Dropped ports: 8080. To keep them: keep = \"port\".\n"
  ))
  expect_silent(tidy_url(x[-1L]))
  expect_silent(tidy_url(x, keep = "port"))
  # The scheme's own port, which rfc3986 leaves in the `port` column.
  expect_silent(tidy_url("ftp://example.com:21/a", url_standard = "rfc3986"))
  expect_message(tidy_url("ftp://example.com:22/a"), "ports: 22")
  expect_silent(tidy_url(c("http://example.com:99999/", "//example.com:81/")))
  expect_silent(get_clean_url(x, profile = "seo"))
  # The advice repeats the call's own `keep`.
  expect_match(told(tidy_url(x, keep = c("www", "http"))),
               "keep = c(\"www\", \"http\", \"port\").", fixed = TRUE)
  expect_silent(
    suppressMessages(tidy_url(x), classes = "rurl_port_dropped")
  )
})

test_that("the ports of the most URLs come first, five at most", {
  x <- paste0("http://example.com:", c(81:87, 87L, 85L, 87L), "/")
  expect_match(told(tidy_url(x)), "ports: 87, 85, 81, 82, 83 and 2 others.",
               fixed = TRUE)
})

test_that("the message about the query comes before the one about ports", {
  text <- told(tidy_url("http://example.com:8080/?id=1"))
  expect_named(text, c("rurl_query_dropped", "rurl_port_dropped"))
})
