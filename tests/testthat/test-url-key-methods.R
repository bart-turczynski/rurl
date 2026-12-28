skip_on_cran()

# What base R does with a vector of keys: sort it, print it, put two together
# (#135).

u <- c(
  "http://example.com/b", "http://example.com/B", "http://example.com/a",
  NA, "http://[", "", "http://example.com/a/", "user:pw@host.example"
)
reasons <- c(
  "ok", "ok", "ok", "missing-input", "invalid-parse", "empty-input", "ok", "ok"
)
keyability <- function(key) attr(key, "keyability")

test_that("keys sort by their bytes, in every locale", {
  key <- get_url_key(u)
  by_bytes <- order(as.character(key), method = "radix")
  expect_identical(order(key), by_bytes)
  withr::with_collate("C", expect_identical(order(key), by_bytes))
  expect_identical(
    as.character(sort(key)), as.character(key)[by_bytes][1:5]
  )
  expect_identical(rank(xtfrm(key[1:3])), c(3, 1, 2))
  expect_identical(is.na(xtfrm(key)), is.na(key))
  twice <- get_url_key(u[c(1, 3, 1)])
  expect_identical(xtfrm(twice), c(2L, 1L, 2L))
})

test_that("20,000 keys sort without comparing them in pairs", {
  id <- c(seq(2L, 20000L, 2L), seq(1L, 19999L, 2L))
  key <- get_url_key(sprintf("http://example.com/p/%06d", id))
  took <- cpu_seconds(at <- order(key))
  expect_identical(id[at], seq_len(20000L))
  # A pair costs a call of `[`, and there are more than 200,000 of them.
  expect_lt(took, 5)
})

test_that("two keys print differently and show nothing of the URL", {
  shown <- format(get_url_key(u))
  expect_match(shown[reasons == "ok"], "^<url_key [0-9a-f]{8}>$")
  expect_identical(anyDuplicated(shown), 0L)
  expect_identical(
    shown[reasons != "ok"],
    paste0("<non-keyable: ", reasons[reasons != "ok"], ">")
  )
  expect_identical(
    format(get_url_key("HTTP://EXAMPLE.com:80/a#x")), shown[[3L]]
  )
  many <- format(get_url_key(sprintf("http://example.com/%d", 1:20000)))
  expect_lt(anyDuplicated(many), 1L)
  printed <- capture.output(print(get_url_key("user:pw@host.example")))
  expect_false(any(grepl("pw|host.example", printed)))
})

test_that("a checksum is exact for a long key and any byte", {
  expect_identical(.url_key_checksum(NA_character_), NA_character_)
  # sum of byte * 1664525^position, modulo 4294967291
  expect_identical(.url_key_checksum("a"), sprintf(
    "%04x%04x", (97 * 1664525) %/% 65536, (97 * 1664525) %% 65536
  ))
  long <- strrep("\u00fc", 1e5L)
  sums <- .url_key_checksum(c(long, paste0(long, "a"), long, "b"))
  expect_identical(sums[[1L]], sums[[3L]])
  expect_identical(anyDuplicated(sums[c(1L, 2L, 4L)]), 0L)
})

test_that("the reasons stay with their keys", {
  key <- get_url_key(u)
  expect_identical(keyability(key), reasons)
  parts <- list(key[1:4], key[5:8])
  expect_identical(do.call(c, parts), key)
  tables <- lapply(parts, function(k) data.frame(key = k))
  bound <- do.call(rbind, tables)$key
  expect_s3_class(bound, "rurl_url_key")
  expect_identical(as.character(bound), as.character(key))
  expect_identical(keyability(bound), reasons)

  key[1] <- NA
  expect_identical(keyability(key), c("missing-input", reasons[-1L]))
  key[1:2] <- key[5:6]
  expect_identical(
    keyability(key), c("invalid-parse", "empty-input", reasons[-(1:2)])
  )
  key[10] <- key[3]
  expect_identical(keyability(key)[8:10], c("ok", "missing-input", "ok"))

  named <- get_url_key(c(one = "http://example.com/", two = ""))
  expect_identical(keyability(named["two"]), "empty-input")
  expect_identical(keyability(named[c("no", "one")]), c("missing-input", "ok"))
  expect_named(named["two"], "two")
  named["two"] <- named["one"]
  expect_identical(keyability(named), c("ok", "ok"))
  expect_identical(keyability(named[0]), character(0))
  expect_identical(keyability(c(named, NA)), c("ok", "ok", "missing-input"))
  expect_named(c(named, named), rep(c("one", "two"), 2L))
  bare <- c(named, named, use.names = FALSE)
  expect_null(names(bare))
  expect_identical(keyability(bare), rep("ok", 4L))
})

test_that("keys of another policy or plain text leave no key vector", {
  key <- get_url_key("http://example.com/")
  other <- get_url_key("http://example.com/", url_key_policy("rfc3986"))
  both <- c(as.character(key), as.character(other))
  expect_identical(c(key, other), both)
  expect_identical(c(key, "x"), c(as.character(key), "x"))
  two <- c(key, key)
  two[2] <- other
  expect_identical(two, both)
})

test_that("reasons that do not fit the keys are not printed", {
  key <- get_url_key(u[4:6])
  attr(key, "keyability") <- "ok"
  expect_identical(format(key), rep("<non-keyable>", 3L))
  expect_identical(format(key[2]), "<non-keyable>")
  attr(key, "keyability") <- rep("ok", 3L)
  expect_identical(format(key), rep("<non-keyable>", 3L))
})

test_that("a policy of another version of rurl is refused", {
  x <- data.frame(u = "http://example.com/")
  for (field in c("key_version", "schema_version")) {
    policy <- url_key_policy()
    policy[[field]] <- policy[[field]] - 1L
    expect_error(get_url_key(x$u, policy), "url_key_policy()", fixed = TRUE)
    expect_error(url_inner_join(x, x, by = "u", policy = policy),
                 "url_key_policy()", fixed = TRUE,
                 class = "rurl_url_join_policy_error")
  }
  file <- withr::local_tempfile()
  saveRDS(url_key_policy(), file)
  expect_identical(get_url_key(x$u, readRDS(file)), get_url_key(x$u))
})

test_that("a join error names the rows of the caller's tables", {
  x <- data.frame(u = c("", u[c(3, 1, 3)], "user:pw@host.example",
                        "user:pw@host.example"))
  y <- data.frame(u = c(NA, u[c(3, 1, 3)], "user:pw@host.example"))
  err <- expect_error(
    url_left_join(x, y, by = "u", relationship = "one-to-one",
                  invalid = "drop"),
    class = "rurl_url_join_relationship_error"
  )
  text <- conditionMessage(err)
  sums <- format(get_url_key(c(u[[3L]], "user:pw@host.example")))
  expect_match(text, fixed = TRUE, paste0(
    sums[[1L]], ": `x` row(s) 2, 4, `y` row(s) 2, 4; ",
    sums[[2L]], ": `x` row(s) 5, 6, `y` row(s) 5."
  ))
  expect_match(text, "Projected result rows: 7.", fixed = TRUE)
  expect_false(grepl("pw|host.example", text))
})

test_that("a join error counts more rows than an integer holds", {
  n <- 50000L
  expect_error(
    .url_join_check_relationship(
      "one-to-one", rep("k", n), rep("k", n), seq_len(n), seq_len(n)
    ),
    "Projected result rows: 2500000000.", fixed = TRUE
  )
})
