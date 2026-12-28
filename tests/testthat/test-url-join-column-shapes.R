skip_on_cran()

# A column of `y` can be a data frame, a matrix or a list, and can have no name.
# The joins take its rows, as they take those of `x` (#124).

join_types <- c("inner", "left", "right", "full", "semi", "anti")

shaped <- function(id) {
  out <- data.frame(url = sprintf("http://h.test/%d", id), id = id)
  out$og <- data.frame(title = sprintf("t%d", id), desc = sprintf("d%d", id),
                       img = sprintf("i%d", id))
  out$ms <- cbind(mean = id + 0.5, max = id * 10)
  out$tags <- lapply(id, seq_len)
  out
}

# One column's cells as text, so that row names and classes play no part.
cells <- function(column) {
  if (length(dim(column)) == 2L) {
    return(lapply(as.list(as.data.frame(column)), as.character))
  }
  unname(vapply(column, function(v) toString(as.character(v)), ""))
}

test_that("nested and matrix columns come by row in every join", {
  y <- shaped(c(2L, 5L, 1L, 4L))
  names(y)[-1L] <- paste0("y_", names(y)[-1L])
  for (ids in list(c(3L, 1L, 2L), c(4L, 2L, 5L, 1L), 9L, integer())) {
    x <- shaped(ids)
    for (type in join_types) {
      ours <- get(sprintf("url_%s_join", type))(x, y, by = "url")
      # The plain columns `id` and `y_id` say which rows were joined.
      want <- x[match(ours$id, x$id), -1L]
      if (!type %in% c("semi", "anti")) {
        want <- cbind(want, y[match(ours$y_id, y$y_id), -1L])
      }
      for (column in names(want)) {
        label <- paste(type, "of", toString(ids), column)
        expect_identical(dim(ours[[column]]), dim(want[[column]]),
                         label = label)
        expect_identical(cells(ours[[column]]), cells(want[[column]]),
                         label = label)
      }
    }
  }
})

test_that("the joins agree with merge() on the rows and on matrix columns", {
  y <- shaped(c(2L, 5L, 1L, 4L))
  names(y)[-1L] <- paste0("y_", names(y)[-1L])
  for (ids in list(c(3L, 1L, 2L), c(4L, 2L, 5L, 1L), 9L, integer())) {
    x <- shaped(ids)
    for (type in c("inner", "left", "right", "full")) {
      ours <- get(sprintf("url_%s_join", type))(x, y, by = "url")
      ours <- ours[order(ifelse(is.na(ours$url.x), ours$url.y, ours$url.x)), ]
      theirs <- merge(x, y, by = "url", all.x = type %in% c("left", "full"),
                      all.y = type %in% c("right", "full"))
      # Beside a row without a match, merge() blanks a column of a nested data
      # frame instead of the row, so that one is compared only in an inner join.
      compared <- c("id", "ms", "y_id", "y_ms",
                    if (type == "inner") c("og", "y_og", "tags", "y_tags"))
      for (column in compared) {
        expect_identical(cells(ours[[column]]), cells(theirs[[column]]),
                         label = paste(type, "of", toString(ids), column))
      }
    }
  }
})

test_that("a url that comes twice repeats its nested row", {
  y <- shaped(c(1L, 2L))
  x <- data.frame(url = y$url[c(2L, 1L, 2L)])
  out <- url_left_join(x, y, by = "url")
  expect_identical(out$og$title, c("t2", "t1", "t2"))
  expect_identical(unname(out$ms), cbind(c(2.5, 1.5, 2.5), c(20, 10, 20)))
  expect_identical(out$tags, list(1:2, 1L, 1:2))
})

test_that("a column of y without a name stays, in its place", {
  x <- data.frame(url = sprintf("http://h.test/%d", 1:3), a = 1:3)
  for (name in c("", NA)) {
    y <- data.frame(n = 11:13, url = x$url[3:1], b = 4:6)
    names(y)[[1L]] <- name
    for (type in setdiff(join_types, c("semi", "anti"))) {
      out <- get(sprintf("url_%s_join", type))(x, y, by = "url")
      expect_named(out, c("url.x", "a", name, "url.y", "b"))
      expect_identical(out[[3L]], if (type == "right") 11:13 else 13:11)
    }
  }
})

test_that("a missing name and the text \"NA\" are two columns", {
  named <- function(names, ...) {
    out <- data.frame(url = sprintf("http://h.test/%d", 1:2), ...)
    names(out)[-1L] <- names
    out
  }
  join <- function(...) unclass(url_left_join(..., by = "url"))
  text <- join(named(NA, a = 1:2), named("NA", b = 3:4))
  expect_named(text, c("url.x", NA, "url.y", "NA"))
  expect_identical(unname(text[c(2L, 4L)]), list(1:2, 3:4))
  missing <- join(named("NA", a = 1:2), named(NA, b = 3:4))
  expect_named(missing, c("url.x", "NA", "url.y", NA))
  expect_identical(unname(missing[c(2L, 4L)]), list(1:2, 3:4))
  both <- join(named("a", a = 1:2), named(c(NA, "NA"), b = 3:4, c = 5:6))
  expect_named(both, c("url.x", "a", "url.y", NA, "NA"))
  expect_identical(unname(both[-c(1L, 3L)]), list(1:2, 3:4, 5:6))
  key <- join(named(NA, a = 1:2), named("b", b = 3:4), key_name = "NA")
  expect_named(key, c("url.x", NA, "url.y", "b", "NA"))
  expect_identical(key[[2L]], 1:2)
  expect_s3_class(key[[5L]], "rurl_url_key")
})

# A table class with a say in its names, as data.table has (it makes up "V3" for
# a missing one) and sf (it keeps note of which column holds the geometry).
local({
  rename <- function(x, value) {
    attr(x, "main") <- value[match(attr(x, "main"), names(x))]
    value[is.na(value)] <- paste0("V", which(is.na(value)))
    attr(x, "names") <- value
    x
  }
  registerS3method("names<-", "rurl_test_table", rename, envir = baseenv())
})

test_that("the class of x names the columns of x, and none of y", {
  x <- structure(data.frame(url = sprintf("http://h.test/%d", 1:3), a = 1:3),
                 class = c("rurl_test_table", "data.frame"), main = "url")
  y <- data.frame(url = x$url, b = 4:6)
  names(y)[[2L]] <- NA
  y$og <- data.frame(title = letters[1:3], img = LETTERS[1:3])
  for (type in setdiff(join_types, c("semi", "anti"))) {
    for (key_name in c("V3", "V4")) {
      out <- get(sprintf("url_%s_join", type))(x, y, by = "url",
                                               key_name = key_name)
      expect_s3_class(out, "rurl_test_table")
      expect_named(out, c("url.x", "a", "url.y", NA, "og", key_name))
      expect_identical(attr(out, "main"), "url.x")
      expect_identical(out[[4L]], 4:6)
      expect_named(out[[5L]], c("title", "img"))
    }
  }
})

# A class that keeps a note of every column's name, as sf does in its `agr`.
local({
  assign_noted <- function(x, i, value) {
    out <- NextMethod()
    attr(out, "noted") <- names(out)
    out
  }
  registerS3method("[[<-", "rurl_noted_table", assign_noted, envir = baseenv())
})

test_that("the class of x sees the name of each column of y that has one", {
  x <- structure(data.frame(url = sprintf("http://h.test/%d", 1:3), a = 1:3),
                 class = c("rurl_noted_table", "data.frame"))
  y <- data.frame(url = x$url, b = 4:6)
  y$og <- data.frame(title = letters[1:3])
  for (type in setdiff(join_types, c("semi", "anti"))) {
    out <- get(sprintf("url_%s_join", type))(x, y, by = "url")
    expect_identical(attr(out, "noted"), c("url.x", "a", "url.y", "b", "og"))
    expect_named(out, attr(out, "noted"))
  }
})

test_that("a data.table takes no data frame or matrix column of y", {
  x <- structure(data.frame(url = "http://h.test/1", a = 1L),
                 class = c("data.table", "data.frame"))
  plain <- data.frame(url = x$url, b = 2L)
  nested <- wide <- plain
  nested$og <- data.frame(title = "t")
  wide$og <- cbind(1, 2)
  for (type in setdiff(join_types, c("semi", "anti"))) {
    join <- get(sprintf("url_%s_join", type))
    expect_error(join(x, nested, by = "url"), "can't hold.*`og` of `y`",
                 class = "rurl_url_join_input_error")
    expect_error(join(x, wide, by = "url"), "can't hold.*`og` of `y`",
                 class = "rurl_url_join_input_error")
    expect_identical(join(x, plain, by = "url")$b, 2L)
  }
  # These give back rows of `x` alone.
  expect_identical(url_semi_join(x, nested, by = "url")$a, 1L)
  expect_identical(url_anti_join(x, nested, by = "url")$a, integer())
})

test_that("a table that write.csv() wrote joins with itself", {
  x <- data.frame(url = sprintf("http://h.test/%d", 1:3), a = 1:3)
  file <- withr::local_tempfile()
  utils::write.csv(x, file)
  back <- utils::read.csv(file, check.names = FALSE)
  out <- url_inner_join(back, back, by = "url", key_name = "key")
  expect_named(out, c(".x", "url.x", "a.x", ".y", "url.y", "a.y", "key"))
  expect_identical(out[[4L]], 1:3)
})
