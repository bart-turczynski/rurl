# Which file names are index pages: `index` or `default` with an ending that
# servers use for one, and nothing behind it (#126).

index_endings <- c(
  "html", "htm", "xhtml", "shtml", "php", paste0("php", 3:8), "phtml", "asp",
  "aspx", "jsp", "jsf", "do", "cfm", "cgi", "pl", "py"
)

test_that("an index page goes, in any letter case", {
  names <- c(outer(c("index.", "default."), index_endings, paste0))
  names <- c(names, chartr("abcdefghijklmnopqrstuvwxyz",
                           "ABCDEFGHIJKLMNOPQRSTUVWXYZ", names),
             "Default.aspx", "Index.pHp5")
  for (tail in c("", "/")) {
    url <- paste0("https://h.test/a/", names, tail)
    expect_identical(tidy_url(url), rep("https://h.test/a", length(url)))
    expect_identical(get_clean_url(url, index_page_handling = "strip"),
                     rep("https://h.test/a/", length(url)))
  }
  expect_identical(tidy_url(paste0("https://h.test/", names)),
                   rep("https://h.test", length(names)))
})

test_that("a feed, a script, a picture or a copy keeps its name", {
  path <- c(
    "/blog/index.xml", "/app/index.js", "/img/default.png", "/a/default.zip",
    "/a/index.css", "/a/index.json", "/a/index.2024-report.pdf",
    "/a/index.html.bak", "/a/index.php~", "/a/index.php9", "/a/index.php56",
    "/a/index.htmlx", "/a/index.", "/a/index", "/a/default",
    "/a/index.html;v=1", "/a/myindex.html", "/a/index-html", "/a/index.%68tml"
  )
  url <- paste0("https://h.test", path)
  expect_identical(tidy_url(url), url)
  expect_identical(get_clean_url(url, index_page_handling = "strip"), url)
  expect_identical(
    get_clean_url(url, index_page_handling = "strip", url_standard = "rfc3986",
                  path_encoding = "keep")[seq_len(length(url) - 1L)],
    url[-length(url)]
  )
})
