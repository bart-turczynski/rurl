# The built-in list of trackers knows the names that Google and HubSpot add to
# links in product listings, between two sites, and in ads (#120).

url <- paste0(
  "https://shop.test/p?id=7&srsltid=AfmB&_ga=1.199239214.162&hsa_acc=1",
  "&hsa_cam=2&HSA_Ver=3&size=4"
)

test_that("srsltid, _ga and hsa_* are known trackers", {
  kept <- "https://shop.test/p?id=7&size=4"
  expect_identical(tidy_url(url, query = "drop_trackers"), kept)
  expect_identical(get_clean_url(url, query_handling = "filter"), kept)
  expect_identical(get_query(url, query_handling = "filter"), "id=7&size=4")
  counted <- query_param_summary(url)
  expect_identical(counted$param[!counted$would_drop], c("id", "size"))
  expect_message(tidy_url(url), "including: id, size.", fixed = TRUE)
})

test_that("names that only look alike stay", {
  other <- "https://shop.test/p?_gallery=1&hsa=2&ga=3&srsltid2=4"
  expect_identical(tidy_url(other, query = "drop_trackers"), other)
})
