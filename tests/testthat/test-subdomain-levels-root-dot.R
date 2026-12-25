# `subdomain_levels_to_keep` keeps the dot at the end of a host, as every other
# option does (#92). `h.com.` and `h.com` are two hosts (WHATWG URL section 3.1;
# RFC 3986 section 3.2.2).

test_that("the root dot stays, whatever is trimmed", {
  url <- paste0(
    "http://", c("shop.h.com.", "a.shop.h.com.", "www.a.shop.h.com.", "h.com.",
                 "shop.h.com"), "/"
  )
  want <- list(
    c("h.com.", "h.com.", "www.h.com.", "h.com.", "h.com"),
    c("shop.h.com.", "shop.h.com.", "www.shop.h.com.", "h.com.", "shop.h.com"),
    c("shop.h.com.", "a.shop.h.com.", "www.a.shop.h.com.", "h.com.",
      "shop.h.com")
  )
  for (standard in c("whatwg", "rfc3986")) {
    for (level in 0:2) {
      expect_identical(
        get_clean_url(
          url, subdomain_levels_to_keep = level, url_standard = standard
        ),
        paste0("http://", want[[level + 1L]], "/"),
        info = paste(standard, level)
      )
    }
  }
})
