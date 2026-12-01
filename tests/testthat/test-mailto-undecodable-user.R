# RURL-gndbrpam: get_user() / get_host() of a mailto URL never hand back an
# undecodable octet (the RURL-otrpfhmq contract). They used to decompose the
# first recipient (ADR 0012 D7); since RURL-ezzhzoyf a mailto URL has no host
# or user under either standard (WHATWG URL Standard, opaque path state; RFC
# 3986 section 3), so every case here is NA. The cases stay, under both
# standards that accept a general scheme, alone and between neighbors, under
# LC_CTYPE C and under a UTF-8 LC_CTYPE, so no input brings the old
# extraction back.

uu_standards <- c("rfc3986", "whatwg")

uu_neighbors <- c("mailto:one@good.example.com",
                  "mailto:two@good.example.com?subject=hi")

uu_locales <- function() {
  utf8 <- hi_utf8_locale()
  c("C", if (!is.na(utf8)) utf8)
}

uu_in_ctype <- function(locale, code) {
  rurl_clear_caches()
  on.exit(rurl_clear_caches(), add = TRUE)
  withr::with_locale(c(LC_CTYPE = locale), force(code))
}

# What uu_parts() gives for every mailto URL.
uu_na <- list(user = NA_character_, host = NA_character_)

# `url`'s solo user and host, after checking that they are the same in every
# locale and standard, and that a batch with the neighbors keeps them and the
# neighbors' own values.
uu_parts <- function(url) {
  vals <- list()
  for (loc in uu_locales()) {
    for (std in uu_standards) {
      vals[[paste(loc, std)]] <- uu_in_ctype(loc, {
        urls <- c(uu_neighbors[1L], url, uu_neighbors[2L])
        user <- get_user(urls, url_standard = std,
                         scheme_acceptance = "general")
        host <- get_host(urls, url_standard = std,
                         scheme_acceptance = "general")
        label <- paste(url, loc, std)
        expect_identical(user[c(1L, 3L)], rep(NA_character_, 2L),
                         label = label)
        expect_identical(host[c(1L, 3L)], rep(NA_character_, 2L),
                         label = label)
        solo_user <- get_user(url, url_standard = std,
                              scheme_acceptance = "general")
        solo_host <- get_host(url, url_standard = std,
                              scheme_acceptance = "general")
        expect_identical(user[2L], solo_user, label = label)
        expect_identical(host[2L], solo_host, label = label)
        expect_true(is.na(solo_user) || validUTF8(solo_user), label = label)
        list(user = solo_user, host = solo_host)
      })
    }
  }
  for (k in names(vals)[-1L]) {
    expect_identical(vals[[k]], vals[[1L]], label = paste(url, k))
  }
  vals[[1L]]
}

test_that("a plain recipient gives no user and no host", {
  expect_identical(uu_parts("mailto:jane@b.com"),
                   uu_na)
})

test_that("a percent-encoded UTF-8 local part gives no user", {
  expect_identical(uu_parts("mailto:a%C3%A9@b.com"), uu_na)
})

test_that("an empty local part gives no user either", {
  expect_identical(uu_parts("mailto:@b.com"), uu_na)
})

test_that("no recipient decomposes", {
  expect_identical(uu_parts("mailto:x@y.com,a%E9@b.com"),
                   uu_na)
})

test_that("an undecodable domain is the NA host", {
  for (u in c("mailto:a@b%E9.com", "mailto:a@b%C3.com")) {
    expect_identical(uu_parts(u), uu_na,
                     label = u)
  }
})

# --- The old defect: get_user() handed back the raw octets ("a\xe9") ---------

test_that("an undecodable local part is the NA user", {
  for (u in c("mailto:a%E9@b.com", "mailto:a%C3@b.com",
              "mailto:%22a%E9%22@b.com", "mailto:a%E9@b.com?subject=hi")) {
    expect_identical(uu_parts(u), uu_na,
                     label = u)
  }
})

test_that("both halves undecodable is NA user and NA host", {
  expect_identical(uu_parts("mailto:a%E9@b%E9.com"),
                   uu_na)
})

test_that("an undecodable first recipient is the NA user, later ones aside", {
  expect_identical(uu_parts("mailto:a%E9@b.com,c@d.com"),
                   uu_na)
})

test_that("get_userinfo() is NA for an undecodable local part too", {
  for (std in uu_standards) {
    expect_identical(
      get_userinfo("mailto:a%E9@b.com", url_standard = std,
                   scheme_acceptance = "general"),
      NA_character_, label = std
    )
  }
})
