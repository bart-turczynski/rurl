# TRUE when the installed punycoder keeps empty labels under the all-relaxed
# flags, as UTS #46 section 4.2 step 4 does without VerifyDnsLength. punycoder
# shipped that change with profile revision -v3 (its ADR-018), so the profile
# token, not the version number, tells a build that carries it from one that
# does not: development builds numbered 1.3.0.9000 exist on both sides of the
# change (RURL-tsmevksk).
punycoder_keeps_empty_labels <- function() {
  revision <- punycoder_revision()
  !is.na(revision) && revision >= 3L
}

# The revision N of the installed punycoder's `...-vN` profile token, or NA.
punycoder_revision <- function() {
  profile <- punycoder::normalization_profile_info()$profile
  revision <- sub("^uts46-nontransitional-std3-v([0-9]+).*$", "\\1", profile)
  suppressWarnings(as.integer(revision))
}

# TRUE when the installed punycoder applies UTS #46 section 4.1 criterion 4:
# with CheckHyphens off, a decoded label must not itself begin with "xn--"
# (punycoder#16). rurl checks that itself for its diagnostic, so both answers
# are right (#75). U+00E4 behind "xn--" is the witness.
punycoder_rejects_nested_ace <- function() {
  is.na(punycoder::host_normalize(
    "xn--xn---ooa",
    check_hyphens = FALSE, use_std3 = FALSE, verify_dns_length = FALSE
  ))
}
