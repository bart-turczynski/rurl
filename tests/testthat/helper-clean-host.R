# Host policy pins belong to clean_url (#5). Read its spelling directly
# for these HTTP(S) fixtures without ports, avoiding another normalization.
clean_url_host <- function(parsed) {
  sub("^https?://([^/]*).*", "\\1", parsed$clean_url)
}
