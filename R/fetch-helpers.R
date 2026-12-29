# Helpers for pages that download live data when the site is rendered.
#
# The publish workflow renders every page on a schedule. A single dropped
# download (AFL Tables data on GitHub, or the Squiggle API) used to fail the
# whole publish. These helpers retry a few times and return NULL if the data
# still can't be fetched, so a page can show a short note instead of erroring.

with_retry <- function(f, tries = 3, wait = 10, what = "data") {
  for (i in seq_len(tries)) {
    out <- tryCatch(f(), error = function(e) {
      message("Fetching ", what, " failed (try ", i, " of ", tries, "): ",
              conditionMessage(e))
      NULL
    })
    if (!is.null(out)) return(out)
    if (i < tries) Sys.sleep(wait)
  }
  NULL
}

# Read a CSV from a URL, retrying on failure. Returns NULL if every try fails.
read_csv_retry <- function(url, ..., tries = 3, wait = 10) {
  with_retry(
    function() readr::read_csv(url, ...),
    tries = tries, wait = wait, what = basename(url)
  )
}

# Read JSON from a URL, retrying on failure. Returns NULL if every try fails.
read_json_retry <- function(url, ..., tries = 3, wait = 10) {
  with_retry(
    function() jsonlite::fromJSON(url, ...),
    tries = tries, wait = wait, what = url
  )
}

# Shown in place of a page's tables when its data couldn't be fetched.
data_unavailable_note <- function() {
  htmltools::p(htmltools::em(
    "The data for this page couldn't be loaded when the site was last",
    "updated. It should be back after the next update."
  ))
}
