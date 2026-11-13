cbp_user_agent <- function() {
  paste0("cbppanel/", utils::packageVersion("cbppanel"),
         " (https://github.com/adebayomoses/cbppanel)")
}

# All network traffic goes through here so tests can mock a single function.
# Downloads `url` to the file `dest` and returns `dest` invisibly.
download_file <- function(url, dest, what) {
  req <- httr2::request(url)
  req <- httr2::req_user_agent(req, cbp_user_agent())
  req <- httr2::req_timeout(req, 1800)
  transient <- function(resp) {
    httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504)
  }
  req <- httr2::req_retry(req, max_tries = 3, is_transient = transient)
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  tryCatch(
    httr2::req_perform(req, path = dest),
    error = function(e) {
      unlink(dest)
      cli::cli_abort(
        c("Could not download {what}.",
          x = conditionMessage(e),
          i = "Check your internet connection, or use cached data."),
        class = "cbppanel_http_error", parent = e
      )
    }
  )
  invisible(dest)
}
