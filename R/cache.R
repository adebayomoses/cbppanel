#' Manage the download cache
#'
#' Processed downloads are cached as `.rds` files so that a panel can be
#' rebuilt offline and so that a data vintage stays pinned until you refresh
#' it. `cbp_cache_dir()` returns the cache directory, `cbp_cache_list()` lists
#' cached downloads and `cbp_cache_clear()` deletes them.
#'
#' The cache directory defaults to `tools::R_user_dir("cbppanel", "cache")`
#' and can be changed with `options(cbppanel.cache_dir = "path")`.
#'
#' @return `cbp_cache_dir()`: a path. `cbp_cache_list()`: a data frame with
#'   `file`, `source`, `retrieved` and `size_kb`. `cbp_cache_clear()`: the
#'   number of files removed, invisibly.
#' @name cache
#' @examples
#' cbp_cache_dir()
NULL

#' @rdname cache
#' @export
cbp_cache_dir <- function() {
  getOption("cbppanel.cache_dir",
            tools::R_user_dir("cbppanel", which = "cache"))
}

#' @rdname cache
#' @export
cbp_cache_list <- function() {
  files <- list.files(cbp_cache_dir(), pattern = "\\.rds$",
                      full.names = TRUE)
  if (length(files) == 0) {
    return(data.frame(file = character(), source = character(),
                      retrieved = character(), size_kb = numeric()))
  }
  meta <- lapply(files, function(f) {
    obj <- tryCatch(readRDS(f), error = function(e) NULL)
    c(or_default(attr(obj, "cbp_source"), NA_character_),
      or_default(attr(obj, "cbp_retrieved"), NA_character_))
  })
  data.frame(
    file = basename(files),
    source = vapply(meta, `[`, "", 1),
    retrieved = vapply(meta, `[`, "", 2),
    size_kb = round(file.size(files) / 1024, 1),
    stringsAsFactors = FALSE
  )
}

#' @rdname cache
#' @export
cbp_cache_clear <- function() {
  files <- list.files(cbp_cache_dir(), pattern = "\\.rds$",
                      full.names = TRUE)
  unlink(files)
  cli::cli_inform("Removed {length(files)} cached file{?s}.")
  invisible(length(files))
}

cache_path <- function(key) {
  file.path(cbp_cache_dir(), paste0(key, ".rds"))
}

cache_get <- function(key) {
  path <- cache_path(key)
  if (!file.exists(path)) {
    return(NULL)
  }
  tryCatch(readRDS(path), error = function(e) NULL)
}

cache_set <- function(key, value) {
  dir <- cbp_cache_dir()
  ok <- tryCatch({
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    saveRDS(value, cache_path(key))
    TRUE
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (!ok) {
    cli::cli_warn("Could not write to the cache directory {.path {dir}}.")
  }
  invisible(value)
}

# Run `fetch()` unless a cached copy exists. The value gets "cbp_source" and
# "cbp_retrieved" attributes so vintages can be reported later.
with_cache <- function(key, source, fetch, cache = TRUE, refresh = FALSE) {
  if (cache && !refresh) {
    hit <- cache_get(key)
    if (!is.null(hit)) {
      return(hit)
    }
  }
  value <- fetch()
  attr(value, "cbp_source") <- source
  attr(value, "cbp_retrieved") <- now_utc()
  if (cache) {
    cache_set(key, value)
  }
  value
}
