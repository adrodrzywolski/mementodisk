#' Keep only the latest cache entry per logical object name
#'
#' Reads the internal index (\code{.memo_index.rds}) and prunes the cache so that
#' only the most recent entry per object name remains.
#'
#' @param cache_dir Cache directory (default "cache-memo").
#' @return Invisibly returns TRUE.
#' @export
memo_cache_keep_latest_per_name <- function(cache_dir = "cache-memo") {
  if (!dir.exists(cache_dir)) return(invisible(TRUE))
  disk <- cachem::cache_disk(cache_dir)
  idx <- .read_index(cache_dir)
  for (nm in names(idx)) {
    rec <- idx[[nm]]
    if (length(rec) <= 1) next
    ord <- order(vapply(rec, `[[`, as.POSIXct(NA), "when"), decreasing = TRUE)
    rec <- rec[ord]
    drop_keys <- vapply(rec[-1], `[[`, "", "key")
    for (k in drop_keys) {
      try(disk$remove(k), silent = TRUE)
    }
    idx[[nm]] <- list(rec[[1]])
  }
  .write_index(idx, cache_dir)
  invisible(TRUE)
}

#' Keep the N most recent entries per logical object name
#'
#' @param n Integer; how many entries to keep (minimum 1).
#' @param cache_dir Cache directory (default "cache-memo").
#' @return Invisibly returns TRUE.
#' @export
memo_cache_keep_n_per_name <- function(n = 2L, cache_dir = "cache-memo") {
  n <- as.integer(n); if (n < 1L) n <- 1L
  if (!dir.exists(cache_dir)) return(invisible(TRUE))
  disk <- cachem::cache_disk(cache_dir)
  idx <- .read_index(cache_dir)
  for (nm in names(idx)) {
    rec <- idx[[nm]]
    if (length(rec) <= n) next
    ord <- order(vapply(rec, `[[`, as.POSIXct(NA), "when"), decreasing = TRUE)
    rec <- rec[ord]
    drop_keys <- vapply(rec[(n+1):length(rec)], `[[`, "", "key")
    for (k in drop_keys) try(disk$remove(k), silent = TRUE)
    idx[[nm]] <- rec[seq_len(n)]
  }
  .write_index(idx, cache_dir)
  invisible(TRUE)
}

#' Prune older cache entries for a specific logical object name
#'
#' @param name Character; logical object name (as used in \code{memo_assign_disk}).
#' @param keep_n Integer; how many newest entries to keep (minimum 1).
#' @param cache_dir Cache directory (default "cache-memo").
#' @return Invisibly returns TRUE.
#' @export
memo_cache_prune_name <- function(name, keep_n = 1L, cache_dir = "cache-memo") {
  keep_n <- as.integer(keep_n); if (keep_n < 1L) keep_n <- 1L
  if (!dir.exists(cache_dir)) return(invisible(TRUE))
  disk <- cachem::cache_disk(cache_dir)
  idx <- .read_index(cache_dir)
  rec <- idx[[name]]
  if (is.null(rec) || length(rec) <= keep_n) return(invisible(TRUE))
  ord <- order(vapply(rec, `[[`, as.POSIXct(NA), "when"), decreasing = TRUE)
  rec <- rec[ord]
  drop_keys <- vapply(rec[(keep_n+1):length(rec)], `[[`, "", "key")
  for (k in drop_keys) try(disk$remove(k), silent = TRUE)
  idx[[name]] <- rec[seq_len(keep_n)]
  .write_index(idx, cache_dir)
  invisible(TRUE)
}

#' Reset the entire memo cache (DANGEROUS)
#'
#' @param cache_dir Cache directory (default "cache-memo").
#' @return Invisibly returns TRUE.
#' @export
memo_cache_reset <- function(cache_dir = "cache-memo") {
  if (dir.exists(cache_dir)) cachem::cache_disk(cache_dir)$reset()
  invisible(TRUE)
}