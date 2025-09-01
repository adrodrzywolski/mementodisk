#' @keywords internal
#' @noRd
.resolve_target_env <- function(envir) {
  te <- try(topenv(envir), silent = TRUE)
  if (inherits(te, "try-error") || identical(te, emptyenv()) || isNamespace(te)) .GlobalEnv else te
}

#' @keywords internal
#' @noRd
.ast_hash  <- function(expr) digest::digest(serialize(expr, NULL), algo = "xxhash64")

#' @keywords internal
#' @noRd
.obj_hash  <- function(x)    digest::digest(x, algo = "xxhash64")

#' @keywords internal
#' @noRd
.fn_fingerprints <- function(sexpr, envir) {
  syms <- unique(all.names(sexpr, functions = TRUE))
  fps  <- vapply(syms, function(s) {
    if (!exists(s, envir = envir, inherits = TRUE)) return(NA_character_)
    obj <- get(s, envir = envir)
    if (is.function(obj)) {
      digest::digest(list(body = body(obj), formals = formals(obj)), algo = "xxhash64")
    } else NA_character_
  }, character(1))
  paste(na.omit(fps), collapse = ";")
}

#' @keywords internal
#' @noRd
.memo_dep_sig <- function(deps = character(), envir = parent.frame()) {
  if (length(deps) == 0) return("")
  paste(vapply(deps, function(d) {
    if (exists(d, envir = envir, inherits = TRUE)) {
      paste0("obj:", d, ":", .obj_hash(get(d, envir = envir)))
    } else if (file.exists(d)) {
      fi <- file.info(d); paste0("file:", d, ":", fi$mtime, ":", fi$size)
    } else paste0("sym:", d, ":NA")
  }, character(1)), collapse = ";")
}

#' @keywords internal
#' @noRd
.index_path <- function(cache_dir) file.path(cache_dir, ".memo_index.rds")

#' @keywords internal
#' @noRd
.read_index <- function(cache_dir) {
  fp <- .index_path(cache_dir)
  if (file.exists(fp)) tryCatch(readRDS(fp), error = function(e) list()) else list()
}

#' @keywords internal
#' @noRd
.write_index <- function(idx, cache_dir) {
  fp <- .index_path(cache_dir)
  saveRDS(idx, fp)
  invisible(TRUE)
}

#' @keywords internal
#' @noRd
.touch_index <- function(cache_dir, name, key, path_hint = NULL) {
  idx <- .read_index(cache_dir)
  rec <- idx[[name]]
  now <- Sys.time()
  entry <- list(key = key, when = now, path = path_hint)
  if (is.null(rec)) rec <- list(entry) else rec <- c(rec, list(entry))
  idx[[name]] <- rec
  .write_index(idx, cache_dir)
}