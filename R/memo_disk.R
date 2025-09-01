#' Disk-backed memoized assignment
#'
#' Evaluate an expression, store its value in a disk cache (via \pkg{cachem}),
#' and assign it into an object in the target environment. Reuses a previously
#' cached value when the expression AST and dependency signature are unchanged
#' (and, optionally, when function bodies referenced by the expression are unchanged).
#'
#' @param nm Character scalar: name of the target object to assign into.
#' @param expr Expression to evaluate. Usually passed unquoted via \code{substitute()}.
#' @param deps Character vector of dependency names (objects or file paths). Each
#'   object dependency is hashed by value; each file dependency contributes its
#'   modification time and size. Unknown names are recorded as \code{"sym:...:NA"}.
#' @param cache_dir Directory for the disk cache. Default \code{"cache-memo"}.
#' @param overwrite Logical. If \code{TRUE}, force re-evaluation even if a cache
#'   hit is available. Default \code{FALSE}.
#' @param include_fn_bodies Logical. If \code{TRUE}, include fingerprints of any
#'   functions referenced inside \code{expr} (based on body + formals) in the cache key.
#'   This protects against stale caches when helper functions change. Default \code{FALSE}.
#' @param envir Environment for evaluating \code{expr}. Defaults to \code{parent.frame()}.
#'
#' @return (Invisibly) the assigned value. Also attaches attributes \code{.memo_*}
#'   describing the cache key and metadata.
#'
#' @details
#' The cache key is the digest of a list containing: the unevaluated expression,
#' the dependency signature, the current R version (as a string), and, optionally,
#' the function-body fingerprint string. A small index file \code{.memo_index.rds}
#' within \code{cache_dir} tracks historical keys per logical object name, enabling
#' pruning functions.
#'
#' @examples
#' \dontrun{
#' # Basic usage
#' x <- NULL
#' memo_assign_disk("x", { Sys.sleep(1); 1 + 1 })
#' x
#'
#' # Respect dependencies (object + file)
#' a <- 10
#' memo_assign_disk("y", { a + 1 }, deps = "a")
#'
#' # Force include function-body changes
#' helper <- function(z) z * 2
#' memo_assign_disk("z", helper(21), include_fn_bodies = TRUE)
#' }
#'
#' @export
memo_assign_disk <- function(nm, expr,
                             deps = character(),
                             cache_dir = "cache-memo",
                             overwrite = FALSE,
                             include_fn_bodies = FALSE,
                             envir = parent.frame()) {
  nm <- as.character(nm)
  target_env <- .resolve_target_env(envir)
  sexpr <- if (is.language(expr) || is.expression(expr)) expr else substitute(expr)

  expr_fp <- .ast_hash(sexpr)
  fn_fp   <- if (include_fn_bodies) .fn_fingerprints(sexpr, envir) else ""
  deps_sig <- .memo_dep_sig(deps, envir = envir)

  if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE)
  disk <- cachem::cache_disk(cache_dir)
  key  <- digest::digest(list(expr = sexpr, deps = deps_sig, R = as.character(getRversion()), fn = fn_fp))

  # 1) If not overwriting, prefer in-memory match with matching metadata
  if (!overwrite && exists(nm, envir = target_env, inherits = FALSE)) {
    cur <- get(nm, envir = target_env, inherits = FALSE)
    if (identical(attr(cur, ".memo_expr_fp"),  expr_fp) &&
        identical(attr(cur, ".memo_deps_sig"), deps_sig) &&
        (!include_fn_bodies || identical(attr(cur, ".memo_fn_fp"), fn_fp))) {
      return(invisible(cur))
    }
  }
  # 2) If not overwriting, try disk using the same key
  if (!overwrite && disk$exists(key)) {
    val <- disk$get(key)
    attr(val, ".memo_expr_fp")  <- expr_fp
    attr(val, ".memo_deps_sig") <- deps_sig
    if (include_fn_bodies) attr(val, ".memo_fn_fp") <- fn_fp
    attr(val, ".memo_target")   <- nm
    attr(val, ".memo_key")      <- key
    assign(nm, val, envir = target_env)
    .touch_index(cache_dir, nm, key)
    return(invisible(val))
  }

  # 3) Evaluate and store
  val <- eval(sexpr, envir = envir)
  attr(val, ".memo_expr_fp")  <- expr_fp
  attr(val, ".memo_deps_sig") <- deps_sig
  if (include_fn_bodies) attr(val, ".memo_fn_fp") <- fn_fp
  attr(val, ".memo_target")   <- nm
  attr(val, ".memo_key")      <- key

  disk$set(key, val)
  assign(nm, val, envir = target_env)
  .touch_index(cache_dir, nm, key)
  invisible(val)
}