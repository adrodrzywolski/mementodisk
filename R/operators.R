#' Infix: evaluate expression and assign into a name with disk memoization
#'
#' \code{expr \%->\% name} evaluates \code{expr} and assigns into \code{name}
#' using [memo_assign_disk()]. Handy for pipeline-like syntax.
#'
#' @param expr An expression to evaluate (unquoted).
#' @param name A symbol (name) to assign into.
#'
#' @examples
#' \dontrun{
#' { 1 + 1 } %->% result
#' }
#' @export
`%->%` <- function(expr, name) {
  memo_assign_disk(deparse(substitute(name)), substitute(expr), envir = parent.frame())
  invisible(NULL)
}

#' Infix: assign into name from expression (leftwards)
#'
#' \code{name \%<-\% expr} is the leftwards variant of \code{\%->\%}.
#'
#' @inheritParams %->%
#' @export
`%<-%` <- function(name, expr) {
  memo_assign_disk(
    nm   = deparse(substitute(name)),
    expr = substitute(expr),
    envir = parent.frame()
  )
  invisible(NULL)
}

#' Infix: evaluate expression with explicit dependencies
#'
#' \code{expr \%->deps\% name} evaluates \code{expr} and assigns it into \code{name},
#' but allows explicit control over dependency tracking, cache directory and overwrite.
#'
#' @param deps Character vector of dependencies (object names or file paths).
#' @param cache_dir Cache directory (default "cache-memo").
#' @param overwrite Logical; force recompute even if cache hit is available.
#' @param include_fn_bodies Include fingerprints of referenced functions.
#' @inheritParams %->%
#'
#' @examples
#' \dontrun{
#' a <- 3
#' { a + 1 } %->deps% result(deps = "a")
#' }
#' @export
`%->deps%` <- function(expr, name, deps = character(),
                       cache_dir = "cache-memo", overwrite = FALSE,
                       include_fn_bodies = FALSE) {
  memo_assign_disk(deparse(substitute(name)), substitute(expr),
                   deps = deps, cache_dir = cache_dir, overwrite = overwrite,
                   include_fn_bodies = include_fn_bodies,
                   envir = parent.frame())
  invisible(NULL)
}