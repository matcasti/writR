#' Always returns the outermost expression
#'
#' @param x An expression from which to capture the outermost expression.
#' @param env The last environment in which to search `x`. Default is missing.
#' @param ... Currently not used.
#'
#' @source Adapted from Stack Overflow answer 26558733.
#' @returns The expression as written by the outermost caller.
#' @keywords internal

subs <- function(x, env, ...) {
  .call <- quote(substitute(x))
  .name <- eval(.call)

  .envs <- rev(x = sys.frames())
  if (!missing(env) && is.environment(env)) {
    to_enclos <- vapply(.envs, identical, env, FUN.VALUE = NA)
    to_enclos <- 1:which(to_enclos)
    .envs <- .envs[to_enclos]
  }

  for (i in .envs) {
    .call[[2]] <- .name
    .name <- eval(.call, i)
  }

  return(.name)
}

#' Get the deparsed value of the outermost expression
#'
#' @param x An expression from which to capture the outermost expression.
#' @param character.only whether to treat `x` as a character. Default is FALSE.
#' @param ... Currently not used.
#' @returns A character vector of column names, or `NULL`.
#' @keywords internal

deparser <- function(x, character.only = FALSE, ...) {
  if (missing(x)) return(NULL)

  if (isTRUE(character.only)) {
    x <- as.character(x)
    return(x)
  }

  x <- subs(x, env = parent.frame())

  # A column written as `data$col` or `data[["col"]]` gives its name, and
  # `c()` gives the names of each of its parts.
  .f <- function(i) {
    if (is.null(i)) return(NULL)
    if (is.call(i) && length(i) == 3L && (identical(i[[1L]], as.name("$")) ||
                                          identical(i[[1L]], as.name("[[")))) i <- i[[3L]]
    if (is.call(i) && identical(i[[1L]], as.name("c")))
      return(unlist(lapply(as.list(i)[-1L], .f)))
    if (!is.character(i)) i <- deparse(i)
    return(i)
  }

  if (is.call(x) && !identical(x[[1L]], as.name("$")) && !identical(x[[1L]], as.name("[["))) {
    if (identical(x[[1L]], as.name("c"))) return(.f(x))
    x <- as.list(x)[-1L]
    x <- lapply(x, .f)
    unlist(x)
  } else {
    .f(x)
  }
}
