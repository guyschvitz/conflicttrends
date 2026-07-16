#' Get Integer Ranks for a Vector
#'
#' Ranks a numeric vector using a specified tie method and returns integers.
#' NA values receive NA ranks. Under "first", ties are resolved by the order of
#' \code{x}, so callers must sort the data beforehand if a specific tie-breaking
#' order is required.
#'
#' @param x A numeric vector.
#' @param tie.method Character. One of "min", "dense", "first".
#' @param descending Logical. If TRUE, rank 1 is the highest value.
#' @return An integer vector of ranks, the same length as \code{x}.
#' @export
#' @examples
#' getRankVector(x = c(10, 10, 8), tie.method = "min", descending = TRUE)
getRankVector <- function(x, tie.method = "min", descending = TRUE) {

  if (!is.numeric(x)) {
    stop("Argument 'x' must be numeric, got ", class(x)[1])
  }
  if (!tie.method %in% c("min", "dense", "first")) {
    stop("Argument 'tie.method' must be one of 'min', 'dense', 'first', got '",
         tie.method, "'")
  }

  order.vec <- if (descending) {dplyr::desc(x)} else {x}

  rank.vec <- switch(
    tie.method,
    min   = dplyr::min_rank(order.vec),
    dense = dplyr::dense_rank(order.vec),
    first = dplyr::row_number(order.vec)
  )

  ## Guard against a silently lossy cast: any non-integer rank means the
  ## ranking function did not behave as documented and should surface loudly.
  non.integer.vec <- rank.vec[!is.na(rank.vec) & rank.vec != round(rank.vec)]
  if (length(non.integer.vec) > 0) {
    stop("Ranking produced ", length(non.integer.vec),
         " non-integer value(s), e.g. ", non.integer.vec[1],
         ". This indicates an unexpected ranking method.")
  }

  out.vec <- as.integer(rank.vec)
  return(out.vec)
}
