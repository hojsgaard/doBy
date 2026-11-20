#' Select a range by position
#'
#' Select consecutive elements from a vector, observations from a time
#' series, or rows from a matrix or data frame. Both endpoints are inclusive
#' and use one-based positions.
#'
#' @param x A vector, matrix, data frame, or `ts` object.
#' @param start. The first position to include. Defaults to `1L`.
#' @param end. The last position to include. Defaults to `NROW(x)`.
#' @author Søren Højsgaard, \email{sorenh@@math.aau.dk}
#' @details
#' Supply whole-number positions satisfying
#' `1 <= start. <= end. <= NROW(x)`.
#' For a multivariate time series, positions refer to rows.
#'
#' @return The selected portion of `x`. Time series retain the original
#'   time index and frequency. Matrices and data frames retain their
#'   two-dimensional structure.
#'
#' @examples
#' select_range(lynx, start. = 1, end. = 4)
#' select_range(cars, start. = 1, end. = 4)
#' select_range(5 + (1:10), start. = 1, end. = 4)
#'
#' # Extract a single row and keep the matrix structure
#' m <- matrix(1:12, nrow = 4)
#' select_range(m, start. = 2, end. = 2)
#'
#' # Extract rows from a multivariate time series
#' select_range(EuStockMarkets, start. = 5, end. = 8)
#' @export
select_range <- function(x, start. = 1L, end. = NROW(x)) {
  if (is.ts(x)) {
    tt <- time(x)
    return(window(x, start = tt[start.], end = tt[end.]))
  }

  rows <- seq.int(start., end.)

  if (is.matrix(x) || is.data.frame(x)) {
    return(x[rows, , drop = FALSE])
  }

  x[rows]
}
