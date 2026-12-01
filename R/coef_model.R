#' Extract a model coefficient table
#'
#' @param x A fitted model object.
#' @param ... Additional arguments passed to methods (currently unused).
#' @param stars Logical; add a column of significance symbols?
#' @param conf.int Logical; include two-sided Wald confidence intervals?
#' @param level Confidence level, strictly between zero and one.
#'
#' @return A data.frame with columns term, estimate, std.error, statistic,
#'   df, p.value and component, optionally stars, and optionally
#'   conf.low and conf.high. For asymptotic
#'   normal tests, df is Inf. The component column is "reg" for regression
#'   coefficients and "arima" for AR and MA coefficients. For lme objects
#'   only fixed effects are returned. The Arima method attaches the
#'   nonseasonal and seasonal orders as the attribute "arima.order".
#'   Fixed ARIMA coefficients have missing standard errors and test results.
#'
#' @details The statistic and p-value follow the fitted model's coefficient
#'   tests. For Arima models these are asymptotic Wald z-tests. Differencing
#'   orders are model specifications, not estimated coefficients.
#'   The table omits aliased coefficients when the model summary omits them.
#'   Other model parameters, such as variance components or correlation
#'   structure parameters in gls and lme, are not included.
#'   Significance symbols use the conventional cutpoints 0.001, 0.01,
#'   0.05 and 0.1. Tests are two-sided and unadjusted for multiplicity.
#'   Confidence intervals use the same reference distribution as the
#'   coefficient tests: Student t with the reported degrees of freedom,
#'   or standard normal for infinite degrees of freedom. These are
#'   Wald intervals, not profile likelihood intervals.
#'
#' @author Søren Højsgaard, \email{sorenh@@math.aau.dk}
#' @examples
#' ## Linear regression: Student t tests
#' fit <- lm(mpg ~ wt + hp, data = mtcars)
#' coef_table(fit)
#' coef_table(fit, stars = TRUE, conf.int = TRUE, level = 0.95)
#'
#' ## Generalized linear model: asymptotic z tests
#' fit <- glm(am ~ wt + hp, data = mtcars, family = binomial())
#' coef_table(fit, conf.int = TRUE, level = 0.90)
#'
#' ## Generalized least squares with serially correlated errors
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   dat <- data.frame(y = as.numeric(Nile), time = seq_along(Nile))
#'   fit <- nlme::gls(y ~ time, data = dat,
#'                    correlation = nlme::corAR1(form = ~ time))
#'   coef_table(fit)
#'
#'   ## Linear mixed model: fixed effects and term-specific t tests
#'   fit <- nlme::lme(distance ~ age * Sex,
#'                    random = ~ 1 | Subject, data = nlme::Orthodont)
#'   coef_table(fit, stars = TRUE)
#' }
#'
#' ## ARIMA: asymptotic Wald z tests
#' fit <- stats::arima(Nile, order = c(1, 1, 0))
#' ct <- coef_table(fit)
#' ct
#' attr(ct, "arima.order")
#'
#' ## Regression with AR(1) errors
#' if (requireNamespace("forecast", quietly = TRUE)) {
#'   x <- seq_along(Nile)
#'   fit <- forecast::Arima(Nile, order = c(1, 0, 0), xreg = x)
#'   ct <- coef_table(fit, stars = TRUE)
#'   ct
#'   subset(ct, component == "reg")
#' }
#'
#' ## Seasonal ARIMA: differencing orders are stored separately
#' fit <- stats::arima(log(AirPassengers), order = c(0, 1, 1),
#'                     seasonal = list(order = c(0, 1, 1), period = 12))
#' ct <- coef_table(fit)
#' ct
#' attr(ct, "arima.order")
#' @export
coef_table <- function(x, ..., stars = FALSE, conf.int = FALSE, level = 0.95) {
  UseMethod("coef_table")
}

# Internal constructor: one schema for all supported models.
.coef_table_build <- function(term, estimate, std.error, statistic,
                              df, p.value, component = "reg",
                              stars = FALSE, conf.int = FALSE, level = 0.95) {
  n <- length(estimate)
  out <- data.frame(
    term      = as.character(term),
    estimate  = as.numeric(estimate),
    std.error = as.numeric(std.error),
    statistic = as.numeric(statistic),
    df        = rep_len(as.numeric(df), n),
    p.value   = as.numeric(p.value),
    component = rep_len(component, n),
    stringsAsFactors = FALSE
  )
  if (stars && n == 0L) out$stars <- character()
  if (stars && n > 0L) {
    out$stars <- as.character(stats::symnum(
      out$p.value, corr = FALSE, na = FALSE,
      cutpoints = c(0, .001, .01, .05, .1, 1),
      symbols = c("***", "**", "*", ".", " ")
    ))
    out$stars[is.na(out$p.value)] <- NA_character_
  }
  if (conf.int) {
    stopifnot(is.numeric(level), length(level) == 1L,
              is.finite(level), level > 0, level < 1)
    critical <- stats::qt((1 - level) / 2, df = out$df,
                          lower.tail = FALSE)
    margin <- critical * out$std.error
    out$conf.low <- out$estimate - margin
    out$conf.high <- out$estimate + margin
  }
  out
}

#' @rdname coef_table
#' @export
coef_table.lm <- function(x, ..., stars = FALSE, conf.int = FALSE, level = 0.95) {
  tab <- summary(x)$coefficients
  .coef_table_build(rownames(tab), tab[, 1], tab[, 2], tab[, 3],
                    stats::df.residual(x), tab[, 4], stars = stars, conf.int = conf.int, level = level)
}

#' @rdname coef_table
#' @export
coef_table.glm <- function(x, ..., stars = FALSE, conf.int = FALSE, level = 0.95) {
  tab <- summary(x)$coefficients
  df <- if (colnames(tab)[3L] == "z value") Inf else stats::df.residual(x)
  .coef_table_build(rownames(tab), tab[, 1], tab[, 2], tab[, 3],
                    df, tab[, 4], stars = stars, conf.int = conf.int, level = level)
}

#' @rdname coef_table
#' @export
coef_table.gls <- function(x, ..., stars = FALSE, conf.int = FALSE, level = 0.95) {
  tab <- summary(x)$tTable
  df <- x$dims$N - x$dims$p
  .coef_table_build(rownames(tab), tab[, 1], tab[, 2], tab[, 3],
                    df, tab[, 4], stars = stars, conf.int = conf.int, level = level)
}

#' @rdname coef_table
#' @export
coef_table.lme <- function(x, ..., stars = FALSE, conf.int = FALSE, level = 0.95) {
  tab <- summary(x)$tTable
  .coef_table_build(rownames(tab), tab[, "Value"], tab[, "Std.Error"],
                    tab[, "t-value"], tab[, "DF"], tab[, "p-value"],
                    stars = stars, conf.int = conf.int, level = level)
}

#' @rdname coef_table
#' @export
coef_table.Arima <- function(x, ..., stars = FALSE, conf.int = FALSE, level = 0.95) {
  b <- stats::coef(x)
  n <- length(b)
  term <- names(b)
  if (is.null(term)) term <- rep("", n)
  bad <- is.na(term) | !nzchar(term)
  term[bad] <- paste0("coef", which(bad))
  ## term <- make.unique(term)
  term[term == "intercept"] <- "(Intercept)"
  term <- make.unique(term)
  

  # stats::arima stores covariance only for freely estimated coefficients.
  # Use mask to align it with the full coefficient vector.
  free <- if (is.logical(x$mask) && length(x$mask) == n) {
    which(x$mask)
  } else {
    seq_len(n)
  }
  se <- rep(NA_real_, n)
  V <- x$var.coef
  if (is.matrix(V) && nrow(V) == length(free) &&
      ncol(V) == length(free)) {
    se[free] <- sqrt(diag(V))
  } else if (is.matrix(V) && nrow(V) == n && ncol(V) == n) {
    se[free] <- sqrt(diag(V)[free])
  }

  z <- rep(NA_real_, n)
  ok <- is.finite(se) & se > 0
  z[ok] <- b[ok] / se[ok]
  p <- 2 * stats::pnorm(-abs(z))

  # arma stores (p, q, P, Q, period, d, D).
  # AR/MA coefficients precede regression coefficients in the fitted model.
  component <- rep("reg", n)
  a <- x$arma
  if (length(a) >= 7L) {
    component[seq_len(min(n, sum(a[1:4])))] <- "arima"
  } else {
    component[grepl("^(ar|ma|sar|sma)[0-9]+$", term)] <- "arima"
  }

  out <- .coef_table_build(term, b, se, z, Inf, p, component, stars = stars,
                           conf.int = conf.int, level = level)
  if (length(a) >= 7L) {
    attr(out, "arima.order") <- stats::setNames(
      a[c(1, 6, 2, 3, 7, 4, 5)],
      c("p", "d", "q", "P", "D", "Q", "period")
    )
  }
  out
}

#' Test coefficients against hypothesized values
#'
#' @description
#' Perform individual two-sided Wald tests using a table of coefficient
#' estimates and standard errors.
#'
#' @param x A data frame with columns \code{term}, \code{estimate}, and
#'   \code{std.error}, such as the output of \code{\link{coef_table}()}.
#'   A coefficient table returned by \code{broom::tidy()} can also be used.
#' @param null Finite numeric values specifying the null hypotheses.
#'   An unnamed scalar is used for every coefficient. An unnamed vector
#'   must supply one value per row, in table order. A named vector is
#'   matched to \code{term}. Its names must be distinct and present in
#'   \code{term}. Terms omitted from a named vector are tested against zero.
#' @param df Degrees of freedom for the reference distribution. Supply
#'   a scalar or one value per row, in table order. An explicit value
#'   takes precedence over the \code{df} column of \code{x}. If \code{NULL},
#'   use that column when present and \code{Inf} otherwise. Use \code{Inf}
#'   for standard normal tests.
#'
#' @details
#' For each row, the test statistic is the estimate minus its hypothesized
#' value, divided by its standard error. The two-sided p-value is computed
#' from Student's t distribution with the specified degrees of freedom.
#' Infinite degrees of freedom give the standard normal reference
#' distribution. The p-values are unadjusted for multiple testing.
#'
#' For a tidied \code{lm} fit, supply \code{df.residual(fit)} to recover
#' the usual t reference distribution when the table has no \code{df}
#' column. For a joint test of several coefficients, see
#' \code{\link{esticon}()}.
#'
#' @return
#' A data frame with the same rows as \code{x}. The columns \code{df},
#' \code{null}, \code{statistic}, and \code{p.value} are added or updated.
#' If \code{x} contains a \code{stars} column, it is recomputed from
#' the new p-values. Any supplied confidence limits are carried through
#' as intervals for the coefficients themselves.
#'
#' @seealso \code{\link{coef_table}()}, \code{\link{esticon}()}
#' @author Søren Højsgaard, \email{sorenh@@math.aau.dk}
#'
#' @examples
#' fit <- lm(mpg ~ wt + hp, data = mtcars)
#' tab <- coef_table(fit, conf.int = TRUE, stars = TRUE)
#'
#' # Use the degrees of freedom already in the table
#' coef_test(tab)
#'
#' # Supply null values in row order
#' coef_test(tab, null = c(30, -3, 0))
#'
#' # Match by term. The intercept is tested against zero.
#' coef_test(tab, null = c(hp = -0.02, wt = -3))
#'
#' # Test just the coefficient of wt
#' coef_test(subset(tab, term == "wt"), null = -3)
#'
#' # Supply degrees of freedom explicitly for a table without a df column
#' lm_tab <- tab[c("term", "estimate", "std.error")]
#' coef_test(lm_tab, null = c(wt = -3), df = df.residual(fit))
#'
#' # An ARIMA coefficient table without a df column defaults to a z test
#' fit_ar <- stats::arima(Nile, order = c(1, 0, 0))
#' ar_tab <- coef_table(fit_ar)[c("term", "estimate", "std.error")]
#' coef_test(subset(ar_tab, term == "ar1"), null = 0.5)
#'
#' @export
coef_test <- function(x, null = 0, df = NULL) {

  stopifnot(
    is.data.frame(x),
    all(c("term", "estimate", "std.error") %in% names(x)),
    is.numeric(null),
    all(is.finite(null))
  )

  ## if (is.null(df)) {
  ##   if (!"df" %in% names(x)) {
  ##     stop("No degrees of freedom available; specify 'df'.")
  ##   }
  ##   df <- x$df
  ## }

    if (is.null(df)) {
        df <- if ("df" %in% names(x)) x$df else Inf
    }
    
  stopifnot(
    is.numeric(df),
    length(df) %in% c(1L, nrow(x)),
    all(is.na(df) | df > 0)
  )

  if (!is.null(names(null))) {
    stopifnot(
      !anyDuplicated(names(null)),
      all(names(null) %in% x$term)
    )

    b <- numeric(nrow(x))
    i <- match(x$term, names(null))
    b[!is.na(i)] <- null[i[!is.na(i)]]
    null <- b

  } else {
    stopifnot(length(null) %in% c(1L, nrow(x)))
    null <- rep_len(null, nrow(x))
  }

  x$df <- rep_len(df, nrow(x))
  x$null <- null
  x$statistic <- (x$estimate - x$null) / x$std.error
  x$p.value <- 2 * stats::pt(-abs(x$statistic), df = x$df)

  if ("stars" %in% names(x) && nrow(x) > 0L) {
    x$stars <- as.character(stats::symnum(
      x$p.value,
      corr = FALSE,
      na = FALSE,
      cutpoints = c(0, .001, .01, .05, .1, 1),
      symbols = c("***", "**", "*", ".", " ")
    ))
    x$stars[is.na(x$p.value)] <- NA_character_
  }

  x
}
