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
