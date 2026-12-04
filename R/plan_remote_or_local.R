#' @title Use remote workers when available, otherwise run locally.
#'
#' @description
#' Try to start a cluster of R workers on a remote computer over SSH.
#' If the SSH check or cluster startup fails, use local workers through
#' the \code{multisession} backend.
#'
#' @param host Character string giving the SSH hostname, alias, or
#'   \code{user@host} of the remote computer.
#' @param remote_workers Positive integer giving the number of R workers
#'   to start on the remote computer.
#' @param local_workers Positive integer giving the number of local R
#'   workers to use on fallback. If \code{NULL}, use one fewer than
#'   the number of available cores, with a minimum of one.
#' @param verbose Logical. Print messages about the SSH check,
#'   worker startup, and selected plan? Defaults to \code{FALSE}.
#'
#' @details
#' The function changes the active \pkg{future} plan for the current R
#' session. Subsequent calls to functions such as
#' \code{future.apply::future_replicate()} use the selected plan.
#'
#' The initial SSH check requires a local SSH client and non-interactive
#' authentication. It has a five-second timeout. Cluster startup has
#' its own connection settings. The remote computer must have
#' \code{Rscript} and the R packages needed by the tasks.
#'
#' Fallback applies during setup. If the remote connection drops after
#' setup, subsequent tasks may fail.
#'
#' @return Invisibly, \code{"cluster"} if the remote plan was selected
#'   or \code{"multisession"} if the local plan was selected.
#'
#' @seealso \code{future::plan()}
#'
#' @examples
#' \dontrun{
#' # Replace "my-server" with your SSH hostname or alias.
#' plan_with_remote_future("my-server", remote_workers = 8, local_workers = 4)
#' future.apply::future_replicate(10, mean(rnorm(1000)))
#'
#' # Switch back to sequential execution.
#' future::plan(future::sequential)
#' }
#' @export
#'


plan_with_remote_future <- function(host, remote_workers = 8L,
                                 local_workers = 4L, verbose=FALSE) {
  if (!requireNamespace("future", quietly = TRUE)) {
    stop("Install the 'future' package to use plan_remote_or_local().",
         call. = FALSE)
  }

  if (!is.character(host) || length(host) != 1L || is.na(host) ||
      !nzchar(host) || startsWith(host, "-")) {
    stop("'host' must be a non-empty SSH hostname or alias.", call. = FALSE)
  }

  check_workers <- function(n, arg) {
    if (!is.numeric(n) || length(n) != 1L || !is.finite(n) ||
        n < 1 || n > .Machine$integer.max || n != floor(n)) {
      stop(sprintf("'%s' must be a positive integer.", arg), call. = FALSE)
    }
  }

  check_workers(remote_workers, "remote_workers")
  check_workers(local_workers, "local_workers")

  ssh <- Sys.which("ssh")
  ssh_ok <- nzchar(ssh) && isTRUE(tryCatch(
    suppressWarnings(system2(
      ssh,
      args = c("-o", "BatchMode=yes", "-o", "ConnectTimeout=3",
               shQuote(host), "true"),
      stdout = FALSE, stderr = FALSE, timeout = 5
    ) == 0L),
    error = function(e) FALSE
  ))

  if (ssh_ok) {
    started <- tryCatch({
      future::plan(future::cluster, workers = rep(host, remote_workers))
      future::nbrOfWorkers()
      TRUE
    }, error = function(e) {
        if (verbose) message("Could not start workers on ", host, ": ", conditionMessage(e))
##        message("Could not start workers on ", host, ": ", conditionMessage(e))
      FALSE
    })

    if (started) {
      ##message("Using remote workers on ", host, ".")
      if (verbose) message("Using remote workers on ", host, ".")
      return(invisible("cluster"))
    }
  } else {
      if (verbose) message("SSH check failed for ", host, ".")
      ##message("SSH check failed for ", host, ".")
  }

  if (is.null(local_workers)) {
      local_workers <- max(1L, parallelly::availableCores() - 1L)
  }
  check_workers(local_workers, "local_workers")
  
  future::plan(future::multisession, workers = local_workers)
  if (verbose) {
      message("Using the local multisession plan with ", local_workers, " worker(s).")
  }  
  future::plan(future::multisession, workers = local_workers)
  #message("Using the local multisession plan.")
  if (verbose) message("Using the local multisession plan.")
  invisible("multisession")
}
