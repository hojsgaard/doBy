
#' Linear algebra operations on matrices and subspaces
#'
#' @description
#' Functions for finding bases for linear subspaces, performing
#' operations on subspaces, constructing orthogonal projection
#' matrices, and investigating their properties.
#'
#' The functions are primarily intended for teaching and for
#' illustrating the linear algebra underlying statistical models.
#' The implementations emphasize simplicity and transparency
#' rather than numerical robustness and computational efficiency.
#' They are not intended for safety-critical applications.
#'
#' @param M,N Numeric matrices. When representing subspaces,
#'   their column spaces define the subspaces of interest.
#' @param ... Numeric matrices with the same number of rows.
#' @param basis Character string specifying the representation
#'   of the returned basis:
#'   \describe{
#'     \item{\code{"orthonormal"}}{An orthonormal basis (default).}
#'     \item{\code{"rescale"}}{A rescaled orthogonal basis,
#'       typically easier to interpret.}
#'     \item{\code{"simplify"}}{A basis obtained using reduced
#'       row echelon form. The basis is not necessarily orthogonal.}
#'   }
#' @param orthogonal Logical. If TRUE, also require a projection
#'   matrix to be symmetric.
#' @param tol Numerical tolerance.
#'
#' @details
#' Throughout, a linear subspace is represented by a matrix whose
#' columns span the subspace. The columns need not be linearly
#' independent.
#'
#' All basis functions return a matrix whose columns form a basis
#' for the corresponding subspace.
#'
#' \strong{Fundamental subspaces}
#'
#' \describe{
#'   \item{\code{col_basis(M)}}{
#'     A basis for the column space of M.}
#'
#'   \item{\code{row_basis(M)}}{
#'     A basis for the row space of M, represented by the columns
#'     of the returned matrix.}
#'
#'   \item{\code{null_basis(M)}}{
#'     A basis for the null space of M, i.e. the vectors x
#'     satisfying Mx = 0.}
#'
#'   \item{\code{left_null_basis(M)}}{
#'     A basis for the left null space of M, i.e. the vectors x
#'     satisfying t(M)x = 0.}
#'
#'   \item{\code{orthcomp_basis(M)}}{
#'     A basis for the orthogonal complement of the column
#'     space of M. Equivalent to \code{left_null_basis(M)}.}
#' }
#'
#' \strong{Operations on subspaces}
#'
#' Let U and V denote the column spaces of M and N,
#' respectively.
#'
#' \describe{
#'   \item{\code{sum_basis(M, N)}}{
#'     A basis for the sum of U and V, i.e. the subspace
#'     consisting of all vectors u + v with u in U and v in V.
#'     More than two matrices may be supplied.}
#'
#'   \item{\code{intersection_basis(M, N)}}{
#'     A basis for the intersection of U and V, i.e. the
#'     vectors belonging to both subspaces.}
#'
#'   \item{\code{orthdiff_basis(M, N)}}{
#'     A basis for the orthogonal difference between U and V,
#'     i.e. the vectors in U that are orthogonal to V.
#'     If V is a subspace of U, this gives the orthogonal
#'     complement of V within U.}
#' }
#'
#' \strong{Representation of bases}
#'
#' A given subspace can be represented by infinitely many
#' different bases. An orthonormal basis is convenient for
#' computations but is not necessarily easy to interpret.
#'
#' \describe{
#'   \item{\code{rescale_basis(M)}}{
#'     Rescale each nonzero column such that its first nonzero
#'     entry is one. Orthogonality, if present, is preserved
#'     up to numerical accuracy.}
#'
#'   \item{\code{simplify_basis(M)}}{
#'     Obtain a simpler basis for the same column space using
#'     reduced row echelon form. Orthogonality is generally
#'     not preserved.}
#' }
#'
#' \strong{Projection matrices}
#'
#' \describe{
#'   \item{\code{projection_matrix(M)}}{
#'     Construct the orthogonal projection matrix onto the
#'     column space of M.}
#'
#'   \item{\code{is_projection_matrix(M)}}{
#'     Check whether M is idempotent and, if orthogonal = TRUE,
#'     also symmetric.}
#'
#'   \item{\code{are_commuting(M, N)}}{
#'     Check whether M and N commute, i.e. whether MN = NM.}
#' }
#'
#' @return
#' The basis functions return a numeric matrix whose columns
#' form a basis for the specified subspace.
#' The zero-dimensional subspace is represented by a matrix
#' with zero columns.
#'
#' \code{projection_matrix()} returns a square numeric matrix.
#'
#' \code{is_projection_matrix()} and \code{are_commuting()}
#' return a logical value.
#'
#' @seealso \code{\link{qr}}, \code{\link{qr.Q}},
#'   \code{\link{crossprod}}
#'
#' @name linear_algebra
#' @examples
#'
#' ## Fundamental subspaces
#' ## ---------------------
#'
#' M <- cbind(c(1, 1, 0, 0),
#'            c(0, 0, 1, 1),
#'            c(1, 1, 1, 1))
#'
#' col_basis(M)
#' row_basis(M)
#'
#' col_basis(M, basis = "rescale")
#' col_basis(M, basis = "simplify")
#'
#' ## The null space
#' N <- null_basis(M, basis = "simplify")
#' N
#' M %*% N
#'
#' ## The left null space
#' L <- left_null_basis(M, basis = "simplify")
#' L
#' crossprod(M, L)
#'
#' ## Orthogonal complement of the column space
#' orthcomp_basis(M, basis = "simplify")
#'
#' ## Dimensions of the four fundamental subspaces
#' c(column = ncol(col_basis(M)),
#'   row    = ncol(row_basis(M)),
#'   null   = ncol(null_basis(M)),
#'   left   = ncol(left_null_basis(M)))

#'
#'
#' 


#' ## Operations on subspaces
#' ## -----------------------
#'
#' MA <- cbind(c(1, 1, 0, 0), c(0, 0, 1, 1))
#' MB <- cbind(c(1, 0, 1, 0), c(0, 1, 0, 1))
#' M0 <- matrix(1, 4, 1)
#'
#' ## Sum of subspaces
#' sum_basis(MA, MB)
#' sum_basis(MA, MB, basis = "rescale")
#' sum_basis(MA, MB, basis = "simplify")
#'
#' ## Intersection: the space of constant vectors
#' intersection_basis(MA, MB, basis = "simplify")
#'
#' ## Orthogonal differences: the pure factor effects
#' orthdiff_basis(MA, M0, basis = "rescale")
#' orthdiff_basis(MB, M0, basis = "rescale")
#'
#' ## Orthogonal complement of the sum
#' MAB <- sum_basis(MA, MB)
#' orthcomp_basis(MAB, basis = "rescale")
#'
#' ## Dimension formula:
#' ## dim(U + V) = dim(U) + dim(V) - dim(U intersect V)
#'
#' ncol(sum_basis(MA, MB))
#'
#' ncol(col_basis(MA)) + ncol(col_basis(MB)) -
#'     ncol(intersection_basis(MA, MB))



#' ## Projection matrices
#' ## -------------------
#'
#' P0 <- projection_matrix(M0)
#' PA <- projection_matrix(MA)
#' PB <- projection_matrix(MB)
#'
#' ## Symmetry and idempotency
#' is_projection_matrix(PA)
#' is_projection_matrix(PB)
#'
#' ## Commuting projections
#' are_commuting(PA, PB)
#'
#' ## Projection onto the intersection
#' PA %*% PB
#' P0
#' is_projection_matrix(PA %*% PB)
#'
#' ## Projection onto the sum
#' PAB <- PA + PB - PA %*% PB
#'
#' all.equal(PAB, projection_matrix(sum_basis(MA, MB)))
#'
#' ## Projection of a vector
#' y <- c(2, 4, 6, 8)
#'
#' fitted <- PA %*% y
#' residual <- y - fitted
#'
#' fitted
#' residual
#'
#' ## Fitted values and residuals are orthogonal
#' crossprod(fitted, residual)

#' ## Non-commuting projections
#' ## -------------------------
#'
#' M <- matrix(c(1, 0), 2, 1)
#' N <- matrix(c(1, 1), 2, 1)
#'
#' P <- projection_matrix(M)
#' Q <- projection_matrix(N)
#'
#' P
#' Q
#'
#' are_commuting(P, Q)
#'
#' P %*% Q
#' Q %*% P
#'
#' is_projection_matrix(P %*% Q)
#' is_projection_matrix(P - Q)


#' ## Orthogonal decomposition
#' ## ------------------------
#'
#' H0 <- P0
#' HA <- PA - P0
#' HB <- PB - P0
#' HE <- diag(4) - H0 - HA - HB
#'
#' H <- list(mean = H0, A = HA, B = HB, AB = HE)
#'
#' ## All are orthogonal projection matrices
#' sapply(H, is_projection_matrix)
#'
#' ## The projections sum to the identity matrix
#' Reduce("+", H)
#'
#' ## Degrees of freedom
#' sapply(H, function(P) sum(diag(P)))
#'
#' ## Sums of squares
#' y <- c(2, 4, 7, 8)
#'
#' SS <- sapply(H, function(P) {
#'     drop(crossprod(y, P %*% y))
#' })
#'
#' SS
#' sum(SS)
#' sum(y^2)
#'
#' ## Corrected total sum of squares
#' sum(SS[-1])
#' sum((y - mean(y))^2)





NULL





#' @rdname linear_algebra
#' @export
col_basis <- function(M, basis = c("orthonormal", "rescale", "simplify")) {
    check_numeric_matrix(M)
    basis <- match.arg(basis)

    tmp <- qr(M)
    idx <- seq_len(tmp$rank)
    Q <- qr.Q(tmp, complete = TRUE)[, idx, drop = FALSE]

    format_basis(Q, basis)
}

#' @rdname linear_algebra
#' @export
row_basis <- function(M, basis = c("orthonormal", "rescale", "simplify")) {
    check_numeric_matrix(M)
    col_basis(t(M), basis = match.arg(basis))
}

#' @rdname linear_algebra
#' @export
orthcomp_basis <- function(M, basis = c("orthonormal", "rescale", "simplify")) {
    check_numeric_matrix(M)
    basis <- match.arg(basis)

    tmp <- qr(M)
    idx <- setdiff(seq_len(nrow(M)), seq_len(tmp$rank))
    Q <- qr.Q(tmp, complete = TRUE)[, idx, drop = FALSE]

    format_basis(Q, basis)
}

#' @rdname linear_algebra
#' @export
null_basis <- function(M, basis = c("orthonormal", "rescale", "simplify")) {
    check_numeric_matrix(M)
    orthcomp_basis(t(M), basis = match.arg(basis))
}

#' @rdname linear_algebra
#' @export
left_null_basis <- function(M, basis = c("orthonormal", "rescale", "simplify")) {
    orthcomp_basis(M, basis = match.arg(basis))
}
















#' @rdname linear_algebra
#' @export
intersection_basis <- function(M, N, 
                               basis = c("orthonormal", "rescale", "simplify")) {
    check_numeric_matrix(M)
    check_numeric_matrix(N)
    basis <- match.arg(basis)

    if (nrow(M) != nrow(N))
        stop("M and N must have the same number of rows",
             call. = FALSE)

    A <- cbind(orthcomp_basis(M), orthcomp_basis(N))
    orthcomp_basis(A, basis = basis)
}



#' @rdname linear_algebra
#' @export
sum_basis <- function(..., basis = c("orthonormal", "rescale", "simplify")) {
    basis <- match.arg(basis)
    col_basis(cbind(...), basis = basis)
}



#' @rdname linear_algebra
#' @export
orthdiff_basis <- function(M, N,
                           basis = c("orthonormal", "rescale", "simplify")) {
    check_numeric_matrix(M)
    check_numeric_matrix(N)
    basis <- match.arg(basis)

    if (nrow(M) != nrow(N))
        stop("M and N must have the same number of rows",
             call. = FALSE)

    A <- cbind(orthcomp_basis(M), N)
    orthcomp_basis(A, basis = basis)
}

#' @rdname linear_algebra
#' @export
projection_matrix <- function(M) {
    check_numeric_matrix(M)
    Q <- col_basis(M)
    tcrossprod(Q)
}


#' @rdname linear_algebra
#' @export

simplify_basis <- function(M, tol = 1e-10) {
    check_numeric_matrix(M)
    B <- t(rref(t(M)))
    B[abs(B) < tol] <- 0
    keep <- colSums(abs(B)) > tol
    B[, keep, drop = FALSE]
}


#' @rdname linear_algebra
#' @export

rescale_basis <- function(M, tol = 1e-10) {
    M[abs(M) < tol] <- 0
    for (j in seq_len(ncol(M))) {
        v <- M[, j]
        nz <- which(abs(v) > tol)
        if (length(nz))
            M[, j] <- v / v[nz[1]]
    }
    M
}



#' @rdname linear_algebra
#' @export
is_projection_matrix <- function(M, orthogonal = TRUE,
                                 tol = sqrt(.Machine$double.eps)) {
    check_numeric_matrix(M)

    if (nrow(M) != ncol(M))
        return(FALSE)

    if (!isTRUE(all.equal(M %*% M, M, tolerance = tol)))
        return(FALSE)

    if (orthogonal && !isSymmetric(M, tol = tol))
        return(FALSE)

    TRUE
}

#' @rdname linear_algebra
#' @export
are_commuting <- function(M, N,
                           tol = sqrt(.Machine$double.eps)) {
    check_square_matrix(M)
    check_square_matrix(N)

    if (nrow(M) != nrow(N))
        stop("M and N must have the same dimensions",
             call. = FALSE)

    isTRUE(all.equal(M %*% N, N %*% M, tolerance = tol))
}



## FOR REFERENCE

#' @rdname linear_algebra
#' @export
MASS_Null <- 
function (M) 
{
  tmp <- qr(M)
  set <- if (tmp$rank == 0L) 
    seq_len(ncol(M))
  else -seq_len(tmp$rank)
  qr.Q(tmp, complete = TRUE)[, set, drop = FALSE]
}


## HELPER FUNCTIONS

check_numeric_matrix <- function(M) {
    nm <- deparse(substitute(M))

    if (!is.matrix(M) || !is.numeric(M))
        stop(sprintf("'%s' must be a numeric matrix", nm),
             call. = FALSE)

    if (any(!is.finite(M)))
        stop(sprintf("'%s' must contain only finite values", nm),
             call. = FALSE)

    invisible(TRUE)
}

check_square_matrix <- function(M) {
    check_numeric_matrix(M)
    if (nrow(M) != ncol(M))
        stop("Matrix must be square", call. = FALSE)
    invisible(TRUE)
}



format_basis <- function(M, basis) {
    switch(basis,
           orthonormal = M,
           rescale     = rescale_basis(M),
           simplify    = simplify_basis(M))
}


##
##  r r e f . R  Reduced Row Echelon Form
##

rref <- function(M) {
    stopifnot(is.numeric(M))
    if (!is.matrix(M))
        stop("Input parameter 'M' must be a matrix.")

    eps <- function(){1e-6}
    nr <- nrow(M); nc <- ncol(M)
    tol <- eps() * max(nr, nc) * max(abs(M))

    r <- 1
    for (i in 1:nc) {
        pivot <- which.max(abs(M[r:nr, i]))
        pivot <- r + pivot - 1
        m <- abs(M[pivot, i])
        if (m <= tol) {
            M[r:nr, i] <- 0  # zeros(nr-r+1, 1)
        } else {
            M[c(pivot, r), i:nc] <- M[c(r, pivot), i:nc]
            M[r, i:nc] <- M[r, i:nc] / M[r, i]
            if (r == 1) {
                ridx <- c((r+1):nr)
            } else if (r == nr) {
                ridx <- c(1:(r-1))
            } else {
                ridx <- c(1:(r-1), (r+1):nr)
            }
            M[ridx, i:nc] <- M[ridx, i:nc] - 
                             M[ridx, i, drop=FALSE] %*% M[r, i:nc, drop=FALSE]
            if (r == nr) break
            r <- r+1
        }
    }
    M[abs(M) < tol] <- 0
    return(M)
}



##
##  r r e f . R  Reduced Row Echelon Form
##

rref <- function(M) {
    stopifnot(is.numeric(M))
    if (!is.matrix(M))
        stop("Input parameter 'M' must be a matrix.")
    eps <- function(){1e-6}
    nr <- nrow(M)
    nc <- ncol(M)
    if (nr == 0L || nc == 0L)
        return(M)

    tol <- eps() * max(nr, nc) * max(abs(M))

    r <- 1
    for (i in seq_len(nc)) {
        pivot <- which.max(abs(M[r:nr, i]))
        pivot <- r + pivot - 1
        m <- abs(M[pivot, i])
        if (m <= tol) {
            M[r:nr, i] <- 0  # zeros(nr-r+1, 1)
        } else {
            M[c(pivot, r), i:nc] <- M[c(r, pivot), i:nc]
            M[r, i:nc] <- M[r, i:nc] / M[r, i]
            ridx <- setdiff(seq_len(nr), r)
            if (length(ridx)) {
                M[ridx, i:nc] <- M[ridx, i:nc] -
                    M[ridx, i, drop = FALSE] %*% M[r, i:nc, drop = FALSE]
            }
            if (r == nr) break
            r <- r+1
        }
    }
    M[abs(M) < tol] <- 0
    return(M)
}





## #' @rdname linear_algebra
## #' @export
## orthcomp_basis <- function(M) {
##     check_numeric_matrix(M)
##     tmp <- qr(M)
##     idx <- setdiff(seq_len(nrow(M)), seq_len(tmp$rank))
##     qr.Q(tmp, complete = TRUE)[, idx, drop = FALSE]
## }


## #' @rdname linear_algebra
## #' @export
## null_basis <- function(M) {
##     check_numeric_matrix(M)
##     orthcomp_basis(t(M))
## }

## #' @rdname linear_algebra
## #' @export
## left_null_basis <- function(M) {
##     orthcomp_basis(M)
## }


## #' @rdname linear_algebra
## #' @export
## intersection_basis <- function(M, N){
##     A <- cbind(M, -N)
##     N <- A |> null_basis()
##     S1 <- N[1:ncol(M),]
##     W = M %*% S1

##     aa <- colSums(W^2) ##|> as_character()
##     bb <- c(aa != 0)
##     if (any(bb)) {
##         W[, which(bb)]
##     } else {
##         NULL
##     }
## }

## #' @rdname linear_algebra
## #' @export
## sum_basis <- function(...) {
##     col_basis(cbind(...))
## }

## #' @rdname linear_algebra
## #' @export
## orthdiff_basis <- function(M, N) {
##     check_numeric_matrix(M)
##     check_numeric_matrix(N)

##     if (nrow(M) != nrow(N))
##         stop("M and N must have the same number of rows",
##              call. = FALSE)

##     orthcomp_basis(cbind(orthcomp_basis(M), N))
## }



## ' @title Finds the basis of the (right) null space.
## ' 
## ' @description Finds the basis of the (right) null space of a matrix, a vector
## '     (a 1-column matrix) or a model object for which a model matrix can be
## '     extracted. I.e. finds basis for the (right) null space x : Mx = 0.
## '
## ' @name linear_algebra
## ' 
## ' @param M,N A matrix or a vector (a 1-column matrix).
## ' @param basis Character string specifying the representation of
## '   the returned basis. Possible values are:
## '   \describe{
## '     \item{\code{"orthonormal"}}{An orthonormal basis (default).}
## '     \item{\code{"rescale"}}{A rescaled orthogonal basis, typically
## '       easier to interpret.}
## '     \item{\code{"simplify"}}{A basis obtained using reduced row
## '       echelon form. The basis is not necessarily orthogonal.}
## '   }
## '   All three representations span the same subspace, up to
## '   numerical accuracy.
## '
## ' @return A matrix (possibly with zero columns if the null space consists only
## '     of the zero vector).
## ' 
## ' @author Søren Højsgaard, \email{sorenh@@math.aau.dk}
## ' @seealso \code{\link[MASS]{Null}}
## ' @keywords utilities
## ' @examples
## '
## '
## ' M0 <- matrix(rep(1, 4), nrow=4)
## ' M1 <- matrix(c(1,1,0,0, 0,0,1,1), nrow=4)
## ' M2 <- matrix(c(1,0,1,0, 0,1,0,1), nrow=4)
## '
## ' null_basis(M1)
## ' S <- cbind(M0, M1, M2)
## ' S
## ' null_basis(S)
## ' B <- col_basis(cbind(M0, M1, M2))
## ' null_basis(B)
## ' PS <- projection_matrix(S)
## '
## ' P1 <- projection_matrix(M1)
## ' P2 <- projection_matrix(M2)
## ' are_commuting(P1, P2)
## '
## ' 
## ' MA <- matrix(c(1,1,1,1, 1,1,0,0, 0,0,1,1), nrow=4)
## ' null_basis(M)
## ' MASS::Null(t(M))
## ' 
## ' M <- c(1,1,1,1)
## ' null_basis(M)
## ' MASS::Null(t(M))
## ' 
## ' m0 <- lm(breaks ~ wool + tension, data=warpbreaks)
## ' null_basis(model.matrix(m0))
## ' MASS::Null(t(model.matrix(m0)))
## ' 
## ' ## Make balanced dataset
## ' dat.bal   <- expand.grid(list(A=factor(1:2), B=factor(1:3), C=factor(1:3)))
## ' dat.bal$y <- rnorm(nrow(dat.bal))
## ' 
## ' ## Make unbalanced dataset: 'B' is nested within 'C' so B=1 is only
## ' ## found when C=1 and B=2,3 are found in each C=2,3,4
## ' dat.nst <- dat.bal
## ' dat.nst$C <-factor(c(1,1,2,2,2,2,1,1,3,3,3,3,1,1,4,4,4,4))
## ' xtabs(y ~ C+B+A , data=dat.nst)
## ' 
## ' mod.bal  <- lm(y ~ A + B*C, data=dat.bal)
## ' mod.nst  <- lm(y ~ A + B*C, data=dat.nst)
## ' 
## ' null_basis( model.matrix(mod.bal) )
## ' null_basis( model.matrix(mod.nst) )
## ' 
## ' MASS::Null( t(model.matrix(mod.bal)) )
## ' MASS::Null( t(model.matrix(mod.nst)) )
## ' 

## #' @rdname linear_algebra
## #' @export
## col_basis <- function(M) {
##     ##if(!(is.matrix(M) && is.numeric(M))) stop("M must be a numeric matrix")
##     ## rM <- tmp$rank
##     ##M_col <- qr.Q(tmp, complete=TRUE)[ , seq1:rM, drop=FALSE]

##     tmp <- qr(M)
##     seq <- seq_len(tmp$rank)
##     M_col <- qr.Q(tmp, complete=TRUE)[ , seq, drop=FALSE]
##   return(M_col)
## }

## #' @rdname linear_algebra
## #' @export
## row_basis <- function(M) {
##   col_basis(t(M))
## }
