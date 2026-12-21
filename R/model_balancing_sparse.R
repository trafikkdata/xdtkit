# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Balance predictions with a sparse solver ----
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' Balance predictions for a single group with a sparse solver
#'
#' Sparse counterpart to `balance_group_predictions()`, called by
#' `balance_predictions()` when `method = "sparse"`. The balancing formula is
#' the same, but the system is solved with a sparse Cholesky factor
#' (`Matrix::Cholesky`), so the whole network can be balanced as one group.
#'
#' @inheritParams balance_group_predictions
#' @inheritParams balance_predictions
#'
#' @return A list with the same elements as `balance_group_predictions()`. The
#'   `results` data frame also has a logical column `locked`, and the
#'   diagnostics contain:
#'   \itemize{
#'     \item `n_measurements`, `n_links`, `n_constraints`, `capped_count`
#'     \item `below_zero_count`: Number of negative predictions set to zero
#'     \item `iterations`: Number of solves
#'     \item `max_imbalance`: Largest absolute flow imbalance \eqn{|A_1 x|}
#'     \item `runtime`: Time elapsed during computation
#'   }
#'
#' @details
#' Each flow constraint gets the variance `eps` instead of 0. This makes the
#' system positive definite also when constraints are dependent (closed
#' sub-networks), so no pseudoinverse is needed.
#'
#' With `lock_negative = TRUE`, links with negative balanced values are given
#' prior mean 0 and prior variance 0, and the system is solved again. Because
#' the prior is diagonal, this is the same as the constraint \eqn{x = 0}. This
#' repeats until no new negative links appear, or `max_iter` solves are done.
#'
#' Measurement rows on links with prior variance 0 are left out. They cannot
#' move any link, and with measurement variance 0 they make the system singular.
#'
#' @seealso \code{\link{balance_predictions}}, \code{\link{balance_group_predictions}}
#'
#' @keywords internal
balance_group_sparse <- function(data, nodes, pred, sd,
                                 constraint_matrix = NULL,
                                 colname_aadt = "heavyAadt",
                                 colname_measurement_sd = "sigma_error",
                                 nodes_to_balance,
                                 eps = 1e-4, lock_negative = TRUE, max_iter = 20){
  start_time <- Sys.time()

  cat("    Building incidence matrix...\n")
  A1 <- if (is.null(constraint_matrix)) {
    build_incidence_matrix(nodes, data, nodes_to_balance = nodes_to_balance, sparse = TRUE)
  } else {
    constraint_matrix
  }
  A1 <- methods::as(methods::as(A1, "CsparseMatrix"), "generalMatrix")
  A2 <- build_measurement_matrix(data, colname_aadt = colname_aadt, sparse = TRUE)

  observed <- data[[colname_aadt]]
  is_measured <- !is.na(observed)
  d <- observed[is_measured]
  measurement_var <- data[[colname_measurement_sd]][is_measured]^2
  measured_link <- which(is_measured)
  if (anyNA(measurement_var)) {
    stop("Measured links without measurement error: ",
         paste(data$id[measured_link[is.na(measurement_var)]], collapse = ", "))
  }

  prior_var <- sd^2
  max_reasonable <- 1e10
  capped_count <- sum(prior_var > max_reasonable)
  prior_var <- pmin(prior_var, max_reasonable)

  mu <- pred
  var <- prior_var
  locked <- integer(0)
  cat("    Solving sparse system...\n")
  for (iterations in seq_len(max_iter)) {
    mu <- replace(pred, locked, 0)
    var <- replace(prior_var, locked, 0)

    informative <- var[measured_link] > 0
    A <- rbind(A1, A2[informative, , drop = FALSE])
    if (nrow(A) == 0) {
      x <- mu
      S <- NULL
    } else {
      noise <- c(rep(eps, nrow(A1)), measurement_var[informative])
      b <- c(rep(0, nrow(A1)), d[informative])
      S <- Matrix::forceSymmetric(
        A %*% Matrix::Diagonal(x = var) %*% Matrix::t(A) + Matrix::Diagonal(x = noise)
      )
      r <- Matrix::solve(Matrix::Cholesky(S, LDL = FALSE), b - as.vector(A %*% mu))
      x <- mu + var * as.vector(Matrix::crossprod(A, r))
    }

    if (!lock_negative) break
    negative <- setdiff(which(x < 0), locked)
    if (length(negative) == 0) break
    if (iterations == max_iter) {
      warning("Negative balanced values remain after ", max_iter,
              " iterations; they are set to 0.")
    } else {
      locked <- c(locked, negative)
    }
  }

  posterior_var <- if (is.null(S)) var else posterior_variance_sparse(S, A, var)

  below_zero_count <- sum(x < 0)
  x <- pmax(x, 0)

  result_data <- data |>
    dplyr::mutate(inla_pred = pred,
                  inla_sd = sd,
                  balanced_pred = x,
                  balanced_sd = sqrt(pmax(posterior_var, 1e-6)),
                  locked = seq_len(nrow(data)) %in% locked)

  list(
    results = result_data,
    diagnostics = list(
      n_measurements = sum(is_measured),
      n_links = nrow(data),
      n_constraints = nrow(A1),
      capped_count = capped_count,
      below_zero_count = below_zero_count,
      iterations = iterations,
      max_imbalance = if (nrow(A1) > 0) max(abs(as.vector(A1 %*% x))) else NA_real_,
      runtime = Sys.time() - start_time
    ),
    matrices = list(A1 = A1, A2 = A2)
  )
}


#' Posterior variance for the sparse solver
#'
#' Calculates \eqn{\mathrm{diag}(\Sigma_v - \Sigma_v A^\top S^{-1} A \Sigma_v)}
#' for a diagonal prior \eqn{\Sigma_v}. Only the elements \eqn{S^{-1}_{jk}} where
#' rows j and k share a link are needed. Small systems use a dense inverse.
#' Larger systems use `INLA::inla.qinv()`, which only computes the elements of
#' the inverse within the sparsity pattern of `S`.
#'
#' @param S Sparse symmetric matrix \eqn{A \Sigma_v A^\top + \Sigma_\varepsilon}.
#' @param A Sparse constraint matrix with one column per link.
#' @param prior_var Numeric vector of prior variances, one per link.
#' @param dense_max_rows Systems with at most this many rows use a dense inverse.
#'   `inla.qinv()` starts the INLA program, which costs about 0.3 s per call.
#'
#' @return Numeric vector of posterior variances, one per link.
#'
#' @keywords internal
posterior_variance_sparse <- function(S, A, prior_var, dense_max_rows = 1000) {
  if (nrow(S) <= dense_max_rows) {
    S_inv <- solve(as.matrix(S))
  } else {
    S_inv <- methods::as(INLA::inla.qinv(S), "CsparseMatrix")
    # Links with prior variance 0 do not need their elements of the inverse.
    A_informative <- A[, prior_var > 0, drop = FALSE]
    needed <- methods::as(Matrix::tcrossprod(abs(A_informative)), "nsparseMatrix")
    covered <- needed & methods::as(S_inv, "nsparseMatrix")
    if (Matrix::nnzero(covered) < Matrix::nnzero(needed)) {
      stop("inla.qinv did not return all inverse elements needed for the posterior variance.")
    }
  }
  q <- Matrix::colSums(A * (S_inv %*% A))
  # On road networks this is more accurate than inverting the posterior precision.
  prior_var - prior_var^2 * as.vector(q)
}
