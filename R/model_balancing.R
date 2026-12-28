# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Balance predictions ----
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' Balance traffic predictions using flow conservation constraints
#'
#' This function applies a two-stage Bayesian approach to traffic volume predictions.
#' It takes initial INLA predictions and applies flow conservation constraints at
#' intersections, along with measurement error modeling, to produce balanced predictions
#' that respect network flow properties.
#'
#' @param data A data frame containing traffic link data with columns for traffic volumes,
#'   predictions, and standard deviations. Must include `id` and `parentTrafficLinkId`.
#' @param nodes A data frame of network nodes used to build the incidence matrix for
#'   flow conservation constraints.
#' @param balancing_grouping_variable Either a character string specifying a column name
#'   in `data` for grouping, "run_clustering" to perform strategic network clustering,
#'   "no_clustering" or NULL to treat all data as one group, or a data frame with cluster
#'   assignments containing columns `id` and `cluster_id`.
#' @param nodes_to_balance Character string specifying which nodes to include in flow
#'   balancing. Default is "complete_nodes".
#' @param heavy_vehicle Logical indicating whether to process heavy vehicle AADT
#'   (TRUE) or total AADT (FALSE). Default is FALSE.
#' @param year Integer specifying the current year for calculating measurement error
#'   based on data age.
#' @param compute_condition_number Logical, default FALSE. If TRUE, calculate the
#'   condition number also for rank-deficient groups, where it is diagnostic only.
#'   Full-rank groups always calculate it for solver selection. Other diagnostics
#'   are unaffected. Only used by the dense method.
#' @param method Either "dense" (default) or "sparse". See Details.
#' @param eps Variance of each flow constraint with `method = "sparse"`.
#'   Default is 1e-4.
#' @param lock_negative Logical, default TRUE. With `method = "sparse"`, links
#'   with negative balanced values are locked to 0 and the system is solved again.
#' @param max_iter Maximum number of solves with `lock_negative = TRUE`.
#'   Default is 20.
#'
#' @return A list with two elements:
#'   \item{balanced_res}{A data frame with balanced predictions containing columns
#'     `id`, `nduplicates`, `balanced_pred` (or `balanced_pred_heavy`), and
#'     `balanced_sd` (or `balanced_sd_heavy`).}
#'   \item{diagnostics}{A list containing diagnostic information including measurement
#'     standard deviations, predictions by group, and group-specific diagnostics and
#'     incidence matrices. With `method = "sparse"` it also contains `locked`, the ids
#'     of links locked to 0, and `max_imbalance`, the largest absolute flow imbalance
#'     within any group.}
#'
#' @details
#' The function implements a Bayesian updating approach where:
#' \itemize{
#'   \item Initial predictions from INLA serve as the prior
#'   \item Flow conservation constraints (incoming = outgoing traffic at nodes) are enforced
#'   \item Measurement error is calculated based on data source, coverage, and age
#'   \item Groups are processed independently and results are combined
#'   \item Duplicate predictions (from overlapping clusters) are averaged with combined uncertainty
#' }
#'
#' The measurement error variance represents sensor/temporal uncertainty rather than
#' total observed variance, and is calculated using `calculate_measurement_error()`.
#'
#' Two solvers are available:
#' \itemize{
#'   \item `"dense"` stores full matrices and uses `solve()`, or `MASS::ginv()` when the
#'     system is singular. Flow constraints are exact. Negative values are set to 0
#'     afterwards. Memory grows with the square of the group size, so large networks
#'     must be split into clusters.
#'   \item `"sparse"` only stores the non-zero elements and uses a sparse Cholesky
#'     factor (`Matrix::Cholesky()`), so the whole network can be one group
#'     (`balancing_grouping_variable = NULL`). Each flow constraint gets the small
#'     variance `eps`, which keeps the system solvable when constraints are dependent.
#'     With the default 1e-4 the constraints are practically exact; larger values let
#'     the nodes balance less exactly. With `lock_negative = TRUE` negative links are
#'     locked to 0 inside the solution, so the nodes still balance. Clipping afterwards
#'     (`lock_negative = FALSE`, and the dense method) breaks the balance at nodes
#'     next to clipped links.
#' }
#'
#' @seealso \code{\link{balance_group_predictions}}, \code{\link{balance_group_sparse}},
#'   \code{\link{calculate_measurement_error}},
#'   \code{\link{strategic_network_clustering}}
#'
#' @export
#' @importFrom rlang .data
balance_predictions <- function(data,
                                nodes,
                                balancing_grouping_variable,
                                nodes_to_balance = "complete_nodes",
                                heavy_vehicle = FALSE,
                                year,
                                compute_condition_number = FALSE,
                                method = c("dense", "sparse"),
                                eps = 1e-4,
                                lock_negative = TRUE,
                                max_iter = 20){

  if (!is.logical(compute_condition_number) ||
      length(compute_condition_number) != 1L || is.na(compute_condition_number)) {
    stop("compute_condition_number must be TRUE or FALSE.")
  }
  method <- match.arg(method)
  stopifnot(eps > 0, max_iter >= 1)

  aadt_colname <- if(heavy_vehicle) "heavyAadt" else "aadt"
  suffix <- if(heavy_vehicle) "_heavy" else ""
  pred_colname <- paste0("inla_pred", suffix)
  sd_colname <- paste0("inla_sd", suffix)

  # Assign measurement error to observed values
  sigma_error <- calculate_measurement_error(
    data = data,
    colname_aadt = aadt_colname,
    source_col = "traffic_volume_source",
    year_col = "traffic_volume_year",
    coverage_col = "coverage",
    current_year = year
  )

  data$sigma_error <- sigma_error

  # Here we need to assign the balancing groups.
  # When joining the balancing groups to the data, this will create duplicates.

  if(is.null(balancing_grouping_variable)){
    balancing_grouping_variable <- "no_clustering"
  }
  if(is.character(balancing_grouping_variable) &&
     length(balancing_grouping_variable) == 1){
    if(balancing_grouping_variable == "run_clustering"){
      balancing_grouping_variable <- strategic_network_clustering(data)
    }else if(balancing_grouping_variable == "no_clustering"){
      data$cluster_id <- 1
      balancing_grouping_variable <- "cluster_id"}
  }
  # "balancing_grouping_variable" can be either a column name (then no duplicates)
  # or a data frame with the group mapping. In the latter case, the cluster id column will be "cluster_id".
  if(is.data.frame(balancing_grouping_variable)){
    data <- dplyr::full_join(data, balancing_grouping_variable,
                             by = dplyr::join_by(parentTrafficLinkId == id),
                             relationship = "many-to-many")
    balancing_grouping_variable <- "cluster_id"
  }


  groups <- sort(unique(data[[balancing_grouping_variable]]))


  # Initialize result list
  group_data_list <- list()
  group_diagnostics <- list()
  locked_ids <- NULL
  imbalances <- numeric(0)

  cat("Balancing predictions for all groups... --------------\n")
  # Loop through groups calling fit_and_balance_for_group()
  for(group in groups){
    cat("  Balancing predictions for group: ", group, "\n")
    group_data <- dplyr::filter(data, .data[[balancing_grouping_variable]] == group)

    balanced_group_results <- if (method == "sparse") {
      balance_group_sparse(
        data = group_data,
        nodes = nodes,
        colname_aadt = aadt_colname,
        colname_measurement_sd = "sigma_error",
        pred = group_data[[pred_colname]],
        sd = group_data[[sd_colname]],
        nodes_to_balance = nodes_to_balance,
        eps = eps,
        lock_negative = lock_negative,
        max_iter = max_iter)
    } else {
      balance_group_predictions(
        data = group_data,
        nodes = nodes,
        colname_aadt = aadt_colname,
        colname_measurement_sd = "sigma_error",
        pred = group_data[[pred_colname]],
        sd = group_data[[sd_colname]],
        nodes_to_balance = nodes_to_balance,
        compute_condition_number = compute_condition_number)
    }

    group_data$balanced_pred <- balanced_group_results$results$balanced_pred
    group_data$balanced_sd <- balanced_group_results$results$balanced_sd
    group_data_list[[group]] <- dplyr::select(group_data, id,
                                              balanced_pred, balanced_sd)
    if (method == "sparse") {
      locked_ids <- c(locked_ids, group_data$id[balanced_group_results$results$locked])
      imbalances <- c(imbalances, balanced_group_results$diagnostics$max_imbalance)
    }

    group_diagnostics[[group]] <- list(
      diagnostics = balanced_group_results$diagnostics,
      incidence_matrix = balanced_group_results$matrices$A1)
  }


  # Determine suffix based on response variable
  suffix <- if(heavy_vehicle) "_heavy" else ""

  # Combine results across all groups
  predictions <- dplyr::bind_rows(group_data_list, .id = "grouping")
  predictions_by_link <- predictions |>
    dplyr::group_by(id) |> # Here we need to handle the possible duplicates.
    dplyr::summarise(n_duplicates = dplyr::n(), # Number of duplicates
              balanced_pred = mean(balanced_pred), # prediction is average of predictions
              balanced_sd = 1/n_duplicates*(sqrt(sum(balanced_sd^2))) # sd is 1/n_dup*sqrt(sum(sd^2))
    ) |>
    stats::setNames(c("id", "nduplicates", paste0("balanced_pred", suffix),
                      paste0("balanced_sd", suffix)))

  # Add the measurement error
  group_diagnostics$measurement_sd <- dplyr::select(data, id, sigma_error)

  group_diagnostics$predictions_by_group <- predictions

  if (method == "sparse") {
    group_diagnostics$locked <- unique(locked_ids)
    group_diagnostics$max_imbalance <- if (all(is.na(imbalances))) NA_real_ else
      max(imbalances, na.rm = TRUE)
  }


  return(list(balanced_res = predictions_by_link,
              diagnostics = group_diagnostics))
}

#' Balance predictions for a single group with flow conservation
#'
#' Performs Bayesian updating on traffic volume predictions for a single network group,
#' enforcing flow conservation constraints at intersections and incorporating measurement
#' uncertainty. This is the core computational function called by `balance_predictions()`.
#'
#' @param data A data frame containing traffic link data for a single group.
#' @param nodes A data frame of network nodes for building the incidence matrix.
#' @param model Optional INLA model object. If provided, predictions and standard
#'   deviations are extracted from the model. Default is NULL.
#' @param pred Numeric vector of initial predictions. Required if `model` is NULL.
#' @param sd Numeric vector of prediction standard deviations. Required if `model` is NULL.
#' @param constraint_matrix Optional pre-built incidence matrix. If NULL, the matrix
#'   is built using `build_incidence_matrix()`. Default is NULL.
#' @param colname_aadt Character string specifying the column name for observed AADT
#'   values. Default is "heavyAadt".
#' @param colname_measurement_sd Character string specifying the column name for
#'   measurement error standard deviations. Default is "sigma_error".
#' @param lambda Numeric regularization parameter for ill-conditioned systems.
#'   Default is 1e-10.
#' @param nodes_to_balance Character string specifying which nodes to balance.
#' @inheritParams balance_predictions
#'
#' @return A list with three elements:
#'   \item{results}{A data frame with columns `inla_pred`, `inla_sd`, `balanced_pred`,
#'     and `balanced_sd` containing both initial and balanced predictions.}
#'   \item{diagnostics}{A list containing:
#'     \itemize{
#'       \item `method_used`: "standard", "regularized", or "pseudoinverse"
#'       \item `rank_deficit`: Number of dependent constraints
#'       \item `condition_number`: Condition number of the covariance matrix;
#'         NA when skipped for rank-deficient groups or when no balancing is needed
#'       \item `n_measurements`: Number of observed AADT values
#'       \item `n_links`: Number of traffic links
#'       \item `n_constraints`: Number of flow conservation constraints
#'       \item `underdetermined`: Logical indicating if system is underdetermined
#'       \item `capped_count`: Number of variances capped to prevent numerical issues
#'       \item `below_zero_count`: Number of negative predictions set to zero
#'       \item `runtime`: Time elapsed during computation
#'     }}
#'   \item{matrices}{A list containing the incidence matrix `A1` and measurement
#'     matrix `A2`.}
#'
#' @details
#' The function implements the Bayesian update formula:
#' \deqn{\boldsymbol{\mu}_{v|b} = \boldsymbol{\mu}_v + \boldsymbol{\Sigma}_{vb}\boldsymbol{\Sigma}_b^{-1}(\boldsymbol{b} - \boldsymbol{A}\boldsymbol{\mu}_v)}
#' \deqn{\boldsymbol{\Sigma}_{v|b} = \boldsymbol{\Sigma}_v - \boldsymbol{\Sigma}_{vb}\boldsymbol{\Sigma}_b^{-1}\boldsymbol{\Sigma}_{vb}^\top}
#'
#' where the constraint system is \eqn{\boldsymbol{A}\boldsymbol{v} + \boldsymbol{\varepsilon} = \boldsymbol{b}}
#' with \eqn{\boldsymbol{A} = [\boldsymbol{A}_1; \boldsymbol{A}_2]} stacking flow conservation
#' and measurement constraints.
#'
#' The combined constraint rank is calculated using pivoted Cholesky on
#' \eqn{A A^\top}.
#' Cholesky uses LAPACK's default tolerance (usually the number of rows times
#' \code{.Machine$double.neg.eps} times the largest diagonal entry).
#' This numerical rank can differ from QR for nearly dependent constraints.
#'
#' Prior variances are stored as a vector. Only the diagonal of the posterior
#' covariance is calculated, since the results return marginal standard deviations.
#'
#' The function handles several numerical stability issues:
#' \itemize{
#'   \item Extreme variances are capped at 1e10
#'   \item Rank-deficient systems use pseudoinverse
#'   \item Ill-conditioned systems use regularization
#'   \item Negative predictions are set to zero
#'   \item Posterior variances are bounded below by 1e-6
#' }
#'
#' @seealso \code{\link{balance_predictions}}, \code{\link{build_incidence_matrix}},
#'   \code{\link{build_measurement_matrix}}
#'
#' @keywords internal
balance_group_predictions <- function(data, nodes, model = NULL, pred = NULL, sd = NULL,
                                      constraint_matrix = NULL,
                                      colname_aadt = "heavyAadt", colname_measurement_sd = "sigma_error",
                                      lambda = 1e-10, nodes_to_balance,
                                      compute_condition_number = FALSE){
  if (!is.logical(compute_condition_number) ||
      length(compute_condition_number) != 1L || is.na(compute_condition_number)) {
    stop("compute_condition_number must be TRUE or FALSE.")
  }
  start_time <- Sys.time()
  one_node_flag <- FALSE   # Flagging if a group has only one node

  if(!is.null(model)){
    mu_v <- round(model$summary.fitted.values[, "0.5quant"])
    marginal_sds <- model$summary.fitted.values[, "sd"]
  } else {
    mu_v <- pred
    marginal_sds <- sd
  }


  # Step 0: Set up data and constraint matrices
  # Flow constraints
  cat("    Building incidence matrix...\n")
  if(is.null(constraint_matrix)){
    A1 <- build_incidence_matrix(nodes, data,
                                 nodes_to_balance = nodes_to_balance)
  }else{
    A1 <- constraint_matrix
  }

  n_p <- sum(!is.na(data[[colname_aadt]])) # No. of AADT values
  n_e <- nrow(data) # No. of traffic links (edges)
  n_n <- nrow(A1) # No. of traffic nodes (with entering and exiting traffic)

  if(n_p == 0 & n_n == 0){ # No data and no nodes to balance, both A1 and A2 will be meaningless
    result_data <- data |>
      dplyr::mutate(inla_pred = mu_v,
             inla_sd = marginal_sds,
             balanced_pred = mu_v,
             balanced_sd = marginal_sds)

    end_time <- Sys.time()

    return(list(
      results = result_data,
      diagnostics = list(
        method_used = NA,
        rank_deficit = NA,
        condition_number = NA,
        n_measurements = n_p,
        n_links = n_e,
        n_constraints = n_n,
        underdetermined = NA,
        runtime = end_time - start_time
      ),
      matrices = list(A1 = NULL, A2 = NULL)
    ))
  }

  if(is.null(n_n)){ # This happens if there is only one row/node
    n_n <- 1
    one_node_flag <- TRUE
    cat("THIS GROUP HAS ONLY ONE NODE!\n")
  }

  cat("    Building measurement matrix...\n")
  if(n_p == 0){
    cat("This cluster has no measured points. \n")
  }else{
    A2 <- as.matrix(build_measurement_matrix(data, colname_aadt = colname_aadt))
    d <- stats::na.omit(data[[colname_aadt]])
    Sigma_epsilon_mark <- diag(as.vector(stats::na.omit(data[[colname_measurement_sd]])^2),
                               nrow = length(stats::na.omit(data[[colname_measurement_sd]])))
  }


  prior_var <- as.vector(marginal_sds^2)


  d <- if (n_p == 0) numeric(0) else d
  b <- c(rep(0, n_n), d)

  capped_count <- 0

  # Step 1: Handle extreme variances
  max_reasonable <- 1e10
  capped_count <- sum(prior_var > max_reasonable)
  prior_var[prior_var > max_reasonable] <- max_reasonable

  # Step 2: Convert to dense matrices
  A1 <- as.matrix(A1)
  if(one_node_flag){ # If only one node the matrix will be wrong
    A1 <- t(A1)
  }
  A2 <- if (n_p == 0) matrix(numeric(0), nrow = 0, ncol = ncol(A1)) else A2

  A <- rbind(A1, A2)


  cat("    Creating Sigma_vb...\n")
  Sigma_vb <- prior_var * t(A)


  # Step 3: Check system properties
  # Optional interactive diagnostics; these ranks are not used in balancing.
  # rank_A1 <- qr(A1)$rank
  # rank_A2 <- qr(A2)$rank

  rank_chol <- withCallingHandlers(
    chol(tcrossprod(A), pivot = TRUE),
    warning = function(w) {
      # The Gram matrix is positive semidefinite; deficient rank is expected.
      if (identical(conditionMessage(w),
                    "the matrix is either rank-deficient or not positive definite")) {
        invokeRestart("muffleWarning")
      }
    }
  )
  rank_A <- attr(rank_chol, "rank")
  rank_deficit <- nrow(A) - rank_A

  # Step 4: Build covariance matrix
  Sigma_A1 <- matrix(0, nrow = n_n, ncol = n_n)

  Sigma_epsilon_mark <- if (n_p == 0)
    matrix(numeric(0), 0, 0) else Sigma_epsilon_mark

  Sigma_epsilon <- as.matrix(Matrix::bdiag(
    list(Sigma_A1, Sigma_epsilon_mark)
  ))
  Sigma_b <- A %*% Sigma_vb + Sigma_epsilon
  Sigma_b <- (Sigma_b + t(Sigma_b))/2  # Ensure symmetry

  cat("    Inverting Sigma_b...\n")
  # Step 5: Robust inversion
  condition_number <- NA_real_
  if (rank_deficit == 0 || compute_condition_number) {
    condition_number <- kappa(Sigma_b)
  }
  if (rank_deficit > 0) {
    # Use pseudoinverse for rank-deficient systems
    #Sigma_b_inv <- MASS::ginv(Sigma_b)
    Sigma_b_inv <- MASS::ginv(Sigma_b, tol = getOption("xdt_ginv_tol", sqrt(.Machine$double.eps)))
    method <- "pseudoinverse"
  } else if (condition_number > 1e12) {
    # Use regularization for ill-conditioned systems
    Sigma_b_reg <- Sigma_b + lambda * diag(nrow(Sigma_b))
    Sigma_b_inv <- solve(Sigma_b_reg)
    method <- "regularized"
  } else {
    # Standard inversion
    Sigma_b_inv <- solve(Sigma_b)
    method <- "standard"
  }

  # Step 6: Calculate posterior mean and variance
  balancing_gain <- Sigma_vb %*% Sigma_b_inv
  mu_v_given_b <- mu_v + balancing_gain %*% (b - A %*% mu_v)

  # The check is not used anywhere, commented out to avoid unnecessary computation
  # check <- balancing_gain %*% t(Sigma_vb)

  # Each diagonal entry of the matrix product is a dot product of matching rows.
  posterior_var <- prior_var - rowSums(balancing_gain * Sigma_vb)

  # Some elements may be less than 0, set them to small number
  below_zero_count <- sum(mu_v_given_b <= 0)
  mu_v_given_b[mu_v_given_b <= 0] <- 0

  # The same applies to the uncertainty
  posterior_var <- pmax(posterior_var, 1e-6)  # Ensure positivity

  end_time <- Sys.time()

  # Step 7: Return results with diagnostics

  # Return the data frame with added columns for inla model and balanced results.
  result_data <- data |>
    dplyr::mutate(inla_pred = mu_v,
           inla_sd = marginal_sds,
           balanced_pred = as.vector(mu_v_given_b),
           balanced_sd = sqrt(posterior_var))

  return(list(
    results = result_data,
    diagnostics = list(
      method_used = method,
      rank_deficit = rank_deficit,
      condition_number = condition_number,
      n_measurements = nrow(A2),
      n_links = ncol(A),
      n_constraints = nrow(A1),
      underdetermined = ncol(A2) > nrow(A2),
      capped_count = capped_count,
      below_zero_count = below_zero_count,
      runtime = end_time - start_time
    ),
    matrices = list(A1 = A1, A2 = A2)
  ))
}
