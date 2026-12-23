# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Similarity-weighted Besag proper spatial field ----
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#
# Alternative to INLA's "besagproper": a CAR model where the weight of each edge
# depends on how similar the two adjacent links are (Gower distance over road
# attributes). Ported unchanged in logic from the thesis code; only restructured
# into package-level internal functions.
#
# Q(tau, d, [sigma]) = tau * (d * I + D_W - W),  d = exp(theta[2]) + 1
#   "laplacian": W_ij = exp(-dist_ij / sigma)    theta[3] = log(sigma)
#   "gaussian" : W_ij = exp(-dist_ij / sigma^2)  theta[3] = log(sigma)
#   "linear"   : W_ij = max(1 - dist_ij, 0)      (no theta[3])
# theta[1] = log(tau), theta[2] = log(d - 1).


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Pairwise Gower distance ----
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Gower-style distance between adjacent links (only the pairs ui[k], uj[k]).
#   squared = FALSE (standard Gower), per component:
#     numeric : |x_i - x_j| / range(x)
#     ordinal : |rank_i - rank_j| / (K - 1)
#   squared = TRUE: the same, squared per component.
#   binary / nominal: 0 if equal, 1 if different (same for both).
# The result is the mean over components and lies in [0, 1].
compute_pairwise_gower_dist <- function(df, ui, uj,
                                        similarity_covariates,
                                        ordinal_levels = list(),
                                        squared = TRUE) {

  if (is.null(similarity_covariates))
    similarity_covariates <- c("maxLanes", "minLanes",
                               "highestSpeedLimit", "lowestSpeedLimit",
                               "lastYearAadt_logAadt",
                               "hasOnlyPublicTransportLanes", "isRamp",
                               "roadCategory", "functionClass", "roadSystem")

  missing_cols <- setdiff(similarity_covariates, names(df))
  if (length(missing_cols) > 0)
    stop("similarity_covariates not found in data: ", paste(missing_cols, collapse = ", "))

  detect_type <- function(x) {
    if (is.logical(x)) return("binary")
    if (is.factor(x) || is.character(x)) return("categorical")
    if (is.numeric(x) || is.integer(x)) {
      if (all(unique(x[!is.na(x)]) %in% c(0L, 1L))) return("binary")
      return("numeric")
    }
    "numeric"
  }

  p          <- length(similarity_covariates)
  dist_total <- numeric(length(ui))

  for (col in similarity_covariates) {
    xi <- df[[col]][ui]
    xj <- df[[col]][uj]

    if (col %in% names(ordinal_levels)) {
      # Ordinal: normalised rank difference (squared if squared = TRUE)
      lvls  <- ordinal_levels[[col]]
      K     <- length(lvls)
      ri    <- match(as.character(xi), as.character(lvls)) - 1L
      rj    <- match(as.character(xj), as.character(lvls)) - 1L
      d_abs <- abs(ri - rj) / (K - 1L)
      d     <- if (squared) d_abs^2 else d_abs

    } else if (detect_type(df[[col]]) == "numeric") {
      r     <- diff(range(df[[col]], na.rm = TRUE))
      if (r == 0) r <- 1
      d_abs <- abs(as.numeric(xi) - as.numeric(xj)) / r
      d     <- if (squared) d_abs^2 else d_abs

    } else {
      # binary or nominal categorical: 0 if equal, 1 if different (same for both)
      d <- as.numeric(as.character(xi) != as.character(xj))
    }

    d[is.na(d)] <- 1   # treat NA as maximally dissimilar
    dist_total  <- dist_total + d
  }

  dist_total / p   # mean per-component distance in [0, 1]
}


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# rgeneric model ----
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# INLA rgeneric definition. Not called directly: it is wrapped by
# INLA::inla.rgeneric.define() in build_weighted_besag_model(), which injects
# n, ui, uj, dist_vals, sigma_init and weight_fn. The function body may only use
# those, theta, and namespaced functions, because INLA evaluates it in its own
# environment.
inla_rgeneric_weighted_besag <- function(cmd, theta) {

  graph <- function() {
    Matrix::sparseMatrix(
      i    = c(ui, uj, seq_len(n)),
      j    = c(uj, ui, seq_len(n)),
      x    = 1,
      dims = c(n, n)
    )
  }

  Q <- function() {
    # tryCatch prevents R errors from crashing INLA's C code (segfault).
    # Fallback returns a safe SPD matrix matching graph() sparsity pattern.
    tryCatch({
      tau <- exp(theta[1])
      d   <- exp(theta[2]) + 1.0        # shift >= 1 keeps Q well-conditioned

      # Compute edge weights from dist_vals using the chosen kernel
      sim_vals <- if (weight_fn == "linear") {
        # Parameter-free: w = max(1 - d, 0). Larger distance -> less similarity.
        pmax(1 - dist_vals, 0)
      } else if (weight_fn == "laplacian") {
        # Exponential / OU kernel: sharper decay, better for discrete-heavy data.
        sigma <- pmax(exp(theta[3]), 1e-6)
        pmax(exp(-pmin(dist_vals / sigma, 700)), 1e-10)
      } else {
        # Gaussian (RBF) kernel: smooth decay.
        sigma <- pmax(exp(theta[3]), 1e-6)
        pmax(exp(-pmin(dist_vals / sigma^2, 700)), 1e-10)
      }

      W        <- Matrix::sparseMatrix(i = c(ui, uj), j = c(uj, ui),
                                       x = rep(sim_vals, 2), dims = c(n, n))
      Q0_local <- Matrix::Diagonal(x = Matrix::rowSums(W)) - W
      tau * (d * Matrix::Diagonal(n) + Q0_local)
    }, error = function(e) {
      W_fb <- Matrix::sparseMatrix(i = c(ui, uj), j = c(uj, ui),
                                   x = rep(1, 2 * length(ui)), dims = c(n, n))
      Matrix::Diagonal(x = Matrix::rowSums(W_fb)) - W_fb + Matrix::Diagonal(n)
    })
  }

  mu             <- function() numeric(n)
  log.norm.const <- function() numeric(0)
  quit           <- function() invisible()
  log.prior <- function() {
    # log-Gamma(1, 5e-5) on tau and d - 1.
    # For laplacian/gaussian: Normal on log(scale) centred at log(sigma_init).
    # For linear: no scale parameter, prior is only on tau and d.
    lp_gamma <- function(theta_k, a = 1, b = 5e-5) a * theta_k - b * exp(theta_k)
    base_lp  <- lp_gamma(theta[1]) + lp_gamma(theta[2])
    if (weight_fn == "linear") base_lp
    else base_lp + stats::dnorm(theta[3], mean = log(sigma_init), sd = 1.0, log = TRUE)
  }

  initial <- function() {
    # "linear" has 2 hyperparameters; laplacian/gaussian have 3.
    if (weight_fn == "linear") c(0, 0)
    else c(0, 0, log(sigma_init))
  }

  switch(cmd,
         graph          = graph(),
         Q              = Q(),
         mu             = mu(),
         log.norm.const = log.norm.const(),
         log.prior      = log.prior(),
         initial        = initial(),
         quit           = quit()
  )
}


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Builder ----
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Computes edge distances from the adjacency matrix and similarity covariates,
# and returns the INLA rgeneric model together with the distances.
#
# @param data Data frame with one row per link, in the same order as
#   `adjacency_matrix`.
# @param adjacency_matrix Square sparse adjacency matrix (assumed symmetric).
# @return List with `model` (an `inla.rgeneric` object) and `dist_vals`
#   (distances in [0, 1], one per undirected edge).
build_weighted_besag_model <- function(data,
                                       adjacency_matrix,
                                       similarity_covariates = NULL,
                                       ordinal_levels        = list(),
                                       distance_type         = "gower",
                                       weight_fn             = "laplacian") {

  n <- nrow(data)

  adj_trip   <- Matrix::summary(methods::as(adjacency_matrix, "dgCMatrix"))
  mask_upper <- adj_trip$i < adj_trip$j
  ui         <- adj_trip$i[mask_upper]
  uj         <- adj_trip$j[mask_upper]

  dist_vals <- compute_pairwise_gower_dist(
    df                    = data,
    ui                    = ui,
    uj                    = uj,
    similarity_covariates = similarity_covariates,
    ordinal_levels        = ordinal_levels,
    squared               = (distance_type == "gower_squared")
  )

  # sigma_init: median non-zero distance, used as length-scale prior centre
  # and initial value for theta[3] (laplacian/gaussian). Not used for "linear".
  # Falls back to 0.5 if all distances are zero (e.g. binary covariate constant
  # across all neighbours), preventing log(NA) from crashing INLA.
  nz_dists   <- dist_vals[dist_vals > 0]
  sigma_init <- if (length(nz_dists) > 0) stats::median(nz_dists) else 0.5

  message("  Gower dist range: [", round(min(dist_vals), 4), ", ",
          round(max(dist_vals), 4), "] | sigma_init = ", round(sigma_init, 4),
          " | distance_type = ", distance_type, " | weight_fn = ", weight_fn)

  model <- INLA::inla.rgeneric.define(
    inla_rgeneric_weighted_besag,
    n          = n,
    ui         = ui,
    uj         = uj,
    dist_vals  = dist_vals,
    sigma_init = sigma_init,
    weight_fn  = weight_fn
  )

  list(model = model, dist_vals = dist_vals)
}
