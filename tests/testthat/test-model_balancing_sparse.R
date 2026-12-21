# Links 1-3 form a closed loop (rank-deficient), and link 6 = link 4 + link 5.
loop_A1 <- Matrix::sparseMatrix(
  i = c(1, 1, 2, 2, 3, 3, 4, 4, 4),
  j = c(1, 2, 2, 3, 3, 1, 4, 5, 6),
  x = c(-1, 1, -1, 1, -1, 1, -1, -1, 1),
  dims = c(4, 6)
)
loop_pred <- c(40, 55, 60, 100, 30, 120)
loop_sd <- sqrt(c(100, 400, 900, 2500, 400, 3600))

balance_both <- function(aadt, sigma_error, pred = loop_pred, sd = loop_sd,
                         A1 = loop_A1, ...) {
  data <- data.frame(id = seq_along(pred), aadt = aadt, sigma_error = sigma_error)
  capture.output(
    dense <- balance_group_predictions(
      data = data, nodes = NULL, pred = pred, sd = sd,
      constraint_matrix = as.matrix(A1), colname_aadt = "aadt",
      nodes_to_balance = "complete nodes"
    ),
    sparse <- balance_group_sparse(
      data = data, nodes = NULL, pred = pred, sd = sd,
      constraint_matrix = A1, colname_aadt = "aadt",
      nodes_to_balance = "complete nodes", ...
    )
  )
  list(dense = dense, sparse = sparse)
}

test_that("sparse gives the dense result with small eps and no locking", {
  res <- balance_both(aadt = c(50, NA, NA, NA, NA, NA),
                      sigma_error = c(2, NA, NA, NA, NA, NA),
                      eps = 1e-6, lock_negative = FALSE)

  expect_identical(res$dense$diagnostics$method_used, "pseudoinverse")
  expect_equal(res$sparse$results$balanced_pred, res$dense$results$balanced_pred,
               tolerance = 1e-6)
  expect_equal(res$sparse$results$balanced_sd, res$dense$results$balanced_sd,
               tolerance = 1e-4)
  expect_false(any(res$sparse$results$locked))
})

test_that("locking keeps nodes balanced where clipping breaks them", {
  aadt <- c(NA, NA, NA, 100, NA, 60)
  sigma_error <- c(NA, NA, NA, 2, NA, 2)
  clipped <- balance_both(aadt, sigma_error, eps = 1e-6, lock_negative = FALSE)$sparse
  locked <- balance_both(aadt, sigma_error, eps = 1e-6)$sparse

  expect_identical(clipped$diagnostics$below_zero_count, 1L)
  expect_gt(clipped$diagnostics$max_imbalance, 10)
  expect_identical(which(locked$results$locked), 5L)
  expect_true(all(locked$results$balanced_pred >= 0))
  expect_lt(locked$diagnostics$max_imbalance, 1e-3)
})

test_that("locking warns when max_iter is reached", {
  expect_warning(
    res <- balance_both(c(NA, NA, NA, 100, NA, 60), c(NA, NA, NA, 2, NA, 2),
                        max_iter = 1)$sparse,
    "Negative balanced values remain"
  )
  expect_true(all(res$results$balanced_pred >= 0))
})

test_that("a link measured as 0 with prior variance 0 matches dense", {
  res <- balance_both(aadt = c(50, NA, NA, NA, 0, NA),
                      sigma_error = c(2, NA, NA, NA, 0, NA),
                      pred = replace(loop_pred, 5, 0), sd = replace(loop_sd, 5, 0),
                      eps = 1e-6, lock_negative = FALSE)

  expect_equal(res$sparse$results$balanced_pred, res$dense$results$balanced_pred,
               tolerance = 1e-6)
  expect_equal(res$sparse$results$balanced_sd, res$dense$results$balanced_sd,
               tolerance = 1e-4)
})

test_that("groups with nothing to balance or only measurements match dense", {
  empty <- balance_both(aadt = rep(NA_real_, 6), sigma_error = rep(NA_real_, 6),
                        A1 = loop_A1[0, , drop = FALSE])
  expect_identical(empty$sparse$results$balanced_pred, loop_pred)
  expect_equal(empty$sparse$results$balanced_sd, loop_sd)

  measured <- balance_both(aadt = c(45, 50, 55, 90, 35, 125), sigma_error = rep(2, 6),
                           eps = 1e-6, lock_negative = FALSE)
  expect_equal(measured$sparse$results$balanced_pred,
               measured$dense$results$balanced_pred, tolerance = 1e-6)
  expect_equal(measured$sparse$results$balanced_sd,
               measured$dense$results$balanced_sd, tolerance = 1e-4)
})

test_that("inla.qinv gives the same posterior variance as the dense inverse", {
  skip_if_not_installed("INLA")
  A <- rbind(loop_A1, Matrix::sparseMatrix(i = 1, j = 1, x = 1, dims = c(1, 6)))
  prior_var <- replace(loop_sd^2, 5, 0)
  S <- Matrix::forceSymmetric(
    A %*% Matrix::Diagonal(x = prior_var) %*% Matrix::t(A) +
      Matrix::Diagonal(x = c(rep(1e-4, 4), 4))
  )

  expect_equal(posterior_variance_sparse(S, A, prior_var, dense_max_rows = 0),
               posterior_variance_sparse(S, A, prior_var), tolerance = 1e-6)
})

test_that("measured links need a measurement error", {
  expect_error(
    capture.output(balance_group_sparse(
      data = data.frame(id = 1:6, aadt = c(50, NA, NA, NA, NA, 60),
                        sigma_error = c(2, NA, NA, NA, NA, NA)),
      nodes = NULL, pred = loop_pred, sd = loop_sd, constraint_matrix = loop_A1,
      colname_aadt = "aadt", nodes_to_balance = "complete nodes"
    )),
    "Measured links without measurement error: 6"
  )
})

test_that("balance_predictions runs sparse as one group and reports diagnostics", {
  local_mocked_bindings(
    build_incidence_matrix = function(...) loop_A1
  )
  data <- data.frame(
    id = 1:6, parentTrafficLinkId = 1:6, aadt = c(NA, NA, NA, 100, NA, 60),
    inla_pred = loop_pred, inla_sd = loop_sd,
    traffic_volume_source = "Trafikkdata_continuous",
    traffic_volume_year = 2025, coverage = 1
  )
  capture.output(
    res <- balance_predictions(data, nodes = NULL, balancing_grouping_variable = NULL,
                               nodes_to_balance = "complete nodes", year = 2025,
                               method = "sparse")
  )

  expect_identical(names(res$balanced_res),
                   c("id", "nduplicates", "balanced_pred", "balanced_sd"))
  expect_identical(res$diagnostics$locked, 5L)
  expect_lt(res$diagnostics$max_imbalance, 1e-2)
  expect_true(all(res$balanced_res$balanced_pred >= 0))
})

test_that("incidence matrix gives one row per flow component and skips boundary nodes", {
  movement <- function(incoming, outgoing) {
    sprintf('{"incomingId": "%s", "outgoingIds": [%s]}', incoming,
            paste0('"', outgoing, '"', collapse = ", "))
  }
  nodes <- data.frame(
    id = c("n1", "n2", "n3"),
    legalTurningMovements = c(
      # Two independent flow components.
      paste0("[", movement("a", "b"), ", ", movement("c", c("d", "e")), "]"),
      # Boundary node: link "x" is not in the data.
      paste0("[", movement("b", "x"), "]"),
      NA
    ),
    unbalanceable_node = FALSE,
    i_intersection = FALSE
  )
  links <- data.frame(
    id = c("e", "a", "b", "c", "d"),
    startTrafficNodeId = c("n1", "n0", "n1", "n0", "n1"),
    endTrafficNodeId = c("n3", "n1", "n2", "n1", "n3")
  )

  A1 <- build_incidence_matrix(nodes, links, nodes_to_balance = "complete nodes")

  expect_identical(colnames(A1), links$id)
  expect_identical(unname(A1), rbind(c(0, -1, 1, 0, 0), c(1, 0, 0, -1, 1)))
  expect_identical(rownames(A1), c("n1_component_1_passthrough", "n1_component_2_split"))

  # Only nodes without turning movements.
  no_movements <- data.frame(id = "z", startTrafficNodeId = "n3", endTrafficNodeId = "n3")
  expect_identical(dim(build_incidence_matrix(nodes, no_movements, "complete nodes")), c(0L, 1L))

  # A duplicated link id gets an entry in each of its columns.
  A1_dup <- build_incidence_matrix(nodes, rbind(links, links[2, ]), "complete nodes")
  expect_identical(unname(A1_dup[, 6]), A1[, 2, drop = TRUE] |> unname())
})

test_that("sparse balances Buskerud as one network, total and heavy", {
  skip_on_cran()
  capture.output({
    links <- preprocess_traffic_links(buskerud_directed_traffic_links, year = 2025)
    nodes <- identify_unbalanceable_nodes(buskerud_nodes, links)
  })
  # A synthetic first estimate instead of INLA tests the balancing alone.
  links$inla_pred <- dplyr::coalesce(links$lastYearAadt_aadt, 500)
  links$inla_sd <- 0.3 * links$inla_pred + 1
  links$inla_pred_heavy <- 0.1 * links$inla_pred
  links$inla_sd_heavy <- 0.3 * links$inla_pred_heavy + 1
  A1 <- build_incidence_matrix(nodes, links, "complete nodes", sparse = TRUE)

  for (heavy_vehicle in c(FALSE, TRUE)) {
    capture.output(
      res <- balance_predictions(links, nodes, balancing_grouping_variable = NULL,
                                 nodes_to_balance = "complete nodes", year = 2025,
                                 heavy_vehicle = heavy_vehicle, method = "sparse")
    )
    pred <- res$balanced_res[[if (heavy_vehicle) "balanced_pred_heavy" else "balanced_pred"]]
    pred <- pred[match(links$id, res$balanced_res$id)]

    expect_false(anyNA(pred))
    expect_true(all(pred >= 0))
    expect_lt(max(abs(as.vector(A1 %*% pred))), 0.01)
  }
})
