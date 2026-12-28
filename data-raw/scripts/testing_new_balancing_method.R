# Traffic links: Load and preprocess

library(tidyverse)

year <-  2025
raw_path <- "data-raw/"


# Testing plan:
# 1. Solver and eps:
#      Tests balancing without clustering on small region (Buskerud)
# 2. Clusters against whole:
#      Compares sparse solver against regular clustered balancing on whole region
# 3. Negative-value handling:
#      Compares sparse method with and without locking.

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 1. Solver and eps: Tests balancing without clustering on small region (Buskerud) ----
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


# BUSKERUD DATA
preprocessed_traffic_links <- preprocess_traffic_links(buskerud_directed_traffic_links, year = year)

# Bus data: Load and preprocess
bus_aadt <- calculate_bus_aadt(stops_on_traffic_links, bus_counts, year = year)

# Fill missing values and add bus data
prepared_traffic_links <- fill_missing_values(
  df = preprocessed_traffic_links,
  unknown_impute_columns = c("functionClass", "highestSpeedLimit", "lowestSpeedLimit","maxLanes", "minLanes"),
  mode_impute_columns = c("hasOnlyPublicTransportLanes"),
  median_impute_columns = c("lastYearAadt_aadt", "lastYearAadt_heavyRatio",
                            "lastYearAadt_heavyAadt")) |>
  remove_negative_aadt() |>
  add_logLastYear() |>
  join_bus_to_traffic(bus_aadt)

# Adjacency matrix (may take several minutes to run)
adjacency_matrix_buskerud <- build_adjacency_matrix(
  prepared_traffic_links,
  exclude_public_transport = TRUE)

# Balancing clusters
clusters_buskerud <- strategic_network_clustering(
  data = prepared_traffic_links,
  year = year,
  boundary_links = c("Trafikkdata_continuous"))

prepared_traffic_links_buskerud <- prepared_traffic_links
nodes_buskerud <- identify_unbalanceable_nodes(buskerud_nodes, prepared_traffic_links_buskerud)



# FULL DATA SETS
prepared_traffic_links <- readRDS(paste0(raw_path, "prepared_data/prepared_traffic_links", year, ".rds"))
nodes <- readRDS(paste0(raw_path, "prepared_data/prepared_nodes", year, ".rds"))
adjacency_matrix <- readRDS(paste0(raw_path, "prepared_data/adjacency_matrix", year, ".rds"))
clusters <- readRDS(paste0(raw_path, "prepared_data/clusters", year, ".rds"))



# BUKSERUD MODEL

covariates <- ~ functionalRoadClass:maxLanes +
  functionalRoadClass:roadCategory +
  minLanes:roadCategory + functionalRoadClass +
  maxLanes + roadCategory +
  hasOnlyPublicTransportLanes +
  functionalRoadClass*isRamp +
  lastYearAadt_logAadt

inla_model_buskerud <- fit_inla_model(
  data = prepared_traffic_links_buskerud,
  adjacency_matrix_buskerud,
  fixed_effects = covariates,
  iid_effects = "roadSystem",
  family = "poisson")

inla_model_buskerud

predictions_buskerud <- dplyr::full_join(prepared_traffic_links_buskerud, inla_model_buskerud$predictions)



# Compare old and sparse balancing on Buskerud data

library(tidyverse)

# Old method: one group, hard constraints
time_old <- system.time(
  balanced_old <- balance_predictions(data = predictions_buskerud,
                                      nodes = nodes_buskerud,
                                      balancing_grouping_variable = NULL,
                                      nodes_to_balance = "complete nodes",
                                      year = year)
)


# Sparse method: same data, no locking, three values of eps
eps_values <- c(1e-4, 1e-6, 1e-8)
balanced_sparse <- map(eps_values, \(e) {
  timing <- system.time(
    res <- balance_predictions(data = predictions_buskerud,
                               nodes = nodes_buskerud,
                               balancing_grouping_variable = NULL,
                               nodes_to_balance = "complete nodes",
                               year = year,
                               method = "sparse",
                               eps = e,
                               lock_negative = FALSE)
  )
  list(eps = e, res = res, seconds = unname(timing["elapsed"]))
})

# Comparison

# Balanced data frame from either a data frame or a list with $results
get_results <- function(x) if (is.data.frame(x)) x else x$balanced_res

old <- get_results(balanced_old) |>
  select(id, pred_old = balanced_pred, sd_old = balanced_sd)

comparison <- map(balanced_sparse, \(s) {
  get_results(s$res) |>
    select(id, pred_new = balanced_pred, sd_new = balanced_sd) |>
    inner_join(old, by = "id") |>
    summarise(eps = s$eps,
              seconds_sparse = s$seconds,
              n_links = n(),
              n_negative_new = sum(pred_new < 0),
              max_abs_diff = max(abs(pred_new - pred_old)),
              max_rel_diff = max(abs(pred_new - pred_old) / pmax(pred_old, 1)),
              max_abs_diff_nonneg = max(abs(pred_new - pred_old)[pred_new >= 0]),
              sd_ratio_min = min(sd_new / sd_old),
              sd_ratio_max = max(sd_new / sd_old))
}) |>
  list_rbind() |>
  mutate(seconds_old = unname(time_old["elapsed"]))

comparison

# Conclusion:
# Largest difference is 131 vehicles, 14.5% relative.
# The sparse sd is equal to or smaller than the old sd.
# No negatives (even though we have not locked the values)
# Approximately equal runtime.


for (tol in c(1e-10)){#1e-8, 1e-10, 1e-12, 1e-13)) {
  options(xdt_ginv_tol = tol)
  balanced_old_tol <- balance_predictions(data = predictions_buskerud,
                                          nodes = nodes_buskerud,
                                          balancing_grouping_variable = NULL,
                                          nodes_to_balance = "complete nodes",
                                          year = year)
  # compare balanced_old_tol$balanced_res to the sparse result as before
}
options(xdt_ginv_tol = NULL)

old_tol <- get_results(balanced_old_tol) |>
  select(id, pred_old = balanced_pred, sd_old = balanced_sd)

comparison <- map(balanced_sparse, \(s) {
  get_results(s$res) |>
    select(id, pred_new = balanced_pred, sd_new = balanced_sd) |>
    inner_join(old_tol, by = "id") |>
    summarise(eps = s$eps,
              seconds_sparse = s$seconds,
              n_links = n(),
              n_negative_new = sum(pred_new < 0),
              max_abs_diff = max(abs(pred_new - pred_old)),
              max_rel_diff = max(abs(pred_new - pred_old) / pmax(pred_old, 1)),
              max_abs_diff_nonneg = max(abs(pred_new - pred_old)[pred_new >= 0]),
              sd_ratio_min = min(sd_new / sd_old),
              sd_ratio_max = max(sd_new / sd_old))
}) |>
  list_rbind() |>
  mutate(seconds_old = unname(time_old["elapsed"]))

comparison


# Where do old and sparse differ?

new <- get_results(balanced_sparse[[3]]$res)   # eps = 1e-8
old <- get_results(balanced_old)


diff_links <- new |>
  select(id, #inla_pred, inla_sd,
         pred_new = balanced_pred, sd_new = balanced_sd) |>
  inner_join(old |> select(id, pred_old = balanced_pred, sd_old = balanced_sd), by = "id") |>
  inner_join(predictions_buskerud) |>
  mutate(is_measured = !is.na(aadt),
         abs_diff = abs(pred_new - pred_old),
         sd_ratio = sd_new / sd_old)

# Measured against unmeasured links
diff_links |>
  group_by(is_measured) |>
  summarise(n = n(),
            share_differing = mean(abs_diff > 1),
            max_abs_diff = max(abs_diff),
            median_sd_ratio = median(sd_ratio),
            min_sd_ratio = min(sd_ratio))

# The worst links
biggest_diff <- diff_links |> arrange(desc(abs_diff)) |> head(20)

# Conclusion:
# The sparse balancing computes the same Bayesian posterior as the dense method.
# The only mathematical difference is the small variance eps on the flow
# constraints, which changes predictions by less than 0.0001 vehicles/day.

# On Buskerud (1,774 links), the default dense method differed from the sparse
# one by up to 131 vehicles/day (14.5%), with posterior sd up to about 14 times
# larger. The cause was the pseudoinverse tolerance in MASS::ginv().
# With capped prior variances (41 links at 1e10), the default relative tolerance
# of about 1.5e-8 discards singular values below roughly 150, and some of those
# carry real measurement information.

# With a stricter tolerance (1e-10, 1e-12 and 1e-13 all tested), the dense and
# sparse results agree to about 1e-9 relative. Two independent solvers agreeing
# supports the sparse result being correct and the default-tolerance dense
# result being the less accurate one.


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 2. Clusters against whole: Compares sparse solver against regular clustered balancing on whole region ----
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

inla_model <- fit_inla_model(
  data = prepared_traffic_links,
  adjacency_matrix,
  fixed_effects = covariates,
  iid_effects = "roadSystem",
  family = "poisson")

inla_model

predictions <- dplyr::full_join(prepared_traffic_links, inla_model$predictions)


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Clustered against whole-network balancing
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

library(tidyverse)
library(Matrix)

# Settings
eps <- 1e-6
ginv_tol <- 1e-12            # needs the temporary getOption("xdt_ginv_tol") patch
include_default_tol <- FALSE # optional row: production method, default tolerance

run_balance <- function(...) {
  balance_predictions(data = predictions, nodes = nodes,
                      nodes_to_balance = "complete nodes", year = year, ...)
}

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Run the two methods
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Whole network, sparse
time_sparse <- system.time(
  balanced_sparse <- run_balance(balancing_grouping_variable = NULL,
                                 method = "sparse", eps = eps, lock_negative = FALSE)
)

# Clustered, dense, strict tolerance (exact solve per cluster)
options(xdt_ginv_tol = ginv_tol)
time_clustered <- system.time(
  balanced_clustered <- run_balance(balancing_grouping_variable = clusters)
)
options(xdt_ginv_tol = NULL)

c(sparse = time_sparse[["elapsed"]], clustered = time_clustered[["elapsed"]])

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Link-level differences
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# ref is the reference (whole network), alt the run compared against it
compare_links <- function(ref, alt) {
  inner_join(
    ref$balanced_res |> select(id, pred_ref = balanced_pred, sd_ref = balanced_sd),
    alt$balanced_res |> select(id, nduplicates, pred_alt = balanced_pred, sd_alt = balanced_sd),
    by = "id") |>
    mutate(abs_diff = abs(pred_alt - pred_ref),
           rel_diff = abs_diff / pmax(pred_ref, 1),
           z_diff = abs_diff / sd_ref)
}

shares <- function(d) {
  summarise(d, n = n(),
            share_over_1pct = mean(rel_diff > 0.01),
            share_z_over_0.25 = mean(z_diff > 0.25),
            share_z_over_1 = mean(z_diff > 1))
}

d <- compare_links(balanced_sparse, balanced_clustered)
shares(d)

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Distance from the nodes dropped by the clustering
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Whole-network constraint matrix; columns follow the row order of `predictions`
A1 <- abs(balanced_sparse$diagnostics[[1]]$incidence_matrix)

# Link-to-cluster membership (a link can belong to several clusters)
membership <- predictions |>
  mutate(link_idx = row_number()) |>
  select(link_idx, parentTrafficLinkId) |>
  inner_join(clusters, by = c(parentTrafficLinkId = "id"), relationship = "many-to-many") |>
  distinct(link_idx, cluster_id)

M <- sparseMatrix(i = membership$link_idx,
                  j = as.integer(factor(membership$cluster_id)),
                  x = 1, dims = c(nrow(predictions), n_distinct(membership$cluster_id)))

# A node is kept if some cluster contains all of its incident links
degree <- rowSums(A1)
in_cluster <- Matrix::summary(methods::as(A1 %*% M, "TsparseMatrix"))
kept <- unique(in_cluster$i[in_cluster$x == degree[in_cluster$i]])
dropped <- setdiff(seq_len(nrow(A1)), kept)

# Hops (through shared nodes) from the links next to a dropped node
hops_from <- function(A1, sources) {
  adj <- crossprod(A1)
  dist <- rep(Inf, ncol(A1))
  dist[sources] <- 0
  frontier <- sources
  hop <- 0
  while (length(frontier) > 0) {
    hop <- hop + 1
    reached <- which(colSums(adj[frontier, , drop = FALSE]) > 0)
    frontier <- reached[is.infinite(dist[reached])]
    dist[frontier] <- hop
  }
  dist
}

cut_links <- which(colSums(A1[dropped, , drop = FALSE]) > 0)
hop_levels <- c("0", "1", "2", "3-5", "6-10", ">10", "no path")

d <- d |>
  left_join(tibble(id = predictions$id, hops = hops_from(A1, cut_links)), by = "id") |>
  mutate(hop_bin = case_when(
    is.infinite(hops) ~ "no path",
    TRUE ~ as.character(cut(hops, c(-1, 0, 1, 2, 5, 10, Inf), labels = hop_levels[1:6]))
  ) |> factor(levels = hop_levels))

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Results
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Differences by distance to the nearest dropped node
by_distance <- d |>
  group_by(hop_bin) |>
  summarise(n = n(),
            share_over_1pct = mean(rel_diff > 0.01),
            share_z_over_0.25 = mean(z_diff > 0.25),
            p95_rel_diff = quantile(rel_diff, 0.95))
by_distance

by_distance |>
  pivot_longer(starts_with("share"), names_to = "measure", values_to = "share") |>
  ggplot(aes(hop_bin, share, fill = measure)) +
  geom_col(position = "dodge") +
  scale_y_continuous(labels = scales::percent) +
  labs(x = "Hops from nearest node dropped by the clustering",
       y = "Share of links", fill = NULL,
       title = "Clustered against whole-network balancing")

# Posterior sd at links in several clusters (averaged duplicates).
# Links where the old method returns the raw INLA sd (sd_alt > 1e6) are left out.
d |>
  filter(sd_alt < 1e6) |>
  group_by(in_several_clusters = nduplicates > 1) |>
  summarise(n = n(), median_sd_ratio = median(sd_alt / sd_ref))

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Optional: production method with default tolerance
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

if (include_default_tol) {
  # Slow; reuse an earlier run here if you have one saved
  balanced_default <- run_balance(balancing_grouping_variable = clusters)
  bind_rows(strict = shares(d), default = shares(compare_links(balanced_sparse, balanced_default)),
            .id = "old_tolerance")
}




# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 3. Negative-value handling: Compares sparse with and without locking ----
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

timing_lock_neg <- system.time(
  res_lock_neg <- balance_predictions(data = predictions,
                             nodes = nodes,
                             balancing_grouping_variable = NULL,
                             nodes_to_balance = "complete nodes",
                             year = year,
                             method = "sparse",
                             eps = 1e-6,
                             lock_negative = TRUE)
)


timing_no_lock_neg <- system.time(
  res_no_lock_neg <- balance_predictions(data = predictions,
                             nodes = nodes,
                             balancing_grouping_variable = NULL,
                             nodes_to_balance = "complete nodes",
                             year = year,
                             method = "sparse",
                             eps = 1e-6,
                             lock_negative = FALSE)
)


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Locking of negative values ----
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Whole-network constraint matrix; columns follow the row order of `predictions`
A1_signed <- res_lock_neg$diagnostics[[1]]$incidence_matrix
locked_ids <- res_lock_neg$diagnostics$locked

# Net flow at each node for a balanced result
net_flow <- function(res) {
  x <- res$balanced_res$balanced_pred[match(predictions$id, res$balanced_res$id)]
  abs(as.vector(A1_signed %*% x))
}
diag_of <- function(res) res$diagnostics[[1]]$diagnostics

# Size of the problem, runtime and conservation
overview <- tibble(
  run = c("clip afterwards", "lock"),
  seconds = c(timing_no_lock_neg[["elapsed"]], timing_lock_neg[["elapsed"]]),
  solves = c(diag_of(res_no_lock_neg)$iterations, diag_of(res_lock_neg)$iterations),
  below_zero_count = c(diag_of(res_no_lock_neg)$below_zero_count,
                       diag_of(res_lock_neg)$below_zero_count),
  locked_links = c(NA, length(locked_ids)),
  max_net_flow = c(max(net_flow(res_no_lock_neg)), max(net_flow(res_lock_neg))),
  nodes_over_1_vehicle = c(sum(net_flow(res_no_lock_neg) > 1), sum(net_flow(res_lock_neg) > 1)),
  nodes = nrow(A1_signed)
)
overview

# Link-level differences: reference is clipping, alternative is locking
d_lock <- compare_links(res_no_lock_neg, res_lock_neg)
shares(d_lock)

# Distance from the locked links
hop_levels <- c("0", "1", "2", "3-5", "6-10", ">10", "no path")
bin_hops <- function(h) {
  case_when(is.infinite(h) ~ "no path",
            TRUE ~ as.character(cut(h, c(-1, 0, 1, 2, 5, 10, Inf), labels = hop_levels[1:6]))) |>
    factor(levels = hop_levels)
}

locked_idx <- which(predictions$id %in% locked_ids)
d_lock <- d_lock |>
  left_join(tibble(id = predictions$id,
                   hops_locked = hops_from(abs(A1_signed), locked_idx)), by = "id") |>
  mutate(hop_bin = bin_hops(hops_locked))

d_lock |>
  group_by(hop_bin) |>
  summarise(n = n(),
            share_over_1pct = mean(rel_diff > 0.01),
            share_z_over_0.25 = mean(z_diff > 0.25),
            p95_rel_diff = quantile(rel_diff, 0.95),
            max_abs_diff = max(abs_diff))

# Uncertainty at locked links against all other links
d_lock |>
  group_by(locked = id %in% locked_ids) |>
  summarise(n = n(),
            median_sd_clip = median(sd_ref),
            median_sd_lock = median(sd_alt),
            median_sd_ratio = median(sd_alt / sd_ref))

# Doubtful locks: prior mean clearly above zero, but forced to 0 by the neighbours
doubtful <- predictions |>
  filter(id %in% locked_ids) |>
  transmute(id, inla_pred, inla_sd, z_prior = inla_pred / inla_sd)

doubtful |> summarise(n = n(), n_z_over_1 = sum(z_prior > 1), n_z_over_2 = sum(z_prior > 2))
doubtful |> arrange(desc(z_prior)) |> head(10)
