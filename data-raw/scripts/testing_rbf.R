
library(tictoc)

# Load data
prepared_traffic_links <- readRDS(paste0(raw_path, "prepared_data/prepared_traffic_links", year, ".rds"))
nodes <- readRDS(paste0(raw_path, "prepared_data/prepared_nodes", year, ".rds"))
adjacency_matrix <- readRDS(paste0(raw_path, "prepared_data/adjacency_matrix", year, ".rds"))
clusters <- readRDS(paste0(raw_path, "prepared_data/clusters", year, ".rds"))


covariates <- ~ functionalRoadClass:maxLanes +
  functionalRoadClass:roadCategory +
  minLanes:roadCategory + functionalRoadClass +
  maxLanes + roadCategory +
  hasOnlyPublicTransportLanes + #isFerryRoute + isNorwegianScenicRoute +
  functionalRoadClass*isRamp



covariates_total <- update(covariates, ~ . + lastYearAadt_logAadt)

tic()
inla_model_total <- fit_inla_model(
  data = prepared_traffic_links,
  adjacency_matrix,
  fixed_effects = covariates_total,
  iid_effects = "roadSystem",
  family = "poisson")
toc()

ordinal_levels_road <- list(
  functionClass     = c("unknown", "E", "D", "C", "B", "A"),
  highestSpeedLimit = c("unknown", "20", "30", "40", "50", "60", "70", "80", "90", "100", "110")
)

similarity_covariates_norway <- c(
  "minLanes", "highestSpeedLimit", "functionClass", "lastYearAadt_logAadt"
)

tic()
new_field_model <- fit_inla_model(
  prepared_traffic_links, adjacency_matrix,
  spatial_term          = "besagproper_rbf",
  iid_effects           = "roadSystem",
  ordinal_levels        = ordinal_levels_road,
  similarity_covariates = similarity_covariates_norway,
  family                = "nbinomial",
  distance_type         = "gower",
  weight_fn             = "laplacian"
)
toc()




plot(new_field_model$predictions$inla_pred, inla_model_total$predictions$inla_pred)

predictions_total <- dplyr::full_join(prepared_traffic_links, inla_model_total$predictions)

predictions_rbf <- dplyr::full_join(prepared_traffic_links, new_field_model$predictions)

plot_predictions_against_last_year(predictions_total, balanced = FALSE)

plot_predictions_against_last_year(predictions_rbf, balanced = FALSE)










