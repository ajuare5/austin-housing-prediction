# Load packages and dataset
library(readr)
library(dplyr)
library(tidycensus)
library(geosphere)
library(randomForest)

# Load data
austinhouses <- read_csv("austinhouses.csv")
austinhouses_holdout <- read_csv("austinhouses_holdout.csv")

# ZIP-level ACS data
census_api_key("42f7c4f813a4e9e487df09ecb72dfaa257351fd8", install = FALSE)
zip_vars <- c(median_income = "B19013_001", pct_bachelors = "DP02_0067PE")
zip_data <- get_acs(
  geography = "zcta",
  variables = zip_vars,
  year = 2021,
  survey = "acs5",
  output = "wide"
)

# Clean ZIP features
zip_data <- zip_data %>%
  rename(zipcode = GEOID) %>%
  select(zipcode,
         median_income = median_incomeE,
         pct_bachelors = pct_bachelors)

# Join ZIP data
austinhouses$zipcode <- as.character(austinhouses$zipcode)
austinhouses_holdout$zipcode <- as.character(austinhouses_holdout$zipcode)
zip_data$zipcode <- as.character(zip_data$zipcode)
austinhouses <- left_join(austinhouses, zip_data, by = "zipcode")
austinhouses_holdout <- left_join(austinhouses_holdout, zip_data, by = "zipcode")

# Keyword Parsing from description
parse_keyword <- function(df, keyword, new_col) {
  df[[new_col]] <- grepl(keyword, df$description, ignore.case = TRUE)
  return(df)
}

feature_keywords <- list(
  pool = "has_pool", renovated = "has_renovated", remodeled = "has_remodeled",
  updated = "has_updated", view = "has_view", luxury = "has_luxury",
  gourmet = "has_gourmet_kitchen", spa = "has_spa_description",
  fireplace = "has_fireplace", hardwood = "has_hardwood_floors",
  modern = "has_modern_features"
)

luxury_keywords <- list(
  "lake travis" = "mentions_lake_travis",
  "barton creek" = "mentions_barton_creek", "tarrytown" = "mentions_tarrytown",
  "clarksville" = "mentions_clarksville", "pemberton" = "mentions_pemberton"
)

# Add these to your luxury_keywords list
extra_luxury_keywords <- list(
  "gated" = "has_gated",
  "custom" = "has_custom",
  "estate" = "has_estate",
  "gourmet" = "has_gourmet",
  "chef" = "has_chef",
  "designer" = "has_designer",
  "exclusive" = "has_exclusive",
  "penthouse" = "has_penthouse"
)

# Append to existing loop
for (kw in names(extra_luxury_keywords)) {
  austinhouses <- parse_keyword(austinhouses, kw, extra_luxury_keywords[[kw]])
  austinhouses_holdout <- parse_keyword(austinhouses_holdout, kw, extra_luxury_keywords[[kw]])
}


for (kw in names(feature_keywords)) {
  austinhouses <- parse_keyword(austinhouses, kw, feature_keywords[[kw]])
  austinhouses_holdout <- parse_keyword(austinhouses_holdout, kw, feature_keywords[[kw]])
}
for (kw in names(luxury_keywords)) {
  austinhouses <- parse_keyword(austinhouses, kw, luxury_keywords[[kw]])
  austinhouses_holdout <- parse_keyword(austinhouses_holdout, kw, luxury_keywords[[kw]])
}

# Drop text columns
austinhouses <- austinhouses %>% select(-streetAddress, -description)
austinhouses_holdout <- austinhouses_holdout %>% select(-streetAddress, -description)

# Convert booleans to numeric
bool_vars <- c("hasAssociation", "hasGarage", "hasSpa", "hasView")
convert_bool <- function(df, vars) {
  for (var in vars) {
    df[[var]] <- as.numeric(df[[var]] == TRUE)
  }
  return(df)
}
austinhouses <- convert_bool(austinhouses, bool_vars)
austinhouses_holdout <- convert_bool(austinhouses_holdout, bool_vars)

# Categorical variables
austinhouses$zipcode <- as.factor(austinhouses$zipcode)
austinhouses_holdout$zipcode <- as.factor(austinhouses_holdout$zipcode)

# Engineered Features
austinhouses$house_age <- austinhouses$latest_saleyear - austinhouses$yearBuilt
austinhouses_holdout$house_age <- austinhouses_holdout$latest_saleyear - austinhouses_holdout$yearBuilt

age_bins <- c(-Inf, 2, 5, 10, 20, 40, Inf)
age_labels <- c("Brand_New", "Nearly_New", "Modern", "Established", "Older", "Vintage")
austinhouses$age_category <- cut(austinhouses$house_age, breaks = age_bins, labels = age_labels)
austinhouses_holdout$age_category <- cut(austinhouses_holdout$house_age, breaks = age_bins, labels = age_labels)

season_bins <- c(0, 3, 6, 9, 12)
season_labels <- c("Winter", "Spring", "Summer", "Fall")
austinhouses$sale_season <- cut(austinhouses$latest_salemonth, breaks = season_bins, labels = season_labels)
austinhouses_holdout$sale_season <- cut(austinhouses_holdout$latest_salemonth, breaks = season_bins, labels = season_labels)

austinhouses$bath_to_bed_ratio <- austinhouses$numOfBathrooms / (austinhouses$numOfBedrooms + 0.1)
austinhouses_holdout$bath_to_bed_ratio <- austinhouses_holdout$numOfBathrooms / (austinhouses_holdout$numOfBedrooms + 0.1)

austinhouses$land_to_building_ratio <- austinhouses$lotSizeSqFt / (austinhouses$livingAreaSqFt + 1)
austinhouses_holdout$land_to_building_ratio <- austinhouses_holdout$lotSizeSqFt / (austinhouses_holdout$livingAreaSqFt + 1)

austinhouses$avg_room_size <- austinhouses$livingAreaSqFt / (austinhouses$numOfBedrooms + austinhouses$numOfBathrooms + 1)
austinhouses_holdout$avg_room_size <- austinhouses_holdout$livingAreaSqFt / (austinhouses_holdout$numOfBedrooms + austinhouses_holdout$numOfBathrooms + 1)

austinhouses$sqft_per_bedroom <- austinhouses$livingAreaSqFt / (austinhouses$numOfBedrooms + 0.1)
austinhouses_holdout$sqft_per_bedroom <- austinhouses_holdout$livingAreaSqFt / (austinhouses_holdout$numOfBedrooms + 0.1)

# Distance features
expensive_places <- data.frame(
  place = c("WestLakeHills", "Rollingwood", "LakeTravis", "Tarrytown", 
            "PembertonHeights", "BartonCreek", "Downtown", 
            "Clarksville", "Zilker", "CircleC", 
            "DrippingSprings", "BeeCave", "SteinerRanch"),
  lat = c(30.2961, 30.2810, 30.4052, 30.2954, 
          30.3026, 30.2856, 30.2672, 
          30.2795, 30.2560, 30.1971,
          30.1902, 30.3080, 30.3750),
  lon = c(-97.8027, -97.7876, -97.9200, -97.7684,
          -97.7528, -97.8689, -97.7431, 
          -97.7607, -97.7656, -97.8771,
          -98.0867, -97.9536, -97.8724)
)


add_distance_features <- function(df, lat_col, lon_col) {
  for (i in 1:nrow(expensive_places)) {
    place_name <- expensive_places$place[i]
    ref_coords <- cbind(expensive_places$lon[i], expensive_places$lat[i])
    df[[paste0("dist_to_", place_name)]] <- distHaversine(
      cbind(df[[lon_col]], df[[lat_col]]), ref_coords
    ) / 1000
  }
  return(df)
}
austinhouses <- add_distance_features(austinhouses, "latitude", "longitude")
austinhouses_holdout <- add_distance_features(austinhouses_holdout, "latitude", "longitude")

# Log transformations
austinhouses$log_livingAreaSqFt <- log(austinhouses$livingAreaSqFt + 1)
austinhouses$log_lotSizeSqFt <- log(austinhouses$lotSizeSqFt + 1)
austinhouses_holdout$log_livingAreaSqFt <- log(austinhouses_holdout$lotSizeSqFt + 1)
austinhouses_holdout$log_lotSizeSqFt <- log(austinhouses_holdout$lotSizeSqFt + 1)

austinhouses$log_price <- log(austinhouses$latestPrice)

# Drop unused columns
drop_vars <- c("livingAreaSqFt", "lotSizeSqFt", "latestPrice", "yearBuilt", 
               "latest_saleyear", "total_rooms", "lot_efficiency", 
               "full_bath_per_bedroom", "latest_saledate", 'homeType')
austinhouses <- austinhouses[ , !(names(austinhouses) %in% drop_vars)]
austinhouses_holdout <- austinhouses_holdout[ , !(names(austinhouses_holdout) %in% drop_vars)]

# Split train/test (80/20 split)
set.seed(23)
train_indices <- sample(nrow(austinhouses), 0.8 * nrow(austinhouses))
train_data <- austinhouses[train_indices, ]
test_data <- austinhouses[-train_indices, ]

###########
########### Methods for Part 1







###########
############ BOTTOM WAS TRUNED IN AS FINAL MODEL
# Define formula and predictors
full_formula <- log_price ~ .
predictors <- setdiff(names(train_data), "log_price")

# Train Bagging Model
set.seed(23)
bag_model <- randomForest(
  formula = full_formula,
  data = train_data,
  mtry = length(predictors),  # Bagging uses all predictors
  importance = TRUE
)

# Train Random Forest Model
set.seed(23)
rf_model <- randomForest(
  formula = full_formula,
  data = train_data,
  mtry = floor(sqrt(length(predictors))),  # Random Forest uses sqrt(p)
  importance = TRUE
)

# Random Forest

# rf_model <- randomForest(
#   formula = full_formula,
#   data = train_data,
#   mtry = 12,        # try different values (e.g. 5, 10, 15)
#   ntree = 1000,
#   nodesize = 3,
#   importance = TRUE
# )
# 
# rf_model2 <- randomForest(
#   formula = full_formula,
#   data = train_data,
#   mtry = 14,           # try increasing gradually
#   ntree = 1500,        # try 500, 1000, 1500
#   nodesize = 3,        # or try 2 or 4
#   importance = TRUE
# )

# best one so far
rf_model3 <- randomForest(
  formula = full_formula,
  data = train_data,
  mtry = 14,          # try 14, 16, 18...
  ntree = 2000,       # increase for smoother ensemble
  nodesize = 3,       # try 2, 3, 4
  importance = TRUE
)


importance(rf_model3)
varImpPlot(rf_model3)

# Evaluate
log_preds_bag <- predict(bag_model, newdata = test_data)
pred_prices_bag <- exp(log_preds_bag)

log_preds_rf <- predict(rf_model3, newdata = test_data)
pred_prices_rf <- exp(log_preds_rf)

actual_prices <- exp(test_data$log_price)
rmse <- function(actual, predicted) sqrt(mean((actual - predicted)^2))

rmse_bag <- rmse(actual_prices, pred_prices_bag)
rmse_rf <- rmse(actual_prices, pred_prices_rf)

cat("Bagging RMSE:", round(rmse_bag, 2), "\n")
cat("Random Forest RMSE:", round(rmse_rf, 2), "\n")



# Lets try to use xgboost
# Load xgboost
library(xgboost)

# Prepare data for xgboost

xgb_train_matrix <- model.matrix(log_price ~ . -1, data = train_data)
xgb_test_matrix <- model.matrix(log_price ~ . -1, data = test_data)

dtrain <- xgb.DMatrix(data = xgb_train_matrix, label = train_data$log_price)
dtest <- xgb.DMatrix(data = xgb_test_matrix)

# Train xgboost model
set.seed(23)
xgb_model <- xgboost(
  data = dtrain,
  nrounds = 250,
  objective = "reg:squarederror",
  eta = 0.1,
  max_depth = 6,
  verbose = 0
)

# Predict and evaluate
log_preds_xgb <- predict(xgb_model, newdata = dtest)
pred_prices_xgb <- exp(log_preds_xgb)
rmse_xgb <- rmse(actual_prices, pred_prices_xgb)
cat("XGBoost RMSE:", round(rmse_xgb, 2), "\n")


# Different blending aproaches


# Blend 1: Weighted RF and Bagging
# 
# blended_preds_rf_bag <- 0.8 * pred_prices_rf + 0.2 * pred_prices_bag
# rmse_rf_bag <- rmse(actual_prices, blended_preds_rf_bag)
# cat("RF + Bagging (80/20) RMSE:", round(rmse_rf_bag, 2), "\n")

# Blend 2: Weighted RF, Bagging, and small XGB weight
blended_preds_all <- 0.7 * pred_prices_rf + 0.2 * pred_prices_bag + 0.1 * pred_prices_xgb
rmse_all <- rmse(actual_prices, blended_preds_all)
cat("Weighted Blend (RF/Bag/XGB = 70/20/10) RMSE:", round(rmse_all, 2), "\n")



# Residuals and predictions from weighted blend
residuals_all <- actual_prices - blended_preds_all

# Plot residuals vs predictions
plot(
  blended_preds_all, residuals_all,
  main = "Residuals vs. Predicted Prices (Weighted Blend)",
  xlab = "Predicted Prices (Weighted Blend)",
  ylab = "Residuals",
  pch = 20, col = "darkblue"
)
abline(h = 0, col = "red", lwd = 2)

# Calculate residuals
resid_bag <- actual_prices - pred_prices_bag
resid_rf <- actual_prices - pred_prices_rf
blended_preds <- 0.7 * pred_prices_rf + 0.2 * pred_prices_bag + 0.1 * pred_prices_xgb
resid_blend <- actual_prices - blended_preds

# Set up side-by-side plots
par(mfrow = c(1, 3), mar = c(5, 4, 4, 2))  # 1 row, 3 columns

# Bagging
plot(pred_prices_bag, resid_bag,
     main = "Bagging",
     xlab = "Predicted Prices", ylab = "Residuals",
     pch = 20, col = "darkblue")
abline(h = 0, col = "red", lwd = 2)

# Random Forest
plot(pred_prices_rf, resid_rf,
     main = "Random Forest",
     xlab = "Predicted Prices", ylab = "Residuals",
     pch = 20, col = "darkgreen")
abline(h = 0, col = "red", lwd = 2)

# Weighted Blend
plot(blended_preds, resid_blend,
     main = "Weighted Blend",
     xlab = "Predicted Prices", ylab = "Residuals",
     pch = 20, col = "darkorange")
abline(h = 0, col = "red", lwd = 2)



# print all rmse

cat("Bagging RMSE:", round(rmse_bag, 2), "\n")
cat("Random Forest RMSE:", round(rmse_rf, 2), "\n")
cat("XGBoost RMSE:", round(rmse_xgb, 2), "\n")
cat("Weighted Blend (RF/Bag/XGB = 70/20/10) RMSE:", round(rmse_all, 2), "\n")



# # Use best (blend # 2 to construct predictions)
# 
# # have to run this becasue some of the zipcodes in the holdout are not in the 
# # non-holdout sets them as just NA, but still keeps there estimate median and bachelors
# austinhouses_holdout$zipcode <- factor(austinhouses_holdout$zipcode, levels = levels(train_data$zipcode))
# 
# # Predict on the holdout set using all three models
# log_preds_rf_holdout <- predict(rf_model3, newdata = austinhouses_holdout)
# log_preds_bag_holdout <- predict(bag_model, newdata = austinhouses_holdout)
# log_preds_xgb_holdout <- predict(xgb_model, newdata = model.matrix(~ . -1, data = austinhouses_holdout))
# 
# # Exponentiate to get back to price scale
# pred_rf <- exp(log_preds_rf_holdout)
# pred_bag <- exp(log_preds_bag_holdout)
# pred_xgb <- exp(log_preds_xgb_holdout)
# 
# # Final blended predictions (70% RF, 20% Bagging, 10% XGBoost)
# final_preds <- 0.7 * pred_rf + 0.2 * pred_bag + 0.1 * pred_xgb
# 
# # Create submission dataframe
# submission <- data.frame(PredictedPrice = final_preds)
# 
# # Write to CSV (no row names, one column, same order as holdout)
# write.csv(submission, "austin_predictions_submission.csv", row.names = FALSE)
# 
# 
# 
# factor_vars <- sapply(austinhouses_holdout, is.factor)
# 
# for (var in names(factor_vars)[factor_vars]) {
#   unseen_levels <- setdiff(levels(austinhouses_holdout[[var]]),
#                            levels(train_data[[var]]))
#   if (length(unseen_levels) > 0) {
#     cat("New levels in", var, ":", unseen_levels, "\n")
#   }
# }
