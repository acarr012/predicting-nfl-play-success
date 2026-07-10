rm(list = ls())

#Reading in Data from my RDS file
nfl <- readRDS("Final Proj/nfl_clean.rds")

############################################################
# Random Forest Building and Analysis
############################################################

# Load required packages
library(tidymodels)
library(randomForest)
library(pROC)
library(ggplot2)
library(dplyr)

set.seed(172)

############################################################
# Create training and testing datasets
############################################################

RNGkind(sample.kind = "default")
train.idx <- sample(x = 1:nrow(nfl), size = floor(0.8 * nrow(nfl)))
train.df <- nfl[train.idx, ]
test.df  <- nfl[-train.idx, ]

############################################################
# Tuning the forest (using tidymodels)
############################################################

nfl_model <- rand_forest(
  mtry  = tune(),    # tuning the mtry parameter
  trees = 500        # number of trees
) %>%
  set_mode("classification") %>%
  set_engine("randomForest")

# Recipe: use training data because we are training the model
nfl_rec <- recipe(playsuccess ~ ., data = train.df)

# Workflow: model + recipe
nfl_wf <- workflow() %>%
  add_model(nfl_model) %>%
  add_recipe(nfl_rec)

# 5-fold cross-validation
folds <- vfold_cv(train.df, v = 5)

# Tune mtry over a grid (example: here grid is fixed at mtry = 6, 
# but you can change to a range if you want to search more values)
nfl_tuned <- tune_grid(
  nfl_wf,
  resamples = folds,
  grid = tibble(mtry = 6),
  metrics = metric_set(roc_auc)
)

# Collect tuning metrics
nfl_results <- nfl_tuned %>%
  collect_metrics()

# Plot AUC vs mtry
ggplot(data = nfl_results) +
  geom_line(aes(x = mtry, y = mean)) +
  geom_point(aes(x = mtry, y = mean)) +
  labs(
    x = "m (mtry) value",
    y = "Area Under the Curve (AUC)"
  ) +
  theme_bw() +
  scale_x_continuous(breaks = c(1:27))

# Choose best hyperparameters using AUC
best_params <- select_best(nfl_tuned, metric = "roc_auc")

# (From your notes / AUC results you wrote in the Rmd):
# mtry 2  AUC = 0.8563178
# mtry 4  AUC = 0.9030616
# mtry 5  AUC = 0.9078533
# mtry 6  AUC = 0.9103650
# mtry 8  AUC = 0.9137093
# mtry 10 AUC = 0.9158553
# mtry 15 AUC = 0.9179252

############################################################
# Fit final Random Forest using best mtry
############################################################

final_forest <- randomForest(
  playsuccess ~ .,
  data       = train.df,
  ntree      = 500,
  mtry       = best_params %>% pull(mtry),
  importance = TRUE
)

############################################################
# ROC curve on test set
############################################################

# Predicted probabilities for "Success"
pi_hat <- predict(final_forest, test.df, type = "prob")[, "Success"]

# ROC curve
rocCurve <- roc(
  response  = test.df$playsuccess,
  predictor = pi_hat,
  levels    = c("Fail", "Success")  # negative, positive
)

plot(rocCurve, print.thres = TRUE, print.auc = TRUE)

# Optimal threshold
pi_star <- coords(rocCurve, "best", ret = "threshold")$threshold[1]

# Class predictions based on pi_star
test.df$forest_pred <- ifelse(pi_hat > pi_star, "Success", "Fail") %>%
  as.factor()

############################################################
# Variable importance plot
############################################################

vi <- as.data.frame(varImpPlot(final_forest, type = 1))
vi$Variable <- rownames(vi)

ggplot(data = vi) +
  geom_bar(
    aes(
      x      = reorder(Variable, MeanDecreaseAccuracy),
      weight = MeanDecreaseAccuracy
    ),
    position = "identity"
  ) +
  coord_flip() +
  labs(x = "Variable Name", y = "Importance")

############################################################
# Histogram of yards_after_catch variable
############################################################

ggplot(data = nfl) +
  geom_histogram(
    binwidth = 2,
    aes(x = yards_after_catch, fill = playsuccess),
    position = "fill"
  ) +
  scale_fill_brewer("Play/nSuccess", palette = "Dark2") +
  theme_bw()

# Combined air_yards + yards_after_catch
yacay <- nfl$yards_after_catch + nfl$air_yards

ggplot(data = nfl) +
  geom_histogram(
    binwidth = 2,
    aes(x = yacay, fill = playsuccess),
    position = "fill"
  ) +
  scale_fill_brewer("Play/nSuccess", palette = "Dark2") +
  theme_bw()

############################################################
# Logistic regression models (AIC comparison)
############################################################

nfl$playsuccessfactor <- ifelse(nfl$playsuccess == "Success", 1, 0)

m1 <- glm(
  playsuccessfactor ~ yards_after_catch,
  data   = nfl,
  family = binomial("logit")
)
AIC(m1)  # AIC m1 = 40311.99

m2 <- glm(
  playsuccessfactor ~ yards_after_catch + air_yards,
  data   = nfl,
  family = binomial("logit")
)
AIC(m2)  # AIC m2 = 40123.55

m3 <- glm(
  playsuccessfactor ~ yards_after_catch + air_yards + series_result,
  data   = nfl,
  family = binomial("logit")
)
AIC(m3)  # AIC m3 = 35515.53

m4 <- glm(
  playsuccessfactor ~ yards_after_catch + air_yards + series_result + ydstogo,
  data   = nfl,
  family = binomial("logit")
)
AIC(m4)  # AIC m4 = 34811.31

m5 <- glm(
  playsuccessfactor ~ yards_after_catch + air_yards + series_result +
    ydstogo + yardline_100,
  data   = nfl,
  family = binomial("logit")
)
AIC(m5)  # AIC m5 = 34753.16

m6 <- glm(
  playsuccessfactor ~ yards_after_catch + air_yards + series_result +
    ydstogo + yardline_100 + down,
  data   = nfl,
  family = binomial("logit")
)
AIC(m6)  # AIC m6 = 34337.91

m7 <- glm(
  playsuccessfactor ~ yards_after_catch + air_yards + series_result +
    ydstogo + yardline_100 + down + ydsnet,
  data   = nfl,
  family = binomial("logit")
)
AIC(m7)  # AIC m7 = 34319.07

m8 <- glm(
  playsuccessfactor ~ yards_after_catch + air_yards + series_result +
    ydstogo + yardline_100 + down + ydsnet + half_seconds_remaining,
  data   = nfl,
  family = binomial("logit")
)
AIC(m8)  # AIC m8 = 34319.5

# Model 7 is best by AIC in your notes



