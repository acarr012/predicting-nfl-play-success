rm(list = ls())

library(tidyverse)
library(pROC)
library(glmnet) # for fitting lasso, ridge regressions (GLMs)
library(forcats)

nfl <- readRDS("Final Proj/nfl_clean.rds")

#### Creating GLM

RNGkind(sample.kind = "default")
set.seed(23591)
train.idx <- sample(x = 1:nrow(nfl), size = .7*nrow(nfl))
train.df <- nfl[train.idx,]
test.df <- nfl[-train.idx,]

# Remove all NA values
train.df <- train.df %>% drop_na()
test.df  <- test.df %>% drop_na()

# Start off with a traditional logistic regression fit with MLE
lr_mle <- glm(playsuccess ~ . ,
              data = train.df,
              family = binomial(link = "logit"))

lr_ml_coefs <- coef(lr_mle)

# create matrix which one-hot codes all factor variables
x.train <- model.matrix(playsuccess ~ ., data = train.df)[,-1]
x.test <- model.matrix(playsuccess ~ ., data = test.df)[,-1]

#create vectors of 0/1 y variable
y.train <- train.df$playsuccess
y.test  <- test.df$playsuccess

# Use cross validation and fit a series of lasso and ridge models
# and calculate how well they do out of sample for each lambda value
lr_lasso_cv <- cv.glmnet(x.train, y.train, family = binomial(link = "logit"),
                         alpha = 1)#sets us in lasso mode (not ridge)

lr_ridge_cv <- cv.glmnet(x.train, y.train, family = binomial(link = "logit"),
                         alpha = 0)#sets us in ridge model

# save the best lambdas
best_lasso_lambda <- lr_lasso_cv$lambda.min
best_ridge_lambda <- lr_ridge_cv$lambda.min

#Fit the final ridge and lasso models
final_lasso <- glmnet(x.train, y.train,
                      family = binomial(link = "logit"),
                      alpha = 1,
                      lambda = best_lasso_lambda)
final_ridge <- glmnet(x.train, y.train,
                      family = binomial(link = "logit"),
                      alpha = 0,
                      lambda = best_ridge_lambda)

# Now we have our final models - it's time to quantify prediction
# performance, i.e. time to make an ROC curve
test.df.preds <- test.df %>%
  mutate(mle_pred = predict(lr_mle, test.df, type = "response"),
         lasso_pred = predict(final_lasso, x.test, type = "response")[,1],
         ridge_pred = predict(final_ridge, x.test, type = "response")[,1])
# how different are these predictions?
# again, these are the SAME model - just different estimation methods

cor(test.df.preds$mle_pred, test.df.preds$lasso_pred)
plot(test.df.preds$mle_pred, test.df.preds$lasso_pred)

# finally, make ROC

mle_rocCurve <- roc(response = as.factor(test.df.preds$playsuccess),
                    predictor = test.df.preds$mle_pred,
                    levels = c("Fail", "Success"))
lasso_rocCurve <- roc(response = as.factor(test.df.preds$playsuccess),
                      predictor = test.df.preds$lasso_pred,
                      levels = c("Fail", "Success"))
ridge_rocCurve <- roc(response = as.factor(test.df.preds$playsuccess),
                      predictor = test.df.preds$ridge_pred,
                      levels = c("Fail", "Success"))
plot(mle_rocCurve, print.thres = TRUE, print.auc = TRUE)
plot(lasso_rocCurve, print.thres = TRUE, print.auc = TRUE)
plot(ridge_rocCurve, print.thres = TRUE, print.auc = TRUE)

#make data frame of MLE ROC info
mle_data <- data.frame(
  Model = "MLE",
  Specificity = mle_rocCurve$specificities,
  Sensitivity = mle_rocCurve$sensitivities,
  AUC = as.numeric(mle_rocCurve$auc)
)
#make data frame of lasso ROC info
lasso_data <- data.frame(
  Model = "Lasso",
  Specificity = lasso_rocCurve$specificities,
  Sensitivity = lasso_rocCurve$sensitivities,
  AUC = lasso_rocCurve$auc %>% as.numeric
)
#make data frame of ridge ROC info
ridge_data <- data.frame(
  Model = "Ridge",
  Specificity = ridge_rocCurve$specificities,
  Sensitivity = ridge_rocCurve$sensitivities,
  AUC = ridge_rocCurve$auc%>% as.numeric
)

# Combine all the data frames
roc_data <- rbind(mle_data, lasso_data, ridge_data)


# Plot the data
ggplot() +
  geom_line(aes(x = 1 - Specificity, y = Sensitivity, color = Model),data = roc_data) +
  geom_text(data = roc_data %>% group_by(Model) %>% slice(1), 
            aes(x = 0.75, y = c(0.75, 0.65, 0.55), colour = Model,
                label = paste0(Model, " AUC = ", round(AUC, 3)))) +
  scale_colour_brewer(palette = "Set2") +
  labs(x = "1 - Specificity", y = "Sensitivity", color = "Model") +
  theme_minimal()

# Doesn't matter which one we choose really but we'll do our odds ratio computations with Lasso as it's the highest
