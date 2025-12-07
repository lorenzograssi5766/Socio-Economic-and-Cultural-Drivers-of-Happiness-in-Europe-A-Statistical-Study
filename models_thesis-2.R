# =========================================
# LIBRARIES
# =========================================
library(readr)
library(dplyr)       
library(car)         
library(lmtest)      
library(sandwich)    
library(MASS)        
library(glmnet)      
library(caret)       
library(rpart)      
library(rpart.plot)  
library(randomForest) 
library(ggplot2) 
library(gbm)
library(tidyr)
library(stargazer)
library(pdp)
library(ggplot2)
library(gridExtra)
library(patchwork)

# =========================================
# Load data
# =========================================
df_clean <- read_csv("~/Desktop/df_clean.csv")


# =========================================
# Create useful functions
# =========================================

# Residuals diagnostic
diagnostics_lm <- function(linear_model) {
  cat("\n===== Diagnostic: ", deparse(substitute(linear_model)), " =====\n")
  plot(linear_model, which = 2)      # Q-Q plot
  print(shapiro.test(resid(linear_model)))  # test Shapiro-Wilk
  plot(linear_model, which = 1)      # Residuals vs Fitted
  print(bptest(linear_model))               # Breusch-Pagan test
}

# Check and plot vifs
plot_vif <- function(linear_model, threshold = 10, bar_color = "steelblue", text_size = 6) {
  # Calcola i VIF
  vif_values <- vif(linear_model)
  
  # Trasforma in data frame
  vif_df <- data.frame(
    Variable = names(vif_values),
    VIF = as.numeric(vif_values)
  )
  
  # Ordina decrescente
  vif_df <- vif_df[order(-vif_df$VIF), ]
  
  # Crea il grafico
  p <- ggplot(vif_df, aes(x = reorder(Variable, VIF), y = VIF)) +
    geom_bar(stat = "identity", fill = bar_color) +
    coord_flip() +
    geom_hline(yintercept = threshold, linetype = "dashed", color = "red") +
    labs(x = "Variables", y = "VIF") +
    theme_minimal(base_size = 12) +
    theme(axis.text.y = element_text(size = text_size))
  
  print(vif_df)
  return(p)
}

# Extract significant coefficients
get_significant_coefs <- function(linear_model, alpha = 0.05, sort_abs = TRUE) {
  coefs_df <- as.data.frame(summary(linear_model)$coefficients) %>%
    mutate(variable = rownames(.)) %>%
    dplyr::rename(pValue = `Pr(>|t|)`) %>%   # qui uso backtick
    filter(variable != "(Intercept)")
  
  sig_coefs <- coefs_df[coefs_df$pValue < alpha, , drop = FALSE]
  
  if (sort_abs) {
    sig_coefs <- sig_coefs %>% arrange(desc(abs(Estimate)))
  }
  
  return(sig_coefs)
}


# =========================================
# Define dependent variable, predictors and full formula
# =========================================
dependent_var <- "happy"
exclude_vars <- c(dependent_var, "country", "year", "essround", "cntry", 
                  "stflife", "population", "EUregion", "uemplap", "edctnp", "edctn", "pdwrkp")
predictors <- df_clean[, !(names(df_clean) %in% exclude_vars)]

# Full formula
formula_lm <- as.formula(
  paste(dependent_var, "~", paste(names(predictors), collapse = " + "))
)

# =========================================
# Train/Test split
# =========================================
set.seed(123)
train_index <- createDataPartition(df_clean$happy, p = 0.8, list = FALSE)
train <- df_clean[train_index, ]
test  <- df_clean[-train_index, ]


# =========================================
# Linear Model (full)
# =========================================
model_lm <- lm(formula_lm, data = train)
summary(model_lm)

# Out-of-sample performance
y_pred_lm <- predict(model_lm, newdata = test)
rmse_lm <- sqrt(mean((test$happy - y_pred_lm)^2))
r2_lm <- cor(test$happy, y_pred_lm)^2
rmse_lm
r2_lm

# Residuals' diagnostic
diagnostics_lm(model_lm)

# compute VIF
plot_vif(model_lm)

# Extract Coefficients from the model
sig_coefs=get_significant_coefs(model_lm)

# Extract the names of significant regressors
vars_sig <- sig_coefs$variable
vars_sig


# =========================================
# Parsimonious Model bases on significant variables found previously
# =========================================
# Create a formula to include just these regressor in a new model
formula_sig <- as.formula(
  paste("happy ~", paste(vars_sig[vars_sig != "(Intercept)"], collapse = " + "))
)

model_lm_sig <- lm(formula_sig, data = train)
summary(model_lm_sig)

# Residuals' diagnostic and vif computation
diagnostics_lm(model_lm_sig)
plot_vif(model_lm_sig)

# extract significant coefficients
vars_sig_pars=get_significant_coefs(model_lm_sig)
vars_sig_pars$variable

# Out-of-sample performance
y_pred_lm_sig <- predict(model_lm_sig, newdata = test)
rmse_lm_sig <- sqrt(mean((test$happy - y_pred_lm_sig)^2))
r2_lm_sig <- cor(test$happy, y_pred_lm_sig)^2
rmse_lm_sig
r2_lm_sig


# =========================================
# Ridge Regression
# =========================================
X_train <- model.matrix(formula_lm, data = train)[,-1]
y_train <- train$happy
X_test  <- model.matrix(formula_lm, data = test)[,-1]
y_test  <- test$happy

lambda_grid <- 10^seq(4, -2, length = 100)

cv_ridge <- cv.glmnet(X_train, y_train, alpha = 0, lambda = lambda_grid, standardize = TRUE) #+ standardizzazione
lambda_opt_ridge <- cv_ridge$lambda.min
lambda_opt_ridge

# out of sample performance
y_pred_ridge <- predict(cv_ridge, newx = X_test, s = lambda_opt_ridge)
rmse_ridge <- sqrt(mean((y_test - y_pred_ridge)^2))
r2_ridge <- cor(y_test, y_pred_ridge)^2
rmse_ridge
r2_ridge

# Extract the coefficients
coef_ridge <- coef(cv_ridge, s = "lambda.min")

# make it a dataframe
coef_ridge_df <- as.data.frame(as.matrix(coef_ridge))
coef_ridge_df$Variable <- rownames(coef_ridge_df)
colnames(coef_ridge_df)[1] <- "Coefficient"

# view the coefs
coef_ridge_df <- coef_ridge_df %>%
  arrange(desc(abs(Coefficient)))
coef_ridge_df


# =========================================
# Lasso Regression
# =========================================
cv_lasso <- cv.glmnet(X_train, y_train, alpha = 1, lambda = lambda_grid, standardize = TRUE)
lambda_opt_lasso <- cv_lasso$lambda.min
lambda_opt_lasso #optiimal lambda 

# out of sample performance
y_pred_lasso <- predict(cv_lasso, newx = X_test, s = lambda_opt_lasso)
rmse_lasso <- sqrt(mean((y_test - y_pred_lasso)^2))
r2_lasso <- cor(y_test, y_pred_lasso)^2
rmse_lasso
r2_lasso

# check the coefficients
coef_lasso <- coef(cv_lasso, s = "lambda.min")
coef_lasso_df <- as.data.frame(as.matrix(coef_lasso))
coef_lasso_df$Variable <- rownames(coef_lasso_df)
colnames(coef_lasso_df)[1] <- "Coefficient"

# Visualizza i coefficienti
coef_lasso_df <- coef_lasso_df %>%
  arrange(desc(abs(Coefficient)))
coef_lasso_df


# =========================================
# Elastic Net Regression
# =========================================
alpha_en <- 0.5
cv_en <- cv.glmnet(X_train, y_train, alpha = alpha_en, lambda = lambda_grid, standardize = TRUE)
lambda_opt_en <- cv_en$lambda.min
lambda_opt_en

# out of sample performance
y_pred_en <- predict(cv_en, newx = X_test, s = lambda_opt_en)
rmse_en <- sqrt(mean((y_test - y_pred_en)^2))
r2_en <- cor(y_test, y_pred_en)^2
rmse_en
r2_en

# extract the coefficients
coef_en <- coef(cv_en, s = "lambda.min")

# make it a dataframe
coef_en_df <- as.data.frame(as.matrix(coef_en))
coef_en_df$Variable <- rownames(coef_en_df)
colnames(coef_en_df)[1] <- "Coefficient"

# sort for absolute coeff
coef_en_df <- coef_en_df %>%
  arrange(desc(abs(Coefficient)))
coef_en_df


# =========================================
# Decision Tree
# =========================================
formula_tree <- formula_lm
tree_model <- rpart(formula_tree, data = train, method = "anova")
rpart.plot(tree_model)
tree_model

# out of sample performance
y_pred_tree <- predict(tree_model, newdata = test)
rmse_tree <- sqrt(mean((test$happy - y_pred_tree)^2))
r2_tree <- cor(test$happy, y_pred_tree)^2
rmse_tree
r2_tree

# check variable importance
tree_varimp <- data.frame(Variable = names(tree_model$variable.importance),
                          Importance = tree_model$variable.importance) %>%
  arrange(desc(Importance))

tree_varimp


# =========================================
# Random Forest
# =========================================
set.seed(123)
rf_model <- randomForest(formula_tree, data = train, ntree = 500, importance = TRUE)

# out of sample performance
y_pred_rf <- predict(rf_model, newdata = test)
rmse_rf <- sqrt(mean((test$happy - y_pred_rf)^2))
r2_rf <- cor(test$happy, y_pred_rf)^2
rmse_rf
r2_rf

# check variables importance
rf_varimp <- as.data.frame(importance(rf_model, type = 1))
rf_varimp$Variable <- rownames(rf_varimp)
rf_varimp <- rf_varimp %>% arrange(-`%IncMSE`)
rf_varimp

top12_rf <- head(rf_varimp$Variable, 12)

# create predictor
predictor_rf <- Predictor$new(
  model = rf_model,
  data = train[, setdiff(names(train), "happy")],  
  y = train$happy
)

# pdp plot
pdp_list <- lapply(top12_rf, function(v) {
  FeatureEffect$new(predictor_rf, feature = v, method = "pdp")
})

plots <- lapply(pdp_list, function(p) p$plot() + theme_minimal())

wrap_plots(plots, ncol = 3)

pdp_numeric_list <- lapply(pdp_list, function(p) p$results)
names(pdp_numeric_list) <- top12_rf  


# =========================================
# Gradient Boosting (GBM)
# =========================================
set.seed(123)

formula_gbm <- formula_lm

train_control <- trainControl(method = "cv", number = 5)  # 5-fold CV

gbm_grid <- expand.grid(
  n.trees = seq(100, 1000, by = 100),
  interaction.depth = c(1, 3, 5),
  shrinkage = c(0.01, 0.05, 0.1),
  n.minobsinnode = c(5, 10)
)

gbm_model <- caret::train(
  formula_gbm,
  data = train,
  method = "gbm",
  trControl = train_control,
  tuneGrid = gbm_grid,
  verbose = FALSE,
  metric = "RMSE"
)

best_params_gbm <- gbm_model$bestTune
print(best_params_gbm)

y_pred_gbm <- predict(gbm_model, newdata = test)
rmse_gbm <- sqrt(mean((test$happy - y_pred_gbm)^2))
r2_gbm <- cor(test$happy, y_pred_gbm)^2
rmse_gbm
r2_gbm

gbm_varimp <- varImp(gbm_model)$importance
gbm_varimp$variable <- rownames(gbm_varimp)
top_gbm <- gbm_varimp %>%
  arrange(desc(Overall)) 
top_gbm

top12_gbm <- as.character(head(top_gbm$variable, 12))


# create predictor for gbm
predictor_gbm <- Predictor$new(
  model = gbm_model,
  data = train[, setdiff(names(train), "happy")],  # tutte le indipendenti
  y = train$happy
)

# pdp plot
pdp_list <- lapply(top12_gbm, function(v) {
  FeatureEffect$new(predictor_gbm, feature = v, method = "pdp")
})

plots <- lapply(pdp_list, function(p) p$plot() + theme_minimal())

wrap_plots(plots, ncol = 3) 


# =========================================
# Compare Results
# =========================================
r2_pars=r2_lm_sig
rmse_pars=rmse_lm_sig

results <- data.frame(
  Model = c("Linear (pars.)",
            "Ridge", "Lasso", "Elastic Net", "Decision Tree", "Random Forest", "Boosting"),
  RMSE  = c(rmse_pars, rmse_ridge, rmse_lasso, rmse_en, rmse_tree, rmse_rf, rmse_gbm),
  R2    = c(r2_pars, r2_ridge, r2_lasso, r2_en, r2_tree, r2_rf, r2_gbm)
)

print(results)

results_long <- results %>%
  pivot_longer(cols = c(RMSE, R2), names_to = "Metric", values_to = "Value")

ggplot(results_long, aes(x = reorder(Model, Value), y = Value, fill = Metric)) +
  geom_col(position = position_dodge(width = 0.8)) +
  geom_text(aes(label = round(Value, 3)), 
            position = position_dodge(width = 0.8), 
            vjust = 0, size = 3.5) +
  coord_flip() +
  labs(title = "Model Performance Comparison",
       x = "Model", y = "Value", fill = "Metric") +
  theme_minimal(base_size = 14)


# =========================================
# Deeper focus on partial dependence plots
# =========================================

# Funzione che restituisce sia il grafico sia i dati
make_pdp_plot <- function(predictor, var) {
  pdp_obj <- FeatureEffect$new(predictor, feature = var, method = "pdp")
  df <- pdp_obj$results
  
  p <- ggplot(df, aes_string(x = var, y = ".value")) +
    geom_line(color = "steelblue", size = 1) +
    labs(title = paste("PDP -", var),
         x = var,
         y = "Predicted Happiness") +
    theme_minimal() +
    theme(plot.title = element_text(size = 10))
  
  return(list(data = df, plot = p))  # restituisce entrambi
}

# variables list (this is an example)
vars=c("sgnptit", "aesfdrk", "wpe_index")

# apply function on all the variables
results <- lapply(vars, function(v) make_pdp_plot(predictor_gbm, v))

# extract only graphs
plots <- lapply(results, function(x) x$plot)

# extract only data
data_list <- lapply(results, function(x) x$data)
names(data_list) <- vars  

# show grid plot
grid_plot <- wrap_plots(plots, ncol = 1)
grid_plot

# showing numerical results for a specified variables (e.g. aesfdrk)
data_list$aesfdrk


# compute variation range
delta_table <- lapply(names(data_list), function(var) {
  df <- data_list[[var]]
  
  delta <- df$.value[nrow(df)] - df$.value[1] 
  
  data.frame(variable = var, delta = delta)
}) %>% 
  bind_rows() %>% 
  arrange(desc(delta))  

print(delta_table)
4


