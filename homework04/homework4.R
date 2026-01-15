### 1. Newton-Raphson algorithm and iterative reweighted least squares
generate_independent_variable <- function(N){
  intercept <- rep(1, N)
  random_features <- matrix(rnorm(N * 2), nrow = N, ncol = 2)
  X <- cbind(intercept, random_features)
  return(X)
}

calculate_prob <- function(X, beta){
  linear_predictor <- X %*% beta
  prob <- 1 / (1 + exp(-linear_predictor))
  return(prob)
}

simulate_dependent_variable <- function(X, true_beta){
  # simulate y=0/1 using true beta
  true_prob <- calculate_prob(X, true_beta)
  y <- rbinom(n = nrow(X), size = 1, prob = true_prob)
  return(y)
}

newton_raphson_iter <- function(X, y, 
                                initial_beta = rep(0, ncol(X)), 
                                epsilon = 1e-5,
                                max_iter = 25){
  beta_old <- initial_beta
  while(TRUE){
    p <- calculate_prob(X, beta_old)
    W <- diag(as.vector(p * (1 - p)))
    # y is the true dependent variable, 0/1
    gradient <- t(X) %*% (y - p)
    hessian <- t(X) %*% W %*% X
    beta_new <- beta_old + solve(hessian) %*% gradient
    if(max(abs(beta_new - beta_old)) < epsilon){break}
    beta_old <- beta_new
  }
  return(beta_new)
}

rounds_simulation <- function(N, R=200, true_beta){
  # a RxN matrix, each column results from one round, all R rounds
  beta_estimates <- matrix(nrow = length(true_beta), ncol = R)
  for(r in 1:R){
    X <- generate_independent_variable(N)
    y <- simulate_dependent_variable(X, true_beta)
    beta_hat <- newton_raphson_iter(X, y)
    beta_estimates[, r] <- beta_hat
  }
  # return a RxN matrix, each row denotes certain errors of beta_j for R rounds simulation
  errors <- beta_estimates - true_beta
  return(errors)
}

# main simulation and plot
true_beta <- c(0.5, 1.2, -1)
R <- 200
N_values <- c(200, 500, 800, 1000)
N_names <- paste("N =", N_values)

errors_beta0 <- data.frame(matrix(nrow = R, ncol = length(N_values)))
errors_beta1 <- data.frame(matrix(nrow = R, ncol = length(N_values)))
errors_beta2 <- data.frame(matrix(nrow = R, ncol = length(N_values)))

colnames(errors_beta0) <- N_names
colnames(errors_beta1) <- N_names
colnames(errors_beta2) <- N_names

for (i in 1:length(N_values)) {
  N <- N_values[i]
  current_errors <- rounds_simulation(N, R, true_beta)
  errors_beta0[, i] <- current_errors[1, ]
  errors_beta1[, i] <- current_errors[2, ]
  errors_beta2[, i] <- current_errors[3, ]
}

par(mfrow = c(1, 3))
# plot for beta_0
boxplot(errors_beta0,
        main = expression(paste("estimation errors for ", beta[0] == 0.5)),
        xlab = "sample size (N)",
        ylab = expression(paste("estimation errors of ", beta[0])),
        outline = FALSE
)
abline(h = 0, col = "red", lty = 2)
# plot for beta_1
boxplot(errors_beta1,
        main = expression(paste("estimation errors for ", beta[1] == 1.2)),
        xlab = "sample size (N)",
        ylab = expression(paste("estimation errors of ", beta[1])),
        outline = FALSE
)
abline(h = 0, col = "red", lty = 2)
# plot for beta_2
boxplot(errors_beta2,
        main = expression(paste("estimation errors for ", beta[2] == -1)),
        xlab = "sample size (N)",
        ylab = expression(paste("estimation errors of ", beta[2])),
        outline = FALSE
)
abline(h = 0, col = "red", lty = 2)


### 2. renting in Beijing
## (2.1) load data and preliminary statistics
train = read.csv("train_data.csv")
summary(train)
str(train)

# rent histogram
hist(train$rent,
     main = "北京月租金直方图", 
     xlab = "月租金（元）",         
     ylab = "频数",    
     breaks = 40,
)
# rent box-plot grouping on region
boxplot(rent ~ region,
        data = train,
        main = "月租金-城区分组箱线图",
        xlab = "城区",
        ylab = "月租金（元）"
)        

## (2.2) build linear regression model using MSE
library(dplyr)

# get train's processed independent 
processed_train <- train %>%
  mutate(
    room = ifelse(room == "主卧", 1, 0),
    subway = ifelse(subway == "是", 1, 0),
    heating = ifelse(heating == "自采暖", 1, 0)
  ) %>%
  mutate(
    # replace floor_grp
    floor_high = ifelse(floor_grp == "高楼层", 1, 0),
    floor_medium = ifelse(floor_grp == "中楼层", 1, 0),
    # replace region
    region_chaoyang = ifelse(region == "朝阳", 1, 0),
    region_haidian = ifelse(region == "海淀", 1, 0),
    region_dongcheng = ifelse(region == "东城", 1, 0),
    region_xicheng = ifelse(region == "西城", 1, 0),
    region_changping = ifelse(region == "昌平", 1, 0),
    region_daxing = ifelse(region == "大兴", 1, 0),
    region_tongzhou = ifelse(region == "通州", 1, 0),
    region_shijingshan = ifelse(region == "石景山", 1, 0),
    region_fengtai = ifelse(region == "丰台", 1, 0),
    region_shunyi = ifelse(region == "顺义", 1, 0)
  ) %>%
  select(
    # dependent variable
    rent,
    # independent variable: internal structure
    area, room, bedroom, livingroom, bathroom, heating,
    # independent variable: external conditions
    floor_high, floor_medium,
    subway, 
    region_chaoyang, region_haidian, region_dongcheng, region_xicheng,
    region_changping, region_daxing, region_tongzhou, region_shijingshan,
    region_fengtai, region_shunyi
  )
summary(processed_train)
str(processed_train)

# linear regression estimator
y_train <- processed_train$rent
X_train <- processed_train[, colnames(processed_train) != "rent"]
X_train_matrix <- as.matrix(cbind(Intercept = 1, X_train))
y_train_matrix <- as.matrix(y_train)

# beta_{MSE} = (X^{T} X)^{-1} X^{T} y
Xt = t(X_train_matrix)
XtX_inv <- solve(Xt%*% X_train_matrix)
Xty <- Xt %*% y_train_matrix
beta_mse <- XtX_inv %*% Xty
print(beta_mse)
y_pred <- X_train_matrix %*% beta_mse

# compute MSE on test set
test = read.csv("test_data.csv")
processed_test <- test %>%
  mutate(
    room = ifelse(room == "主卧", 1, 0),
    subway = ifelse(subway == "是", 1, 0),
    heating = ifelse(heating == "自采暖", 1, 0)
  ) %>%
  mutate(
    # replace floor_grp
    floor_high = ifelse(floor_grp == "高楼层", 1, 0),
    floor_medium = ifelse(floor_grp == "中楼层", 1, 0),
    # replace region
    region_chaoyang = ifelse(region == "朝阳", 1, 0),
    region_haidian = ifelse(region == "海淀", 1, 0),
    region_dongcheng = ifelse(region == "东城", 1, 0),
    region_xicheng = ifelse(region == "西城", 1, 0),
    region_changping = ifelse(region == "昌平", 1, 0),
    region_daxing = ifelse(region == "大兴", 1, 0),
    region_tongzhou = ifelse(region == "通州", 1, 0),
    region_shijingshan = ifelse(region == "石景山", 1, 0),
    region_fengtai = ifelse(region == "丰台", 1, 0),
    region_shunyi = ifelse(region == "顺义", 1, 0)
  ) %>%
  select(
    # dependent variable
    rent,
    # independent variable: internal structure
    area, room, bedroom, livingroom, bathroom, heating,
    # independent variable: external conditions
    floor_high, floor_medium,
    subway, 
    region_chaoyang, region_haidian, region_dongcheng, region_xicheng,
    region_changping, region_daxing, region_tongzhou, region_shijingshan,
    region_fengtai, region_shunyi
  )
X_test <- processed_test[, colnames(processed_test) != "rent"]
X_test_matrix <- as.matrix(cbind(Intercept = 1, X_test))
y_test <- processed_test$rent
y_test_predict <- X_test_matrix %*% beta_mse
mse_test <- mean((y_test - y_test_predict)^2)
cat("linear regression's MSE on test set: ", round(mse_test, 2), "\n")

## (2.3) ridge regression and 10-fold cross-validation to pick lambda
ridge_regression_beta <- function(X_train_matrix, y_train_matrix, lambda){
  # beta_{ridge} = (X^{T} X + lambda I_{p})^{-1} X^{T} y, X is a pxp matrix
  Xt = t(X_train_matrix)
  inverse <- solve(Xt %*% X_train_matrix + lambda * diag(nrow(Xt)))
  Xty <- Xt %*% y_train_matrix
  beta_ridge <- inverse %*% Xty
  return(beta_ridge)
}

# get best lambda
K <- 10
lambdas <- 10^seq(from = -2, to = 2, by = 0.01)
shuffle_index <- sample(1: nrow(X_train_matrix))
fold_index <- (shuffle_index - 1) %% K + 1
avg_mses <- vector("numeric", length(lambdas))

for(i in 1:length(lambdas)){
  lambda <- lambdas[i]
  fold_mses <- vector("numeric", K)
  for(k in 1:K){
    train_index <- shuffle_index[fold_index != k]
    valid_index <- shuffle_index[fold_index == k]
    X_fold_train = X_train_matrix[train_index, ]
    y_fold_train = y_train_matrix[train_index, ]
    X_fold_valid = X_train_matrix[valid_index, ]
    y_fold_valid = y_train_matrix[valid_index, ]
    
    beta_ridge <- ridge_regression_beta(X_fold_train, y_fold_train, lambda)
    y_fold_pred <- X_fold_valid %*% beta_ridge
    fold_mse <- mean((y_fold_pred - y_fold_valid)^2)
    fold_mses[k] <- fold_mse
  }
  avg_mses[i] <- mean(fold_mses)
}

# plot and find the lambda minimizing MSE
best_lambda_index <- which.min(avg_mses)
best_lambda <- lambdas[best_lambda_index]
min_mse <- avg_mses[best_lambda_index]
cat("the best lambda of ridge regression: ", round(best_lambda, 4), "\n")
cat("the responding minimum MSE: ", round(min_mse, 2), "\n")

plot(lambdas, avg_mses, 
     type = "l",
     log = "x", 
     main = "10折交叉验证",
     xlab = "log(lambda)",
     ylab = "mean squrare error",
     lwd = 2)
points(best_lambda, min_mse, col = "red", pch = 19, cex = 1)

## (2.4) the final model with picked lambda
best_lambda <- 9.7384
best_beta_ridge <- ridge_regression_beta(X_train_matrix, y_train_matrix, best_lambda)
print(best_beta_ridge)
y_pred_ridge <- X_test_matrix %*% best_beta_ridge
mse_ridge <- mean((y_pred_ridge - y_test)^2)
cat("ridge regression's MSE on test set: ", round(mse_ridge, 2), "\n")
