##### Ridge Regression Using Boston Data #####
## Data Link: https://ocw.mit.edu/courses/15-071-the-analytics-edge-spring-2017/resources/boston/?utm_source=chatgpt.com  ##

# Formula (Ridge Estimator):
#   β̂_ridge = (XᵀX + λI)⁻¹ Xᵀy
# where λ ≥ 0 is the penalty parameter

# Step 1: Read dataset 
data <- read.csv("C:/Users/USER/Downloads/Econometrics Lab/Boston_data.csv")
data

# Step 2: Define response (y) and predictors (X)
y <- data$MEDV   # Response variable: Median house value
X <- as.matrix(data[, c("CRIM","ZN","INDUS","CHAS","NOX","RM","AGE","DIS","RAD","TAX","PTRATIO")])

# Step 3: Add intercept column to X
X <- cbind(1, X)   # first column = 1 (intercept)

# Step 4: Set ridge penalty parameter (lambda)
lambda <- 10   # You can change this value

# Step 5: Compute Ridge Coefficients
# β̂_ridge = (XᵀX + λI)⁻¹ Xᵀy
n <- ncol(X)
I <- diag(n)
I[1,1] <- 0   # Do not penalize intercept
XtX <- t(X) %*% X
Xty <- t(X) %*% y
beta_ridge <- solve(XtX + lambda * I) %*% Xty

# Step 6: Predictions and Residuals
y_hat <- X %*% beta_ridge
residuals <- y - y_hat

# Step 7: Compute R² and Adjusted R²
# R² = 1 - (SSR/SST)
SST <- sum((y - mean(y))^2)
SSR <- sum(residuals^2)
R2 <- 1 - (SSR / SST)

# Adjusted R² = 1 - [(1-R²)*(n-1)/(n-p-1)]
n_obs <- nrow(X)
p <- ncol(X) - 1  # exclude intercept
Adj_R2 <- 1 - ((1 - R2) * (n_obs - 1) / (n_obs - p - 1))

# Step 8: Print results
cat("Ridge Regression Coefficients (lambda =", lambda, "):\n")
print(beta_ridge)
cat("\nR-squared:", R2, "\n")
cat("Adjusted R-squared:", Adj_R2, "\n")


# Step 9: Visualization

# (A) Actual vs Predicted plot
plot(y, y_hat, 
     main="Actual vs Predicted (Ridge Regression)", 
     xlab="Actual MEDV", ylab="Predicted MEDV",
     pch=16, col="blue")
abline(0, 1, col="red", lwd=2)  # 45-degree line

# (B) Residuals vs Fitted plot
plot(y_hat, residuals,
     main="Residuals vs Fitted (Ridge Regression)",
     xlab="Predicted MEDV", ylab="Residuals",
     pch=16, col="darkgreen")
abline(h=0, col="red", lwd=2)

# (C) (Optional) Ridge Coefficient Path
# Try multiple lambdas to see how coefficients shrink
lambdas <- seq(0, 100, length.out=50)
coef_matrix <- matrix(0, nrow=length(lambdas), ncol=ncol(X))
for (i in 1:length(lambdas)) {
  beta_temp <- solve(XtX + lambdas[i]*I) %*% Xty
  coef_matrix[i,] <- beta_temp
}
matplot(lambdas, coef_matrix[,-1], type="l", lty=1, lwd=2,
        main="Ridge Coefficient Paths",
        xlab="Lambda", ylab="Coefficient Values",
        col=rainbow(ncol(X)-1))
legend("topright", legend=colnames(X)[-1], col=rainbow(ncol(X)-1), lty=1, cex=0.6)