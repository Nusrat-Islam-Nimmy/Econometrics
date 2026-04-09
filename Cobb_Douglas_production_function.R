## EXAMPLE 7.3: Cobb-Douglas Production Function

# Step 1: Load Data
# CSV has: Area, Value_Added, Labor_Hours, Capital_Input
data <- read.csv("C:/Users/USER/Downloads/Econometrics Lab/Cobb_Douglas_production_function.csv")
head(data)                 
# Step 2: Take natural logs
lnY  <- log(data$Value.Added)
lnX2 <- log(data$Labor.Hours)
lnX3 <- log(data$Capital.Input)

# Step 3: Build matrices
Y <- as.matrix(lnY)
X <- cbind(1, lnX2, lnX3)   # Intercept + regressors
n <- nrow(X)
n
k <- ncol(X)   # number of parameters (3)
k

# Step 4: Estimate Beta (OLS: (X'X)^-1 X'Y)
XtX <- t(X) %*% X
XtY <- t(X) %*% Y
Beta_hat <- solve(XtX) %*% XtY
cat("Beta Estimates (Intercept, lnX2, lnX3):\n")
print(Beta_hat)

# Step 5: Predicted Y and Residuals
Y_hat <- X %*% Beta_hat
residuals <- Y - Y_hat

# Step 6: Error variance estimate (sigma^2)
sigma2 <- sum(residuals^2) / (n - k)

# Step 7: Variance-Covariance Matrix of Betas
Var_Beta <- sigma2 * solve(XtX)
Std_Error <- sqrt(diag(Var_Beta))

cat("\nStandard Errors:\n")
print(Std_Error)

# Step 8: t-statistics
t_values <- Beta_hat / Std_Error
cat("\nt-values:\n")
print(t_values)

# Step 9: R-squared
SSR <- sum(residuals^2)
SST <- sum((Y - mean(Y))^2)
R2 <- 1 - SSR/SST
cat("\nR-squared:\n")
print(R2)

# Step 10: Degrees of freedom
df <- n - k
cat("\nDegrees of Freedom:\n")
print(df)
