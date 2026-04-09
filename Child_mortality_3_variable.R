# Step 1: Load Data
data <- read.csv("C:/Users/USER/Downloads/Econometrics Lab/Child_mortality.csv")

# Dependent variable (Child Mortality)
Y <- as.matrix(data$CM)

# Independent variables
X1 <- as.matrix(data$PGNP)   # per capita GNP
X2 <- as.matrix(data$FLFP)   # female literacy rate
X3 <- as.matrix(data$TFR)    # total fertility rate

n <- nrow(data)   # number of observations

# Add intercept column (vector of 1s)
X <- cbind(1, X1, X2, X3)


# Step 2: Estimate Beta using OLS formula (X'X)^-1 X'Y
XtX <- t(X) %*% X
XtY <- t(X) %*% Y
Beta_hat <- solve(XtX) %*% XtY
cat("Beta Estimates (Intercept, PGNP, FLFP, TFR):\n")
print(Beta_hat)


# Step 3: Compute Fitted values and Residuals
Y_hat <- X %*% Beta_hat
residuals <- Y - Y_hat


# Step 4: Compute R-squared
SSR <- sum(residuals^2)              # Residual Sum of Squares
SST <- sum((Y - mean(Y))^2)          # Total Sum of Squares
R2 <- 1 - SSR/SST
cat("\nR-squared:\n")
print(R2)


# Step 5: Compute Adjusted R-squared
k <- ncol(X)   # number of parameters (intercept + 3 regressors)
Adj_R2 <- 1 - (SSR/(n-k)) / (SST/(n-1))
cat("\nAdjusted R-squared:\n")
print(Adj_R2)
