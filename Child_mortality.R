## Step 1: Load Data
# Read CSV
data <- read.csv("C:/Users/USER/Downloads/Econometrics Lab/Child_mortality.csv")
View(data)
# Extract variables
Y <- as.matrix(data$CM) # Dependent variable
Y
X1 <- as.matrix(data$PGNP)        # Independent 1
X1
X2 <- as.matrix(data$FLFP)        # Independent 2
X2

# Number of observations
n <- nrow(data)
n

# Add intercept column (vector of 1s)
X <- cbind(1, X1, X2)
X

## Step 2: Estimate β using (X'X)^(-1)X'Y
# Beta_hat = (X'X)^-1 X'Y
XtX <- t(X) %*% X
XtY <- t(X) %*% Y
Beta_hat <- solve(XtX) %*% XtY      ### Here, solve() is the built-in R function to compute the matrix inverse
Beta_hat


## Step 3: Estimate β2, β3 using closed-form formulas
# Center variables (deviations from mean)
y <- data$CM - mean(data$CM)
x2 <- data$PGNP - mean(data$PGNP)
x3 <- data$FLFP - mean(data$FLFP)

# Compute sums
sum_yx2 <- sum(y * x2)
sum_yx3 <- sum(y * x3)
sum_x2sq <- sum(x2^2)
sum_x3sq <- sum(x3^2)
sum_x2x3 <- sum(x2 * x3)

# Closed-form Beta2 and Beta3
Beta2 <- (sum_yx2 * sum_x3sq - sum_yx3 * sum_x2x3) /
  (sum_x2sq * sum_x3sq - (sum_x2x3)^2)

Beta3 <- (sum_yx3 * sum_x2sq - sum_yx2 * sum_x2x3) /
  (sum_x2sq * sum_x3sq - (sum_x2x3)^2)

# Intercept
Beta1 <- mean(data$CM) - Beta2 * mean(data$PGNP) - Beta3 * mean(data$FLFP)

c(Beta1, Beta2, Beta3)


## Step 4: Compute R-squared manually
# Predicted Y
Y_hat <- X %*% Beta_hat

# Residuals
residuals <- Y - Y_hat

# SSR and SST
SSR <- sum(residuals^2)
SST <- sum((Y - mean(Y))^2)

# R-squared
R2 <- 1 - SSR/SST
R2


## Step 5: Adjusted R-Square Calculation
# Number of observations and parameters
n <- nrow(data)
k <- ncol(X)   # includes intercept

# SSR and SST
SSR <- sum((Y - Y_hat)^2)
SST <- sum((Y - mean(Y))^2)

# R-squared
R2 <- 1 - SSR/SST

# Adjusted R-squared
Adj_R2 <- 1 - (SSR/(n-k)) / (SST/(n-1))

R2
Adj_R2

