##### Problem 12.34 #####

# Step 1: Read CSV data
# CSV file should have columns: Year, Sales, Inventories, Ratio
data <- read.csv("C:/Users/USER/Downloads/Econometrics Lab/Autocorrelation_DW_GFT.csv")

# Step 2: Define variables
Y <- data$Inventories   # Dependent variable
X <- data$Sales         # Independent variable
n <- length(Y)

# Step 3: Estimate regression Yt = β1 + β2*Xt + ut
X_mat <- cbind(1, X)                  # Design matrix [Intercept, X]
beta_hat <- solve(t(X_mat) %*% X_mat) %*% (t(X_mat) %*% Y)  
# Formula: β̂ = (X'X)^(-1) X'Y
beta_hat

# Step 4: Compute residuals
Y_hat <- X_mat %*% beta_hat
residuals <- Y - Y_hat

# Step 5: Durbin-Watson statistic
# Formula: DW = Σ (et - et-1)^2 / Σ et^2
num <- sum((residuals[2:n] - residuals[1:(n-1)])^2)
den <- sum(residuals^2)
DW <- num / den
DW

# Step 6: Breusch-Godfrey test (say p=2)
p <- 2
p
lag_res <- embed(residuals, p+1)   # Create lagged residuals
res_dep <- lag_res[,1]             # Dependent variable: e_t
lagged_terms <- lag_res[,2:(p+1)]  # e_(t-1), e_(t-2), ...
X_BG <- cbind(1, X[(p+1):n], lagged_terms)

# Auxiliary regression: e_t = α0 + α1*X + α2*e_(t-1) + ... + αp*e_(t-p)
alpha_hat <- solve(t(X_BG) %*% X_BG) %*% (t(X_BG) %*% res_dep)
res_BG <- res_dep - X_BG %*% alpha_hat

# R² from auxiliary regression
SSR <- sum((X_BG %*% alpha_hat - mean(res_dep))^2)
SST <- sum((res_dep - mean(res_dep))^2)
R2 <- SSR / SST

# LM test statistic: LM = n_eff * R²  ~ χ²(p)
n_eff <- length(res_dep)
LM_stat <- n_eff * R2
LM_stat

# Step 7: Decision
# If DW < 2 → positive autocorrelation suspected
# If LM test > χ² critical value → reject H0 (no autocorrelation)
# Here, χ² critical value = 5.991
# Since LM = 3.80 < 5.99, we fail to reject H₀.
# This means there is no strong evidence of higher-order (AR(2)) autocorrelation.
