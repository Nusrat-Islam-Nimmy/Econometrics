# Example- 10.27 check multicollinearity using VIF
# Model: ln(Imports) = β1 + β2*ln(GDP) + β3*ln(CPI) + u
# CSV file columns: Year, CPI, GDP, Imports

# Step 1: Read CSV file
data <- read.csv("C:/Users/USER/Downloads/Econometrics Lab/Multicollinearity.csv")

# Step 2: Take natural logarithms of dependent and independent variables
lnImports <- log(data$Imports)  # ln(Imports)
lnGDP <- log(data$GDP)          # ln(GDP)
lnCPI <- log(data$CPI)          # ln(CPI)

# Step 3: Fit multiple linear regression manually
# Formula: beta_hat = (X'X)^(-1) X'y
X <- cbind(1, lnGDP, lnCPI)             # Design matrix with intercept
beta_hat <- solve(t(X) %*% X) %*% t(X) %*% lnImports  # OLS estimates

# Step 4: Predicted values and residuals
y_hat <- X %*% beta_hat
residuals <- lnImports - y_hat

# Step 5: Calculate VIF manually
# Formula: VIF_j = 1 / (1 - R_j^2)
# R_j^2 is obtained by regressing X_j on all other independent variables

# VIF for lnGDP
# Regress lnGDP on lnCPI: lnGDP = α0 + α1*lnCPI + error
X_gdp <- cbind(1, lnCPI)
beta_gdp <- solve(t(X_gdp) %*% X_gdp) %*% t(X_gdp) %*% lnGDP
lnGDP_hat <- X_gdp %*% beta_gdp
R2_gdp <- 1 - sum((lnGDP - lnGDP_hat)^2) / sum((lnGDP - mean(lnGDP))^2)
VIF_gdp <- 1 / (1 - R2_gdp)

# VIF for lnCPI
# Regress lnCPI on lnGDP: lnCPI = α0 + α1*lnGDP + error
X_cpi <- cbind(1, lnGDP)
beta_cpi <- solve(t(X_cpi) %*% X_cpi) %*% t(X_cpi) %*% lnCPI
lnCPI_hat <- X_cpi %*% beta_cpi
R2_cpi <- 1 - sum((lnCPI - lnCPI_hat)^2) / sum((lnCPI - mean(lnCPI))^2)
VIF_cpi <- 1 / (1 - R2_cpi)

# Step 6: Display VIF values
cat("VIF for lnGDP: ", VIF_gdp, "\n")
cat("VIF for lnCPI: ", VIF_cpi, "\n")

# Step 7: Interpretation
# VIF = 1: No correlation with other variables
# 1 < VIF < 5: Moderate correlation, acceptable
# VIF > 10: High correlation → serious multicollinearity
