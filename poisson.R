# ==========================================
# 1. Load packages and data
# ==========================================

library(glm2)
data(crabs)


# ==========================================
# 2. Initial data inspection
# ==========================================

head(crabs)

dim(crabs)

colSums(is.na(crabs))

summary(crabs)


# ==========================================
# 3. Fit Poisson Regression
# ==========================================

model_crabs_poisson <- glm(
  Satellites ~ Width + Dark + GoodSpine,
  data = crabs,
  family = poisson
)

summary(model_crabs_poisson)


# ==========================================
# 4. Calculate IRR for Poisson
# ==========================================

exp(coef(model_crabs_poisson))


# ==========================================
# 5. Check overdispersion
# ==========================================

# Deviance / Residual df

deviance(model_crabs_poisson) /
  df.residual(model_crabs_poisson)


# Pearson Chi-Square / Residual df

phi_pearson <- sum(
  residuals(model_crabs_poisson, type = "pearson")^2
) / df.residual(model_crabs_poisson)

phi_pearson


# ==========================================
# 6. Fit Quasi-Poisson Regression
# ==========================================

model_crabs_quasi <- glm(
  Satellites ~ Width + Dark + GoodSpine,
  data = crabs,
  family = quasipoisson
)

summary(model_crabs_quasi)


# ==========================================
# 7. Calculate IRR for Quasi-Poisson
# ==========================================

exp(coef(model_crabs_quasi))


# ==========================================
# 8. Compare coefficients
# ==========================================

coef(model_crabs_poisson)

coef(model_crabs_quasi)


# ==========================================
# 9. Compare standard errors
# ==========================================

data.frame(
  Poisson_SE = coef(summary(model_crabs_poisson))[, 2],
  Quasi_SE = coef(summary(model_crabs_quasi))[, 2]
)


# ==========================================
# 10. Compare p-values
# ==========================================

data.frame(
  Poisson_Pvalue = coef(summary(model_crabs_poisson))[, 4],
  Quasi_Pvalue = coef(summary(model_crabs_quasi))[, 4]
)


# ==========================================
# 11. Formal overdispersion test (optional)
# ==========================================

install.packages("AER")

library(AER)

dispersiontest(model_crabs_poisson)

