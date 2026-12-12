# =============================================================================
# STAT 410 - Homework 1, Exercise 1.2
# Linear regression: effect of drug, age, and gender on excess weight loss
# Run from the repository root so the relative data path below works.
# =============================================================================

# install.packages("rcompanion")   # run once if not installed
library(rcompanion)

# ---- 1. Load data -----------------------------------------------------------
weightloss.data <- read.csv("data/exercise_1_2_weight_loss.csv", header = TRUE)
str(weightloss.data)

# ---- 2. Check normality of the response (EWL) -------------------------------
dir.create("figures", showWarnings = FALSE)
png("figures/ewl_histogram_normal_fit.png", width = 800, height = 500)
par(mar = c(5, 5, 5, 5))
plotNormalHistogram(weightloss.data$EWL, main = "Distribution of EWL with fitted normal")
dev.off()

shapiro.test(weightloss.data$EWL)

# ---- 3. Fit the model (reference levels: drug A, gender M) ------------------
weightloss.data$drug   <- relevel(as.factor(weightloss.data$drug),   ref = "A")
weightloss.data$gender <- relevel(as.factor(weightloss.data$gender), ref = "M")

fitted.model <- glm(EWL ~ drug + age + gender,
                    data = weightloss.data,
                    family = gaussian(link = "identity"))
summary(fitted.model)

# Note: sigma() returns the unbiased estimate (RSS / residual df = 28).
# SAS PROC GENMOD reports the ML estimate (RSS / n = 32), which is smaller.
sigma(fitted.model)
sqrt(deviance(fitted.model) / nrow(weightloss.data))   # ML estimate, matches SAS

# 95% confidence intervals for the coefficients
confint.default(fitted.model)   # Wald intervals (same method as SAS)
confint(fitted.model)           # profile-likelihood intervals

# ---- 4. Overall model fit: likelihood ratio test vs. intercept-only ---------
null.model <- glm(EWL ~ 1, data = weightloss.data,
                  family = gaussian(link = "identity"))
lr.stat <- as.numeric(-2 * (logLik(null.model) - logLik(fitted.model)))
lr.p    <- pchisq(lr.stat, df = 3, lower.tail = FALSE)
cat("LR statistic:", round(lr.stat, 4), " p-value:", round(lr.p, 4), "\n")

# ---- 5. Prediction: 35-year-old male on drug A ------------------------------
predict(fitted.model,
        newdata = data.frame(drug = "A", age = 35, gender = "M"))
