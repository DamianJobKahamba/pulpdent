# Logistic regression on the SYNTHETIC sample data in this folder.
# Run from this folder:  Rscript logistic_regression.R
d <- read.csv("mock_data.csv", stringsAsFactors = TRUE)
d$material <- relevel(d$material, ref = "Composite A")
d$procedure <- relevel(d$procedure, ref = "Class I")
d$tooth <- relevel(d$tooth, ref = "Molar")
d$experience <- relevel(d$experience, ref = "Under 5 years")
fit <- glm(failed_12m ~ material + procedure + tooth + experience + scale(age) + scale(cavity_mm), data = d, family = binomial)
print(summary(fit))
print(round(exp(cbind(OR = coef(fit), confint.default(fit))), 3))
# Discrimination (AUC) without extra packages:
p <- predict(fit, type = "response")
r <- rank(p); n1 <- sum(d$failed_12m == 1); n0 <- sum(d$failed_12m == 0)
cat("AUC:", round((sum(r[d$failed_12m == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0), 3), "\n")
