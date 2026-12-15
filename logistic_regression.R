# Logistic regression on the SYNTHETIC sample data in this folder.
# Run from this folder:  Rscript logistic_regression.R
d <- read.csv("mock_data.csv", stringsAsFactors = TRUE)
d$county <- relevel(d$county, ref = "Baltimore City")
d$facility <- relevel(d$facility, ref = "Inpatient psychiatric")
d$barrier <- relevel(d$barrier, ref = "None")
d$age_group <- relevel(d$age_group, ref = "Child / youth")
fit <- glm(placed_7d ~ county + facility + barrier + age_group + scale(contact_attempts) + scale(days_to_contact), data = d, family = binomial)
print(summary(fit))
print(round(exp(cbind(OR = coef(fit), confint.default(fit))), 3))
# Discrimination (AUC) without extra packages:
p <- predict(fit, type = "response")
r <- rank(p); n1 <- sum(d$placed_7d == 1); n0 <- sum(d$placed_7d == 0)
cat("AUC:", round((sum(r[d$placed_7d == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0), 3), "\n")
