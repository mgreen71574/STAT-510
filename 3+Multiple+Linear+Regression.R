# Compare three ways to model the same salary data
# 1. Education as a factor: different intercepts, common age slope
# 2. Education as a numeric score: one linear education trend
# 3. Separate regressions: each education group has its own intercept and slope

library(ggplot2)

# Read the data file from the current working directory
salary_data <- read.csv("salary_data.csv", stringsAsFactors = FALSE)

# Keep the education order consistent in tables and plots
salary_data$education <- factor(
  salary_data$education,
  levels = c("highschool", "bachelor", "advanced_degree")
)

# Check the variables and group sizes
str(salary_data)
print(table(salary_data$education))

# -----------------------------------------------------------------------------
# Model 1: Education is categorical (factor)
# Each non-reference education group gets its own intercept adjustment.
# The age slope is the same for all education groups.
# Highschool is the reference category.
# -----------------------------------------------------------------------------
model_factor <- lm(salary ~ age + education, data = salary_data)
summary(model_factor)
vcov(model_factor)

# -----------------------------------------------------------------------------
# Model 2: Education is represented by ordered numeric scores 1, 2, and 3
# This assumes equal one-step changes from highschool to bachelor and
# from bachelor to advanced degree. It imposes one linear education effect.
# -----------------------------------------------------------------------------
salary_data$education_numeric <- as.integer(salary_data$education)
model_numeric <- lm(salary ~ age + education_numeric, data = salary_data)
summary(model_numeric)
vcov(model_numeric)

# -----------------------------------------------------------------------------
# Model 3: Fit one regression within each education group
# Both intercept and age slope may differ across education groups.
# This is equivalent to allowing an age-by-education interaction.
# -----------------------------------------------------------------------------
data_highschool <- subset(salary_data, education == "highschool")
data_bachelor <- subset(salary_data, education == "bachelor")
data_advanced <- subset(salary_data, education == "advanced_degree")

model_highschool <- lm(salary ~ age, data = data_highschool)
model_bachelor <- lm(salary ~ age, data = data_bachelor)
model_advanced <- lm(salary ~ age, data = data_advanced)

cat("\nHighschool regression:\n")
summary(model_highschool)
vcov(model_highschool)

cat("\nBachelor regression:\n")
summary(model_bachelor)
vcov(model_bachelor)

cat("\nAdvanced-degree regression:\n")
summary(model_advanced)
vcov(model_advanced)

# The combined interaction model has the same fitted values as the three
# separate regressions. It is used below only to report overall fit statistics.
model_separate_combined <- lm(salary ~ age * education, data = salary_data)

# Show the three model formulas together
cat("\nModel formulas:\n")
print(formula(model_factor))
print(formula(model_numeric))
print(formula(model_separate_combined))

# Compare model fit statistics on the same response and observations
model_comparison <- data.frame(
  Model = c("Factor education", "Numeric education", "Separate group lines"),
  R_squared = c(summary(model_factor)$r.squared,
                summary(model_numeric)$r.squared,
                summary(model_separate_combined)$r.squared),
  Adjusted_R_squared = c(summary(model_factor)$adj.r.squared,
                        summary(model_numeric)$adj.r.squared,
                        summary(model_separate_combined)$adj.r.squared),
  Residual_SE = c(summary(model_factor)$sigma,
                  summary(model_numeric)$sigma,
                  summary(model_separate_combined)$sigma),
  AIC = c(AIC(model_factor), AIC(model_numeric), AIC(model_separate_combined))
)
print(model_comparison, row.names = FALSE)

# Plot the raw observations and the three fitted-model predictions.
# The factor model has parallel lines; the numeric model has one fitted plane,
# so its education-specific lines are parallel; the separate-lines model may
# have different slopes by education group.
plot_data <- expand.grid(
  age = seq(min(salary_data$age), max(salary_data$age), length.out = 100),
  education = levels(salary_data$education)
)
plot_data$education <- factor(plot_data$education,
                              levels = levels(salary_data$education))
plot_data$education_numeric <- as.integer(plot_data$education)
plot_data$fit_factor <- predict(model_factor, newdata = plot_data)
plot_data$fit_numeric <- predict(model_numeric, newdata = plot_data)
plot_data$fit_separate <- predict(model_separate_combined, newdata = plot_data)

# Display the raw data once, followed by fitted lines from each model
p_factor <- ggplot(salary_data, aes(x = age, y = salary, color = education)) +
  geom_point() +
  geom_line(data = plot_data, aes(y = fit_factor), linewidth = 1) +
  labs(title = "Model 1: Factor education", x = "Age", y = "Salary",
       color = "Education") +
  scale_color_manual(
    values = c("highschool" = "blue", "bachelor" = "green", "advanced_degree" = "red"),
    labels = c("Highschool", "Bachelor", "Advanced Degree")
  ) +
  theme_minimal()

p_numeric <- ggplot(salary_data, aes(x = age, y = salary, color = education)) +
  geom_point() +
  geom_line(data = plot_data, aes(y = fit_numeric), linewidth = 1) +
  labs(title = "Model 2: Numeric education score", x = "Age", y = "Salary",
       color = "Education") +
  scale_color_manual(
    values = c("highschool" = "blue", "bachelor" = "green", "advanced_degree" = "red"),
    labels = c("Highschool", "Bachelor", "Advanced Degree")
  ) +
  theme_minimal()

# Model 3: Show all three separately fitted regressions together.
# Points and fitted lines use the same color for each education group.
p_separate <- ggplot(salary_data, aes(x = age, y = salary, color = education)) +
  geom_point(alpha = 0.65) +
  geom_line(data = plot_data, aes(y = fit_separate), linewidth = 1.2) +
  labs(title = "Model 3: Separate Regression Lines by Education",
       x = "Age", y = "Salary", color = "Education") +
  scale_color_manual(
    values = c("highschool" = "blue", "bachelor" = "green", "advanced_degree" = "red"),
    labels = c("Highschool", "Bachelor", "Advanced Degree")
  ) +
  theme_minimal()

print(p_factor)
print(p_numeric)
print(p_separate)
