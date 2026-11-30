salary_data <- read.csv("salary_data_teaching.csv")

# The first education level is the reference category in the regression.
salary_data$education <- factor(
  salary_data$education,
  levels = c("highschool", "bachelor", "advanced_degree")
)

# With numeric job_level, a change from 1 to 2 has the same fitted effect
# as a change from 2 to 3. midterm_score is modeled per one-point increase.
model_numeric <- lm(
  salary ~ age + education + job_level + midterm_score,
  data = salary_data
)
summary(model_numeric)

salary_data$job_level <- as.factor(salary_data$job_level)
score_mean <- mean(salary_data$midterm_score)

# The right endpoint of the first interval is included, so a score exactly
# equal to the mean belongs to 'At or below mean'.
salary_data$score_group <- cut(
  salary_data$midterm_score,
  breaks = c(-Inf, score_mean, Inf),
  labels = c("At or below mean", "Above mean"),
  include.lowest = TRUE
)

cat("\nMean midterm score: ", score_mean, "\n", sep = "")
table(salary_data$job_level)
table(salary_data$score_group)

# The first factor levels (job level 1 and at or below the mean) are omitted
# from the design matrix; other category coefficients compare against them.
model_factor <- lm(
  salary ~ age + education + job_level + score_group,
  data = salary_data
)
summary(model_factor)

# Changing the reference level changes which indicator is omitted.
salary_data$job_level <- relevel(salary_data$job_level, ref = "2")
salary_data$score_group <- relevel(salary_data$score_group, ref = "Above mean")

model_new_reference <- lm(
  salary ~ age + education + job_level + score_group,
  data = salary_data
)
summary(model_new_reference)

# The two factor models have identical fitted values despite different
# coefficient interpretations.
print(c(numeric = summary(model_numeric)$r.squared,
        factor = summary(model_factor)$r.squared,
        changed_reference = summary(model_new_reference)$r.squared))

