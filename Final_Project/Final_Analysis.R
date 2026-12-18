# ==========================================
# Final Project: Education and Earnings
# ACS PUMS 2019, 2021, and 2023
# ==========================================


library(dplyr)
library(ggplot2)
library(tidyr)


setwd("C:/Users/Yerr1/Documents/ecob2000_lecture1/Final_Project")


clean_us <- readRDS("data/clean_us.rds")


dim(clean_us)
table(clean_us$year)
table(clean_us$education, clean_us$year)


dir.create("figures", showWarnings = FALSE)
dir.create("results", showWarnings = FALSE)

# ==========================================
# 1. Descriptive Statistics
# ==========================================

descriptive_stats <- clean_us %>%
  group_by(year, education) %>%
  summarise(
    n = n(),
    mean_real_wage = weighted.mean(real_wage, PWGTP),
    sd_real_wage = sqrt(
      weighted.mean(
        (real_wage - weighted.mean(real_wage, PWGTP))^2,
        PWGTP
      )
    ),
    mean_age = weighted.mean(AGEP, PWGTP),
    .groups = "drop"
  )

print(descriptive_stats)

write.csv(
  descriptive_stats,
  "results/descriptive_statistics.csv",
  row.names = FALSE
)

# ==========================================
# 2. Figures
# ==========================================

# Figure 1: Average real earnings

p1 <- ggplot(
  descriptive_stats,
  aes(
    x = year,
    y = mean_real_wage,
    color = education,
    group = education
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  labs(
    title = "Average Real Earnings by Education Level",
    subtitle = "2019–2023, constant 2019 dollars",
    x = "Year",
    y = "Average annual earnings ($)",
    color = "Education"
  ) +
  theme_minimal()

print(p1)

ggsave(
  "figures/average_real_earnings.png",
  p1,
  width = 10,
  height = 6,
  dpi = 300
)


# Figure 2: Earnings index (2019 = 100)

indexed_wages <- descriptive_stats %>%
  group_by(education) %>%
  mutate(
    index = mean_real_wage /
      mean_real_wage[year == "2019"] * 100
  ) %>%
  ungroup()

p2 <- ggplot(
  indexed_wages,
  aes(
    x = year,
    y = index,
    color = education,
    group = education
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  labs(
    title = "Real Earnings Index by Education Level",
    subtitle = "2019 = 100; constant 2019 dollars",
    x = "Year",
    y = "Earnings index",
    color = "Education"
  ) +
  theme_minimal()

print(p2)

ggsave(
  "figures/earnings_index.png",
  p2,
  width = 10,
  height = 6,
  dpi = 300
)

# ==========================================
# 3. Regression Analysis
# ==========================================

# Model 1: Education only
model1 <- lm(
  log_wage ~ education,
  data = clean_us,
  weights = PWGTP / mean(PWGTP)
)

# Model 2: Add age
model2 <- lm(
  log_wage ~ education + AGEP + I(AGEP^2),
  data = clean_us,
  weights = PWGTP / mean(PWGTP)
)

# Model 3: Add demographic controls
model3 <- lm(
  log_wage ~ education + AGEP + I(AGEP^2) + SEX + RAC1P,
  data = clean_us,
  weights = PWGTP / mean(PWGTP)
)

# Model 4: Add education-year interactions
model4 <- lm(
  log_wage ~ education * year + AGEP + I(AGEP^2) + SEX + RAC1P,
  data = clean_us,
  weights = PWGTP / mean(PWGTP)
)

# Display regression results
summary(model1)
summary(model2)
summary(model3)
summary(model4)

# ==========================================
# 4. Model Comparison and Joint Test
# ==========================================

# Model 4 without education-year interactions
model4_additive <- lm(
  log_wage ~ education + year + AGEP + I(AGEP^2) + SEX + RAC1P,
  data = clean_us,
  weights = PWGTP / mean(PWGTP)
)

# Test whether education-year interactions are jointly significant
anova(model4_additive, model4)

# Compare explanatory power
model_comparison <- data.frame(
  Model = c(
    "Model 1: Education",
    "Model 2: + Age",
    "Model 3: + Demographics",
    "Model 4: + Year Interactions"
  ),
  Observations = c(
    nobs(model1),
    nobs(model2),
    nobs(model3),
    nobs(model4)
  ),
  R_squared = c(
    summary(model1)$r.squared,
    summary(model2)$r.squared,
    summary(model3)$r.squared,
    summary(model4)$r.squared
  )
)

print(model_comparison)

write.csv(
  model_comparison,
  "results/model_comparison.csv",
  row.names = FALSE
)

# ==========================================
# 5. Prediction Accuracy
# ==========================================

# Create training and testing samples
set.seed(123)

train_index <- sample(
  seq_len(nrow(clean_us)),
  size = floor(0.8 * nrow(clean_us))
)

train_data <- clean_us[train_index, ]
test_data <- clean_us[-train_index, ]

# Estimate models using training data

model1_train <- lm(
  log_wage ~ education,
  data = train_data,
  weights = PWGTP / mean(PWGTP)
)

model2_train <- lm(
  log_wage ~ education + AGEP + I(AGEP^2),
  data = train_data,
  weights = PWGTP / mean(PWGTP)
)

model3_train <- lm(
  log_wage ~ education + AGEP + I(AGEP^2) + SEX + RAC1P,
  data = train_data,
  weights = PWGTP / mean(PWGTP)
)

model4_train <- lm(
  log_wage ~ education * year + AGEP + I(AGEP^2) + SEX + RAC1P,
  data = train_data,
  weights = PWGTP / mean(PWGTP)
)

# Predict earnings in the test sample

predictions <- data.frame(
  actual = test_data$log_wage,
  model1 = predict(model1_train, newdata = test_data),
  model2 = predict(model2_train, newdata = test_data),
  model3 = predict(model3_train, newdata = test_data),
  model4 = predict(model4_train, newdata = test_data)
)

# Calculate weighted prediction errors

prediction_comparison <- data.frame(
  Model = c(
    "Model 1: Education",
    "Model 2: + Age",
    "Model 3: + Demographics",
    "Model 4: + Year Interactions"
  ),
  Weighted_RMSE = c(
    sqrt(weighted.mean((predictions$actual - predictions$model1)^2, test_data$PWGTP)),
    sqrt(weighted.mean((predictions$actual - predictions$model2)^2, test_data$PWGTP)),
    sqrt(weighted.mean((predictions$actual - predictions$model3)^2, test_data$PWGTP)),
    sqrt(weighted.mean((predictions$actual - predictions$model4)^2, test_data$PWGTP))
  ),
  Weighted_MAE = c(
    weighted.mean(abs(predictions$actual - predictions$model1), test_data$PWGTP),
    weighted.mean(abs(predictions$actual - predictions$model2), test_data$PWGTP),
    weighted.mean(abs(predictions$actual - predictions$model3), test_data$PWGTP),
    weighted.mean(abs(predictions$actual - predictions$model4), test_data$PWGTP)
  )
)

print(prediction_comparison)

write.csv(
  prediction_comparison,
  "results/prediction_comparison.csv",
  row.names = FALSE
)

# ==========================================
# 6. Robustness Checks: Gender
# ==========================================

# Separate male and female samples
male_data <- subset(clean_us, SEX == "1")
female_data <- subset(clean_us, SEX == "2")

# Male regression
model_male <- lm(
  log_wage ~ education * year + AGEP + I(AGEP^2) + RAC1P,
  data = male_data,
  weights = PWGTP / mean(PWGTP)
)

# Female regression
model_female <- lm(
  log_wage ~ education * year + AGEP + I(AGEP^2) + RAC1P,
  data = female_data,
  weights = PWGTP / mean(PWGTP)
)

summary(model_male)
summary(model_female)

# Formal test of gender differences
model_sex_2way <- lm(
  log_wage ~ (education + year + SEX)^2 +
    AGEP + I(AGEP^2) + RAC1P,
  data = clean_us,
  weights = PWGTP / mean(PWGTP)
)

model_sex_3way <- lm(
  log_wage ~ education * year * SEX +
    AGEP + I(AGEP^2) + RAC1P,
  data = clean_us,
  weights = PWGTP / mean(PWGTP)
)

anova(model_sex_2way, model_sex_3way)

# ==========================================
# 7. Robustness Checks: Age Groups
# ==========================================

# Divide sample into two age groups
younger_data <- subset(clean_us, AGEP >= 25 & AGEP <= 44)
older_data <- subset(clean_us, AGEP >= 45 & AGEP <= 64)

# Younger workers
model_younger <- lm(
  log_wage ~ education * year + SEX + RAC1P,
  data = younger_data,
  weights = PWGTP / mean(PWGTP)
)

# Older workers
model_older <- lm(
  log_wage ~ education * year + SEX + RAC1P,
  data = older_data,
  weights = PWGTP / mean(PWGTP)
)

summary(model_younger)
summary(model_older)

# Formal test of age-group differences
model_age_2way <- lm(
  log_wage ~ (education + year + age_group)^2 +
    SEX + RAC1P,
  data = transform(
    clean_us,
    age_group = ifelse(AGEP <= 44, "Younger", "Older")
  ),
  weights = PWGTP / mean(PWGTP)
)

model_age_3way <- lm(
  log_wage ~ education * year * age_group +
    SEX + RAC1P,
  data = transform(
    clean_us,
    age_group = ifelse(AGEP <= 44, "Younger", "Older")
  ),
  weights = PWGTP / mean(PWGTP)
)

anova(model_age_2way, model_age_3way)

# ==========================================
# 8. Final Results
# ==========================================


saveRDS(
  list(
    model1 = model1,
    model2 = model2,
    model3 = model3,
    model4 = model4,
    model4_additive = model4_additive,
    model_male = model_male,
    model_female = model_female,
    model_sex_2way = model_sex_2way,
    model_sex_3way = model_sex_3way,
    model_younger = model_younger,
    model_older = model_older,
    model_age_2way = model_age_2way,
    model_age_3way = model_age_3way
  ),
  "results/regression_models.rds"
)


saveRDS(
  clean_us,
  "data/clean_us.rds"
)


list.files(
  ".",
  recursive = TRUE
)

class(clean_us$ADJINC)
head(unique(clean_us$ADJINC), 10)

head(clean_us[, c("WAGP", "ADJINC", "adjusted_wage", "real_wage", "year")])

clean_us %>%
  filter(year %in% c("2021", "2023")) %>%
  select(WAGP, ADJINC, adjusted_wage, real_wage, year) %>%
  head(10)

clean_us %>%
  filter(year == "2023") %>%
  select(WAGP, ADJINC, adjusted_wage, real_wage, year) %>%
  head(5)

table(clean_us$year)

colSums(is.na(clean_us[, c(
  "real_wage", "log_wage", "education",
  "AGEP", "SEX", "RAC1P", "PWGTP"
)]))

summary(clean_us[, c(
  "real_wage", "log_wage", "AGEP", "PWGTP"
)])

table(clean_us$education, useNA = "ifany")

clean_us %>%
  group_by(education) %>%
  summarise(
    min_schl = min(as.numeric(SCHL)),
    max_schl = max(as.numeric(SCHL)),
    .groups = "drop"
  )

class(clean_us$year)

levels(clean_us$year)

levels(clean_us$education)

summary(clean_us$PWGTP)

all.equal(clean_us$log_wage, log(clean_us$real_wage))

formula(model3)

nobs(model3)

head(model.weights(model3))

model3$call

head(model3$weights)

model1$call
model2$call
model4$call

names(coef(model4))

sapply(
  list(model1, model2, model3, model4),
  function(x) summary(x)$r.squared
)

anova(model3, model4)

summary(model4)$coefficients

prediction_comparison

c(
  train_size = nrow(train_data),
  test_size = nrow(test_data),
  total = nrow(train_data) + nrow(test_data)
)

set.seed(123)
head(train_data$log_wage)
head(train_data)
head(test_data$PWGTP)

read.csv("results/prediction_comparison.csv")
file.exists("results/regression_models.rds")

saved_models <- readRDS("results/regression_models.rds")

names(saved_models)

file.exists("results/descriptive_statistics.csv")
file.exists("figures/average_real_earnings.png")
file.exists("figures/earnings_index.png")
list.files(".", recursive = TRUE)

print(model_comparison)
summary(model4)

models <- list(
  Male = model_male,
  Female = model_female,
  Younger = model_younger,
  Older = model_older
)

for (group in names(models)) {
  cat("\n", group, "\n")
  coefficients <- summary(models[[group]])$coefficients
  print(coefficients[
    grepl("education.*:year", rownames(coefficients)),
    c("Estimate", "Pr(>|t|)")
  ])
}