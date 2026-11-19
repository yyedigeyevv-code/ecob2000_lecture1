library(ggplot2)
library(tidyverse)
library(haven)

setwd("C:/Users/Yerr1/Documents/ecob2000_lecture1")

load("ACS2021_couples.RData")

trad_data <- acs2021_couples %>%
  filter(SEX == "Female", h_sex == 1) %>%
  mutate(
    age_diff = AGE - h_age,
    he_more_than_7yrs_than_her = as.numeric(age_diff < -7),
    educ_hs = as.numeric(EDUC == "Grade 12"),
    educ_somecoll = as.numeric(
      EDUC %in% c("1 year of college", "2 years of college")
    ),
    educ_college = as.numeric(EDUC == "4 years of college"),
    educ_advdeg = as.numeric(EDUC == "5+ years of college"),
    BA_plus = educ_college + educ_advdeg,
    REGION = as.factor(REGION),
    RACE = as.factor(RACE)
  )

dim(trad_data)

table(trad_data$he_more_than_7yrs_than_her)

table(trad_data$BA_plus)


model_lpm_v1 <- lm(
  he_more_than_7yrs_than_her ~ BA_plus + AGE + I(AGE * BA_plus),
  data = trad_data
)

summary(model_lpm_v1)

dat_use_BAplus <- trad_data %>%
  filter(BA_plus == 1)

dat_use_ltBA <- trad_data %>%
  filter(BA_plus == 0)

model_lpm_v1_BAplus <- lm(
  he_more_than_7yrs_than_her ~ AGE,
  data = dat_use_BAplus
)

model_lpm_v1_ltBA <- lm(
  he_more_than_7yrs_than_her ~ AGE,
  data = dat_use_ltBA
)

summary(model_lpm_v1_BAplus)
summary(model_lpm_v1_ltBA)


pred_full_BAplus <- predict(model_lpm_v1, newdata = dat_use_BAplus)
pred_separate_BAplus <- predict(model_lpm_v1_BAplus)

pred_full_ltBA <- predict(model_lpm_v1, newdata = dat_use_ltBA)
pred_separate_ltBA <- predict(model_lpm_v1_ltBA)

max(abs(pred_full_BAplus - pred_separate_BAplus))
max(abs(pred_full_ltBA - pred_separate_ltBA))

all.equal(
  unname(pred_full_BAplus),
  unname(pred_separate_BAplus)
)

all.equal(
  unname(pred_full_ltBA),
  unname(pred_separate_ltBA)
)


dat_for_analysis_sub <- trad_data %>%
  select(
    he_more_than_7yrs_than_her,
    educ_hs,
    educ_somecoll,
    educ_college,
    educ_advdeg,
    AGE,
    REGION,
    RACE
  ) %>%
  drop_na()

dat_for_analysis_sub <- model.matrix(
  he_more_than_7yrs_than_her ~ .,
  data = dat_for_analysis_sub
) %>%
  as.data.frame() %>%
  select(-`(Intercept)`)

dat_for_analysis_sub$he_more_than_7yrs_than_her <-
  trad_data$he_more_than_7yrs_than_her

names(dat_for_analysis_sub)

dim(dat_for_analysis_sub)

colSums(is.na(dat_for_analysis_sub))


set.seed(654321)

NN <- nrow(dat_for_analysis_sub)

restrict_1 <- runif(NN) < 0.1

summary(restrict_1)

dat_train <- subset(dat_for_analysis_sub, restrict_1)

dat_test <- subset(dat_for_analysis_sub, !restrict_1)

dim(dat_train)

dim(dat_test)

table(dat_train$he_more_than_7yrs_than_her)

table(dat_test$he_more_than_7yrs_than_her)


if (!requireNamespace("standardize", quietly = TRUE)) {
  install.packages("standardize")
}

library(standardize)

formula_sobj <- reformulate(
  names(dat_train)[names(dat_train) != "he_more_than_7yrs_than_her"],
  response = "he_more_than_7yrs_than_her"
)

sobj <- standardize(
  formula_sobj,
  dat_train,
  family = binomial
)

s_dat_test <- predict(sobj, dat_test)

summary(sobj$data)

dim(s_dat_test)


model_lpm1 <- lm(
  sobj$formula,
  data = sobj$data
)

model_logit1 <- glm(
  sobj$formula,
  family = binomial,
  data = sobj$data
)

pred_vals_lpm <- predict(
  model_lpm1,
  newdata = s_dat_test
)

pred_vals_logit <- predict(
  model_logit1,
  newdata = s_dat_test,
  type = "response"
)

cutoff <- mean(sobj$data$he_more_than_7yrs_than_her)

pred_model_lpm1 <- as.numeric(pred_vals_lpm > cutoff)

pred_model_logit1 <- as.numeric(pred_vals_logit > cutoff)

table(
  pred = pred_model_lpm1,
  true = dat_test$he_more_than_7yrs_than_her
)

table(
  pred = pred_model_logit1,
  true = dat_test$he_more_than_7yrs_than_her
)

mean(pred_model_lpm1 == dat_test$he_more_than_7yrs_than_her)

mean(pred_model_logit1 == dat_test$he_more_than_7yrs_than_her)


if (!requireNamespace("randomForest", quietly = TRUE)) {
  install.packages("randomForest")
}

library(randomForest)

set.seed(54321)

model_randFor <- randomForest(
  as.factor(he_more_than_7yrs_than_her) ~ .,
  data = sobj$data,
  ntree = 100,
  importance = TRUE
)

print(model_randFor)

round(importance(model_randFor), 2)

varImpPlot(model_randFor)

pred_rf <- predict(
  model_randFor,
  newdata = s_dat_test
)

table(
  pred = pred_rf,
  true = dat_test$he_more_than_7yrs_than_her
)

mean(
  as.numeric(as.character(pred_rf)) ==
    dat_test$he_more_than_7yrs_than_her
)


pred_rf_prob <- predict(
  model_randFor,
  newdata = s_dat_test,
  type = "prob"
)[, "1"]

pred_rf_adjusted <- as.numeric(pred_rf_prob > cutoff)

table(
  pred = pred_rf_adjusted,
  true = dat_test$he_more_than_7yrs_than_her
)

mean(
  pred_rf_adjusted ==
    dat_test$he_more_than_7yrs_than_her
)

sum(
  pred_rf_adjusted == 1 &
    dat_test$he_more_than_7yrs_than_her == 0
)

sum(
  pred_rf_adjusted == 0 &
    dat_test$he_more_than_7yrs_than_her == 1
)


if (!requireNamespace("e1071", quietly = TRUE)) {
  install.packages("e1071")
}

if (!requireNamespace("glmnet", quietly = TRUE)) {
  install.packages("glmnet")
}

library(glmnet)

x_train <- model.matrix(
  sobj$formula,
  data = sobj$data
)[, -1, drop = FALSE]

y_train <- sobj$data$he_more_than_7yrs_than_her

set.seed(54321)

model_lasso <- cv.glmnet(
  x = x_train,
  y = y_train,
  family = "binomial",
  alpha = 1,
  nfolds = 5
)

plot(model_lasso)

model_lasso$lambda.min

coef(model_lasso, s = "lambda.min")


x_test <- model.matrix(
  delete.response(terms(sobj$formula)),
  data = s_dat_test
)[, -1, drop = FALSE]

x_test <- x_test[, colnames(x_train), drop = FALSE]

pred_lasso_prob <- predict(
  model_lasso,
  newx = x_test,
  s = "lambda.min",
  type = "response"
)

pred_lasso <- as.numeric(pred_lasso_prob > cutoff)

table(
  pred = pred_lasso,
  true = dat_test$he_more_than_7yrs_than_her
)

mean(
  pred_lasso == dat_test$he_more_than_7yrs_than_her
)

sum(
  pred_lasso == 1 &
    dat_test$he_more_than_7yrs_than_her == 0
)

sum(
  pred_lasso == 0 &
    dat_test$he_more_than_7yrs_than_her == 1
)


set.seed(54321)

model_ridge <- cv.glmnet(
  x = x_train,
  y = y_train,
  family = "binomial",
  alpha = 0,
  nfolds = 5
)

model_ridge$lambda.min

coef(model_ridge, s = "lambda.min")

pred_ridge_prob <- predict(
  model_ridge,
  newx = x_test,
  s = "lambda.min",
  type = "response"
)

pred_ridge <- as.numeric(pred_ridge_prob > cutoff)

table(
  pred = pred_ridge,
  true = dat_test$he_more_than_7yrs_than_her
)

mean(
  pred_ridge == dat_test$he_more_than_7yrs_than_her
)


if (!requireNamespace("spikeslab", quietly = TRUE)) {
  install.packages("spikeslab")
}

library(spikeslab)

set.seed(54321)

spike_train <- sobj$data[
  sample(nrow(sobj$data), 5000),
]

model_spikeslab <- spikeslab(
  sobj$formula,
  data = spike_train
)

summary(model_spikeslab)

print(model_spikeslab)

plot(model_spikeslab)


model_spikeslab$names

colnames(spike_x_test)

setdiff(model_spikeslab$names, colnames(spike_x_test))

setdiff(colnames(spike_x_test), model_spikeslab$names)




# In this lab, I compared traditional regression models with
# machine learning methods to predict whether a husband is
# more than 7 years older than his wife.
#
# I used 412,275 observations from the ACS 2021 couples dataset.
# The data was divided into 41,271 training observations and
# 371,004 testing observations. I standardized the explanatory
# variables and used education, age, region, and race as predictors.
#
# Interaction Model
#
# First, I compared a combined OLS model with an interaction
# between age and college education against separate regressions
# for women with and without a bachelor's degree.
#
# Both approaches produced identical predictions, with differences
# close to zero. This shows that a fully interacted model can
# produce the same results as separate subgroup regressions.
#
# OLS and Logit
#
# OLS achieved 56.04% accuracy, while Logit achieved 60.13%.
# OLS had higher recall (59.57%) compared with Logit (54.07%),
# meaning it identified more actual positive cases.
#
# However, OLS produced 144,568 false positives, compared with
# 126,864 for Logit. Therefore, Logit performed better in terms
# of overall accuracy and produced fewer false positives.
#
# Random Forest
#
# Random Forest achieved 87.52% accuracy using the same
# classification cutoff as the other models.
#
# However, its recall was only 1.81%, meaning it failed to
# identify most of the actual positive cases. It produced
# only 1,344 false positives but 44,970 false negatives.
#
# This demonstrates that high accuracy does not necessarily
# mean good predictive performance, especially when the
# dependent variable is highly unbalanced.
#
# According to the variable importance results, age was the
# strongest predictor. Education and some race variables
# were also important.
#
# LASSO and Ridge
#
# LASSO achieved 59.92% accuracy, while Ridge achieved 59.89%.
# Both methods performed similarly to ordinary Logit.
#
# LASSO selected 19 of the 21 explanatory variables and
# eliminated REGION33 and RACE3 by setting their coefficients
# to zero. Ridge retained all explanatory variables but
# reduced the size of their coefficients.
#
# These results suggest that LASSO is useful for variable
# selection, although it did not significantly improve
# prediction accuracy compared with Logit.
#
# Spike and Slab
#
# I also estimated a Spike and Slab model using a smaller
# training sample of 5,000 observations.
#
# The model selected 18 predictors and reported an estimated
# mean squared error of 0.1059.
#
# Age, college education, advanced education, and several
# race and region indicators were among the most important
# variables.
#
# However, I could not calculate its testing accuracy because
# the prediction function did not return usable predictions.
# Therefore, I used this model mainly to examine variable
# selection rather than out-of-sample prediction performance.
#
# Support Vector Machines
#
# I attempted to estimate an SVM model, but the computation
# was too demanding and caused RStudio to freeze.
# Therefore, I excluded SVM from the final comparison.
#
# Overall Comparison
#
# Random Forest achieved the highest accuracy, but it also
# had the lowest recall. OLS had the highest recall but
# produced the most false positives.
#
# Logit, LASSO, and Ridge produced very similar results.
# Logit achieved slightly higher accuracy than LASSO and Ridge.
#
# The additional machine learning methods did not clearly
# outperform traditional Logit when considering both
# false positives and false negatives.
#
# The models also made different types of errors.
# Random Forest mostly predicted negative outcomes, while
# OLS, Logit, LASSO, and Ridge identified more positive cases
# but produced substantially more false positives.
#
# These differences suggest that combining models in an
# ensemble could be worth exploring in future analysis.
#
# Age and education were consistently useful predictors
# across multiple methods. However, variable importance
# does not establish a causal relationship.
#
# The results apply to this particular dataset and should
# not be interpreted as evidence that one method is always
# better than another.
#
# Finally, all prediction results were evaluated on data
# that was not used to train the models. This provides a
# more realistic evaluation than the in-sample comparisons
# used in the previous lab.
