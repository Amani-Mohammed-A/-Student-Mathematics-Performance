# ==========================================================
# Student Mathematics Performance Analysis
# ==========================================================

# ----------------------------------------------------------
# 0. Setup
# ----------------------------------------------------------
# Install once if needed:
#install.packages(c("tidymodels", "ggplot2", "car", "kernlab"))
library(kernlab)

# ----------------------------------------------------------
# 1. Load Data
# ----------------------------------------------------------
list.files("data")

student <- read.csv("data/student-mat.csv", sep = ";", header = TRUE)

# ----------------------------------------------------------
# 2. Initial Inspection
# ----------------------------------------------------------
dim(student)
head(student)
colnames(student)
str(student)
summary(student)

# Missing values and duplicated rows
colSums(is.na(student))
sum(duplicated(student))

# Variable names and data types only
data.frame(
  Variable  = names(student),
  Data_Type = sapply(student, class),
  row.names = NULL
)

# ----------------------------------------------------------
# 3. Select Variables
# ----------------------------------------------------------
student_selected <- student[, c(
  "G1", "G2", "studytime", "failures", "absences",
  "age", "Medu", "Fedu", "schoolsup", "paid", "G3"
)]

dim(student_selected)
head(student_selected)

# ----------------------------------------------------------
# 4. Convert Variable Types
# ----------------------------------------------------------
# Categorical variables
student_selected$schoolsup <- factor(student_selected$schoolsup, levels = c("no", "yes"))
student_selected$paid      <- factor(student_selected$paid,      levels = c("no", "yes"))

# Ordinal variables
student_selected$studytime <- ordered(student_selected$studytime, levels = 1:4)
student_selected$Medu      <- ordered(student_selected$Medu,      levels = 0:4)
student_selected$Fedu      <- ordered(student_selected$Fedu,      levels = 0:4)

str(student_selected)

# ----------------------------------------------------------
# 5. Validate Values
# ----------------------------------------------------------
summary(student_selected[, c("G1", "G2", "G3")])

range(student_selected$age)
range(student_selected$absences)

table(student_selected$studytime)
table(student_selected$failures)
table(student_selected$Medu)
table(student_selected$Fedu)

# Grades outside the valid 0-20 range (all should be 0)
sum(student_selected$G1 < 0 | student_selected$G1 > 20)
sum(student_selected$G2 < 0 | student_selected$G2 > 20)
sum(student_selected$G3 < 0 | student_selected$G3 > 20)
sum(student_selected$age < 15 | student_selected$age > 22)
sum(student_selected$studytime < 1 | student_selected$studytime > 4)
sum(student_selected$failures < 0 | student_selected$failures > 3)
sum(student_selected$absences < 0)
sum(student_selected$Medu < 0 | student_selected$Medu > 4)
sum(student_selected$Fedu < 0 | student_selected$Fedu > 4)

# ----------------------------------------------------------
# 6. Create and Save Cleaned Dataset
# ----------------------------------------------------------
student_clean <- student_selected

dim(student_clean)
colSums(is.na(student_clean))
sum(duplicated(student_clean))

dir.create("Results", showWarnings = FALSE)

write.csv(student_clean, "Results/student_clean.csv", row.names = FALSE)
file.exists("Results/student_clean.csv")

# ----------------------------------------------------------
# 7. Reshape Grades (Wide to Long)
# ----------------------------------------------------------
library(tidyr)
student_grades_long <- student_clean %>%
  pivot_longer(
    cols = c(G1, G2, G3),
    names_to = "Period",
    values_to = "Grade"
  )

head(student_grades_long)
dim(student_grades_long)
table(student_grades_long$Period)

write.csv(student_grades_long, "Results/student_grades_long.csv", row.names = FALSE)
file.exists("Results/student_grades_long.csv")

list.files("Results")


# ----------------------------------------------------------
# 8. Exploratory Data Analysis
# ----------------------------------------------------------
library(ggplot2)
summary(student_clean[, c("G1", "G2", "G3", "age", "failures", "absences")])

# Histogram of final grades
ggplot(student_clean, aes(x = G3)) +
  geom_histogram(binwidth = 1, fill = "steelblue", color = "black") +
  labs(
    title = "Distribution of Final Mathematics Grades (G3)",
    x = "Final Grade (G3)",
    y = "Number of Students"
  ) +
  theme_minimal()

# Boxplot of final grades
ggplot(student_clean, aes(y = G3)) +
  geom_boxplot(fill = "lightblue", color = "black") +
  labs(
    title = "Boxplot of Final Mathematics Grades (G3)",
    y = "Final Grade (G3)"
  ) +
  theme_minimal()

# Grades across the three periods
ggplot(student_grades_long, aes(x = Period, y = Grade, fill = Period)) +
  geom_boxplot() +
  labs(
    title = "Comparison of Mathematics Grades Across Periods",
    x = "Academic Period",
    y = "Mathematics Grade"
  ) +
  theme_minimal()

# Relationship between G2 and G3
ggplot(student_clean, aes(x = G2, y = G3)) +
  geom_point(color = "steelblue", alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(
    title = "Relationship Between Second-Period and Final Grades",
    x = "Second-Period Grade (G2)",
    y = "Final Grade (G3)"
  ) +
  theme_minimal()
# Relationship between G1 and G3
ggplot(student_clean, aes(x = G1, y = G3)) +
  geom_point(color = "steelblue", alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(
    title = "Relationship Between First-Period and Final Grades",
    x = "First-Period Grade (G1)",
    y = "Final Grade (G3)"
  ) +
  theme_minimal()

# Distribution of Extra Educational Support (Schoolsup)

ggplot(student_clean, aes(x = schoolsup)) +
  geom_bar(fill = "steelblue") +
  labs(
    title = "Distribution of Extra Educational Support",
    x = "Extra Educational Support",
    y = "Number of Students"
  ) +
  theme_minimal()


# Distribution of Extra Paid Classes (Paid)

ggplot(student_clean, aes(x = paid)) +
  geom_bar(fill = "steelblue") +
  labs(
    title = "Distribution of Extra Paid Classes",
    x = "Extra Paid Classes",
    y = "Number of Students"
  ) +
  theme_minimal()
# Distribution of Study Time (Studytime)

ggplot(student_clean, aes(x = studytime)) +
  geom_bar(fill = "steelblue") +
  labs(
    title = "Distribution of Study Time",
    x = "Study Time",
    y = "Number of Students"
  ) +
  theme_minimal()
# Distribution of Mother's Education Level (Medu)
ggplot(student_clean, aes(x = Medu)) +
  geom_bar(fill = "steelblue") +
  labs(
    title = "Distribution of Mother's Education",
    x = "Mother's Education Level",
    y = "Number of Students"
  ) +
  theme_minimal()
# Distribution of Fathers's Education Level (Fedu)
ggplot(student_clean, aes(x = Fedu)) +
  geom_bar(fill = "steelblue") +
  labs(
    title = "Distribution of Father's Education",
    x = "Father's Education Level",
    y = "Number of Students"
  ) +
  theme_minimal()


# Descriptive Statistics for Numerical Variables

numerical_summary <- data.frame(
  Variable = c("Age", "Absences", "Failures"),
  Mean = c(
    mean(student_clean$age),
    mean(student_clean$absences),
    mean(student_clean$failures)
  ),
  Median = c(
    median(student_clean$age),
    median(student_clean$absences),
    median(student_clean$failures)
  ),
  SD = c(
    sd(student_clean$age),
    sd(student_clean$absences),
    sd(student_clean$failures)
  ),
  Minimum = c(
    min(student_clean$age),
    min(student_clean$absences),
    min(student_clean$failures)
  ),
  Maximum = c(
    max(student_clean$age),
    max(student_clean$absences),
    max(student_clean$failures)
  )
)

numerical_summary[, -1] <- round(numerical_summary[, -1], 2)

# Frequency and Percentage Distribution

ordinal_categorical_vars <- c(
  "studytime", "Medu", "Fedu", "schoolsup", "paid"
)

for (var in ordinal_categorical_vars) {
  
  cat("\n-------------------------\n")
  cat("Variable:", var, "\n")
  cat("-------------------------\n")
  
  freq <- table(student_clean[[var]])
  
  result <- data.frame(
    Category = names(freq),
    Frequency = as.vector(freq),
    Percentage = round(
      as.vector(prop.table(freq) * 100), 2
    )
  )
  
  print(result)
}

table(student_clean$age)
table(student_clean$absences)
table(student_clean$failures)



# ----------------------------------------------------------
# 9. Correlation Analysis
# ----------------------------------------------------------

# 9.1 Pearson Correlation for Numerical Variables
cor.test(student_clean$G1, student_clean$G3, method = "pearson")
cor.test(student_clean$G2, student_clean$G3, method = "pearson")
cor.test(student_clean$G1, student_clean$G2, method = "pearson")
cor.test(student_clean$age, student_clean$G3, method = "pearson")
cor.test(student_clean$absences, student_clean$G3, method = "pearson")
cor.test(student_clean$failures, student_clean$G3, method = "pearson")


# 9.2 Spearman Correlation for Ordinal Variables
cor.test(as.numeric(student_clean$studytime),
         student_clean$G3, method = "spearman", exact = FALSE)

cor.test(as.numeric(student_clean$Medu),
         student_clean$G3, method = "spearman", exact = FALSE)

cor.test(as.numeric(student_clean$Fedu),
         student_clean$G3, method = "spearman", exact = FALSE)


# Statistical comparison between groups
t.test(G3 ~ schoolsup, data = student_clean)
t.test(G3 ~ paid, data = student_clean)




# ----------------------------------------------------------
# 10. Multicollinearity (VIF)
# ----------------------------------------------------------
library(car)
vif_model <- lm(G3 ~ G1 + G2, data = student_clean)
vif(vif_model)

vif_full_model <- lm(
  G3 ~ G1 + G2 + studytime + failures + absences +
    age + Medu + Fedu + schoolsup + paid,
  data = student_clean
)
vif(vif_full_model)

# ----------------------------------------------------------
# 11. Statistical Analysis: Multiple Linear Regression
# ----------------------------------------------------------
stat_model <- lm(
  G3 ~ G1 + G2 + studytime + failures + absences +
    age + Medu + Fedu + schoolsup + paid,
  data = student_clean
)

summary(stat_model)

# Diagnostic plots
par(mfrow = c(1, 1))
plot(stat_model, which = 1)  # Residuals vs Fitted
plot(stat_model, which = 2)  # Normal Q-Q
plot(stat_model, which = 3)  # Scale-Location
plot(stat_model, which = 5)  # Residuals vs Leverage

# ----------------------------------------------------------
# 12. Machine Learning
# ----------------------------------------------------------
library(tidymodels)
# 12.1 Train/Test Split and Cross-Validation Folds
set.seed(123)
student_split <- initial_split(student_clean, prop = 0.80, strata = G3)
student_train <- training(student_split)
student_test  <- testing(student_split)

dim(student_train)
dim(student_test)

set.seed(123)
student_folds <- vfold_cv(student_train, v = 5, strata = G3)
student_folds

# 12.2 Preprocessing Recipe
student_recipe <- recipe(G3 ~ ., data = student_train) %>%
  step_mutate(
    studytime = as.numeric(studytime),
    Medu      = as.numeric(Medu),
    Fedu      = as.numeric(Fedu)
  ) %>%
  step_dummy(all_nominal_predictors()) %>%
  step_normalize(all_numeric_predictors())

# Shared metrics
reg_metrics <- metric_set(rmse, mae, rsq)

# ----------------------------------------------------------
# 12.3 Linear Regression
# ----------------------------------------------------------
linear_model <- linear_reg() %>%
  set_engine("lm") %>%
  set_mode("regression")

linear_workflow <- workflow() %>%
  add_recipe(student_recipe) %>%
  add_model(linear_model)

set.seed(123)
linear_cv_results <- fit_resamples(
  linear_workflow,
  resamples = student_folds,
  metrics   = reg_metrics,
  control   = control_resamples(save_pred = TRUE)
)

collect_metrics(linear_cv_results)
collect_notes(linear_cv_results)

# ----------------------------------------------------------
# 12.4 Support Vector Regression (RBF Kernel)
# ----------------------------------------------------------
svr_model <- svm_rbf(
  cost      = tune(),
  rbf_sigma = tune()
) %>%
  set_engine("kernlab") %>%
  set_mode("regression")

svr_workflow <- workflow() %>%
  add_recipe(student_recipe) %>%
  add_model(svr_model)

svr_grid <- grid_regular(
  cost(range = c(-2, 3)),
  rbf_sigma(range = c(-4, 0)),
  levels = 4
)
svr_grid

set.seed(123)
svr_tuning_results <- tune_grid(
  svr_workflow,
  resamples = student_folds,
  grid      = svr_grid,
  metrics   = reg_metrics,
  control   = control_grid(save_pred = TRUE)
)

collect_metrics(svr_tuning_results)
collect_notes(svr_tuning_results)

show_best(svr_tuning_results, metric = "rmse", n = 5)

best_svr <- select_best(svr_tuning_results, metric = "rmse")
best_svr

final_svr_workflow <- finalize_workflow(svr_workflow, best_svr)

# ----------------------------------------------------------
# 12.5 Final Evaluation on the Test Set
# ----------------------------------------------------------
linear_final <- last_fit(linear_workflow, split = student_split, metrics = reg_metrics)
collect_metrics(linear_final)

svr_final <- last_fit(final_svr_workflow, split = student_split, metrics = reg_metrics)
collect_metrics(svr_final)

# ----------------------------------------------------------
# 12.6 Comparing Actual and Predicted Grades
# ----------------------------------------------------------

# Extract predictions from Linear Regression
linear_predictions <- collect_predictions(linear_final)

# Extract predictions from SVR
svr_predictions <- collect_predictions(svr_final)

# Compare actual and predicted grades
prediction_comparison <- data.frame(
  Actual_G3 = linear_predictions$G3,
  Linear_Regression_Prediction = linear_predictions$.pred,
  SVR_Prediction = svr_predictions$.pred
)
# ----------------------------------------------------------
# 12.7 Evaluating Prediction Accuracy
# ----------------------------------------------------------
# Step 1: Calculate prediction errors
prediction_comparison$Linear_Error <- abs(
  prediction_comparison$Actual_G3 -
    prediction_comparison$Linear_Regression_Prediction
)

prediction_comparison$SVR_Error <- abs(
  prediction_comparison$Actual_G3 -
    prediction_comparison$SVR_Prediction
)

# Step 2: Compare model performance
library(dplyr)

prediction_comparison %>%
  summarise(
    Linear_MAE = mean(Linear_Error),
    SVR_MAE = mean(SVR_Error),
    Linear_Within_1 = sum(Linear_Error <= 1),
    SVR_Within_1 = sum(SVR_Error <= 1),
    Total_Students = n()
  )
