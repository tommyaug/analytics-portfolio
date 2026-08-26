# Credit Risk Modeling — Logistic Regression
# BAIS 329 Data Mining, Assignment 4
# Portfolio adaptation of my submitted coursework.
# Academic context: the instructor provided the GermanCredit dataset, starter R Markdown,
# the seed requirement, and the modeling/evaluation questions. The analysis code below
# is adapted from the code I wrote to complete those tasks.

# Course-provided dataset/setup (labeled here so it is not presented as original work)
library(caret)
library(ROCR)
data(GermanCredit)
GermanCredit$Class <- GermanCredit$Class == "Good"
GermanCredit <- GermanCredit[,-c(14,19,27,30,35,40,44,45,48,52,55,58,62)]

# My analysis implementation
dim(GermanCredit)


table(GermanCredit$Class)


class_tab <- table(GermanCredit$Class)

barplot(class_tab,
names.arg = c("Bad", "Good"),
main = "Distribution of Credit Class",
xlab = "Class",
ylab = "Count")



set.seed(2025) # set random seed for reproducibility.

train_index <- createDataPartition(GermanCredit$Class,
p = 0.7,   # 70% training
list = FALSE)

train_data <- GermanCredit[train_index, ]
test_data  <- GermanCredit[-train_index, ]

dim(train_data)
dim(test_data)


# Logistic regression with all predictors

logit_model <- glm(Class ~ .,
data = train_data,
family = binomial)

summary(logit_model)



summary(logit_model)$coefficients["InstallmentRatePercentage", ]



beta_install <- coef(logit_model)["InstallmentRatePercentage"]
odds_ratio_install <- exp(beta_install)
odds_ratio_install



train_pred_prob <- predict(logit_model,
newdata = train_data,
type = "response")

summary(train_pred_prob)



cutoff <- 0.5

# Predicted class: 1 = Good, 0 = Bad

train_pred_class <- ifelse(train_pred_prob >= cutoff, 1, 0)

# Actual: convert logical TRUE/FALSE to 1/0

actual_train <- ifelse(train_data$Class, 1, 0)

confusion_train <- table(Predicted = train_pred_class,
Actual    = actual_train)
confusion_train

# Misclassification rate

FP_train <- sum(actual_train == 0 & train_pred_class == 1)
FN_train <- sum(actual_train == 1 & train_pred_class == 0)
MR_train <- (FP_train + FN_train) / length(actual_train)
MR_train




pcut_seq <- seq(0, 1, by = 0.01)
MR_seq <- numeric(length(pcut_seq))

for(i in seq_along(pcut_seq)){
pcut <- pcut_seq[i]
pred_class_i <- ifelse(train_pred_prob >= pcut, 1, 0)
FP_i <- sum(actual_train == 0 & pred_class_i == 1)
FN_i <- sum(actual_train == 1 & pred_class_i == 0)
MR_seq[i] <- (FP_i + FN_i) / length(actual_train)
}

plot(pcut_seq, MR_seq, type = "l",
xlab = "Cut-off probability",
ylab = "Misclassification Rate (MR)",
main = "MR vs Cut-off Probability (Training Set)")

best_cut <- pcut_seq[which.min(MR_seq)]
best_cut
min(MR_seq)



library(ROCR)


pred_train <- prediction(train_pred_prob, actual_train)
perf_train <- performance(pred_train, "tpr", "fpr")

plot(perf_train,
col = "blue",
lwd = 2,
main = "ROC Curve - Training Set")

auc_train <- performance(pred_train, "auc")@y.values[[1]]
auc_train



test_pred_prob <- predict(logit_model,
newdata = test_data,
type = "response")

summary(test_pred_prob)



cutoff <- 0.5

test_pred_class <- ifelse(test_pred_prob >= cutoff, 1, 0)
actual_test <- ifelse(test_data$Class, 1, 0)

confusion_test <- table(Predicted = test_pred_class,
Actual    = actual_test)
confusion_test

FP_test <- sum(actual_test == 0 & test_pred_class == 1)
FN_test <- sum(actual_test == 1 & test_pred_class == 0)
MR_test <- (FP_test + FN_test) / length(actual_test)
MR_test



pred_test <- prediction(test_pred_prob, actual_test)
perf_test <- performance(pred_test, "tpr", "fpr")

plot(perf_test,
col = "red",
lwd = 2,
main = "ROC Curve - Test Set")

auc_test <- performance(pred_test, "auc")@y.values[[1]]
auc_test


