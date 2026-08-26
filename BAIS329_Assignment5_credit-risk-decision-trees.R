# Credit Risk Modeling — Decision Trees
# BAIS 329 Data Mining, Assignment 5
# Portfolio adaptation of my submitted coursework.
# Academic context: the instructor provided the GermanCredit dataset, starter R Markdown,
# required train/test evaluation tasks, and specified the cost-sensitive comparison
# (false-positive cost 2, false-negative cost 1). The implementation and interpretation
# code below is adapted from my submitted assignment.

# Course-provided dataset/setup (labeled here so it is not presented as original work)
library(caret)
library(rpart)
library(rpart.plot)
library(ROCR)
data(GermanCredit)
GermanCredit$Class <- as.numeric(GermanCredit$Class == "Good")
GermanCredit <- GermanCredit[,-c(14,19,27,30,35,40,44,45,48,52,55,58,62)]

# My analysis implementation
#This is an optional code that drop variables that provide no information in the data
GermanCredit = GermanCredit[,-c(14,19,27,30,35,40,44,45,48,52,55,58,62)]

set.seed(2025)

train_index <- createDataPartition(GermanCredit$Class,
p = 0.7,   # 70% training
list = FALSE)

train_data <- GermanCredit[train_index, ]
test_data  <- GermanCredit[-train_index, ]

dim(train_data)
dim(test_data)

# Save numeric 0/1 versions for evaluation BEFORE we change Class to factor

actual_train <- ifelse(train_data$Class, 1, 0)
actual_test  <- ifelse(test_data$Class, 1, 0)

# Now convert Class to factor for rpart (classification)

train_data$Class <- factor(
ifelse(train_data$Class, "Good", "Bad"),
levels = c("Bad", "Good")
)

test_data$Class <- factor(
ifelse(test_data$Class, "Good", "Bad"),
levels = c("Bad", "Good")
)


tree_unweighted <- rpart(
Class ~ .,
data   = train_data,
method = "class"
)

rpart.plot(
tree_unweighted,
type = 2,
extra = 104,
fallen.leaves = TRUE,
main = "Unweighted Classification Tree"
)

summary(tree_unweighted)



# Predicted probabilities for "Good" on training set

train_prob_unw <- predict(
tree_unweighted,
newdata = train_data,
type   = "prob"
)[, "Good"]

summary(train_prob_unw)

# Predicted class labels ("Good"/"Bad")

train_pred_class_unw <- predict(
tree_unweighted,
newdata = train_data,
type   = "class"
)

# Convert to 0/1 to compare with actual_train (1 = Good, 0 = Bad)

train_pred_unw <- ifelse(train_pred_class_unw == "Good", 1, 0)
head(train_pred_unw)


confusion_train_unw <- table(
Predicted = train_pred_unw,
Actual    = actual_train
)
confusion_train_unw

FP_train_unw <- sum(actual_train == 0 & train_pred_unw == 1)
FN_train_unw <- sum(actual_train == 1 & train_pred_unw == 0)
MR_train_unw <- (FP_train_unw + FN_train_unw) / length(actual_train)
MR_train_unw


# Predicted probabilities for "Good" on test set

test_prob_unw <- predict(
tree_unweighted,
newdata = test_data,
type   = "prob"
)[, "Good"]

summary(test_prob_unw)

# Predicted classes on test set

test_pred_class_unw <- predict(
tree_unweighted,
newdata = test_data,
type   = "class"
)

test_pred_unw <- ifelse(test_pred_class_unw == "Good", 1, 0)
head(test_pred_unw)


confusion_test_unw <- table(
Predicted = test_pred_unw,
Actual    = actual_test
)
confusion_test_unw

FP_test_unw <- sum(actual_test == 0 & test_pred_unw == 1)
FN_test_unw <- sum(actual_test == 1 & test_pred_unw == 0)
MR_test_unw <- (FP_test_unw + FN_test_unw) / length(actual_test)
MR_test_unw


cost_matrix <- matrix(
c(0, 2,   # true Bad: predict Bad (0), Good (2)
1, 0),  # true Good: predict Bad (1), Good (0)
nrow = 2,
byrow = TRUE,
dimnames = list(
c("Bad", "Good"),   # true class
c("Bad", "Good")    # predicted class
)
)

cost_matrix

tree_weighted <- rpart(
Class ~ .,
data   = train_data,
method = "class",
parms  = list(loss = cost_matrix)
)

rpart.plot(
tree_weighted,
type = 2,
extra = 104,
fallen.leaves = TRUE,
main = "Weighted Classification Tree (FP cost = 2, FN cost = 1)"
)

summary(tree_weighted)


# Probabilities for "Good" on training set (weighted tree)

train_prob_w <- predict(
tree_weighted,
newdata = train_data,
type   = "prob"
)[, "Good"]

summary(train_prob_w)

# Predicted classes

train_pred_class_w <- predict(
tree_weighted,
newdata = train_data,
type   = "class"
)

train_pred_w <- ifelse(train_pred_class_w == "Good", 1, 0)
head(train_pred_w)


confusion_train_w <- table(
Predicted = train_pred_w,
Actual    = actual_train
)
confusion_train_w

FP_train_w <- sum(actual_train == 0 & train_pred_w == 1)
FN_train_w <- sum(actual_train == 1 & train_pred_w == 0)
MR_train_w <- (FP_train_w + FN_train_w) / length(actual_train)
MR_train_w


pred_train_w <- prediction(train_prob_w, actual_train)
perf_train_w <- performance(pred_train_w, "tpr", "fpr")

plot(perf_train_w,
col = "blue",
lwd = 2,
main = "ROC Curve - Weighted Tree (Training Set)")

auc_train_w <- performance(pred_train_w, "auc")@y.values[[1]]
auc_train_w


test_prob_w <- predict(
tree_weighted,
newdata = test_data,
type   = "prob"
)[, "Good"]

summary(test_prob_w)

test_pred_class_w <- predict(
tree_weighted,
newdata = test_data,
type   = "class"
)

test_pred_w <- ifelse(test_pred_class_w == "Good", 1, 0)
head(test_pred_w)


confusion_test_w <- table(
Predicted = test_pred_w,
Actual    = actual_test
)
confusion_test_w

FP_test_w <- sum(actual_test == 0 & test_pred_w == 1)
FN_test_w <- sum(actual_test == 1 & test_pred_w == 0)
MR_test_w <- (FP_test_w + FN_test_w) / length(actual_test)
MR_test_w


pred_test_w <- prediction(test_prob_w, actual_test)
perf_test_w <- performance(pred_test_w, "tpr", "fpr")

plot(perf_test_w,
col = "red",
lwd = 2,
main = "ROC Curve - Weighted Tree (Test Set)")

auc_test_w <- performance(pred_test_w, "auc")@y.values[[1]]
auc_test_w

