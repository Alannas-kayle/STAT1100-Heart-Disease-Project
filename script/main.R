# load packages
library(caret)
library(rpart)
library(rpart.plot)
library(here)

# ------------------------------------------------------
# STEP 1: Load and clean clinical health data
# ------------------------------------------------------

# Data source: Kaggle Heart Disease Dataset, johnsmith88
# https://www.kaggle.com/datasets/johnsmith88/heart-disease-dataset
# Underlying dataset: Janosi, Steinbrunn, Pfisterer, and Detrano (1989),
# UCI Heart Disease, https://doi.org/10.24432/C52P4X (CC BY 4.0).

target_codes <- c("0", "1")
target_labels <- c("No_Disease", "Disease")

heart_original <- read.csv(
  here("data","heart_original.csv"),
  check.names = FALSE,
  na.strings = c("", "NA")
)

if (sum(names(heart_original) == "target") != 1L) {
  stop("Expected exactly one target column.")
}

str(heart_original)

observed_codes <- na.omit(heart_original$target)
if (any(!observed_codes %in% target_codes)) {
  stop("The target column must contain only 0, 1, or missing values.")
}

heart_cleaned <- heart_original |>
  dplyr::distinct() |>
  dplyr::mutate(target = factor(target, levels = target_codes, labels = target_labels))

write.csv(heart_cleaned, here("output","heart_cleaned.csv"), row.names = FALSE, na = "")

original_target <- factor(
  heart_original$target,
  levels = target_codes,
  labels = target_labels
)

print(rbind(
  Original = c(
    Rows = nrow(heart_original),
    Missing_Values = sum(is.na(heart_original)),
    table(original_target)
  ),
  Cleaned = c(
    Rows = nrow(heart_cleaned),
    Missing_Values = sum(is.na(heart_cleaned)),
    table(heart_cleaned$target)
  )
))
cat("Duplicate rows removed:", nrow(heart_original) - nrow(heart_cleaned), "\n")



# ------------------------------------------------------
# STEP 2: Balanced 80/20 data partitioning
# ------------------------------------------------------

heart_data <- heart_cleaned

set.seed(123)

train_index <- createDataPartition(
  heart_data$target,
  p = 0.80,
  list = FALSE
)

train_data <- heart_data[train_index, ]
test_data <- heart_data[-train_index, ]

# Check dataset sizes
print(nrow(train_data))
print(nrow(test_data))

# Check class counts
print(table(train_data$target))
print(table(test_data$target))

# Export training and test datasets
write.csv(train_data, here("output","train_data.csv"), row.names = FALSE)
write.csv(test_data, here("output","test_data.csv"), row.names = FALSE)



# ------------------------------------------------------
# STEP 3: 10-fold cross validation for tuning CP
# ------------------------------------------------------

cv_settings <- trainControl(
  method="cv",
  number=10
)

set.seed(523)

tuned_tree <- train(
  target ~ .,
  data = train_data,
  method ="rpart",
  trControl = cv_settings,
  tuneLength = 10
)

print(tuned_tree$bestTune)
print(tuned_tree$results)

plot(
  tuned_tree,
  main ="Cross-Validation Accuracy vs. Complexity Parameter(CP)"
)

rpart.plot(
  tuned_tree$finalModel,
  main = "Final Tuned Decision Tree"
)

# ------------------------------------------------------
# STEP 4: Unseen predictions and matrix table evaluation
# ------------------------------------------------------

predictions <- predict(tuned_tree, newdata = test_data)

confusion_table <- table(Actual = test_data$target, Predicted = predictions)
print(confusion_table)


correct_counts <- sum(diag(confusion_table))
total_counts <- sum(confusion_table)
TN <- confusion_table["No_Disease","No_Disease"]
FP <- confusion_table["No_Disease","Disease"]
TP <- confusion_table["Disease","Disease"]
FN <- confusion_table["Disease","No_Disease"]

test_accuracy <- correct_counts/total_counts
test_sensitivity <- TP/(TP+FN)
test_specificity <- TN/(TN+FP)

cat("\nFinal Calculated Test Accuracy Rate:",round(test_accuracy*100, 2), "%\n")
cat("\nFinal Calculated Test Sensitivity Rate:",round(test_sensitivity*100, 2), "%\n")
cat("\nFinal Calculated Test Specificity Rate:",round(test_specificity*100, 2), "%\n")