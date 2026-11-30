# Data source: Kaggle Heart Disease Dataset, johnsmith88
# https://www.kaggle.com/datasets/johnsmith88/heart-disease-dataset
# Underlying dataset: Janosi, Steinbrunn, Pfisterer, and Detrano (1989),
# UCI Heart Disease, https://doi.org/10.24432/C52P4X (CC BY 4.0).

target_codes <- c("0", "1")
target_labels <- c("No_Disease", "Disease")

heart_original <- read.csv(
  "heart_original.csv",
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

write.csv(heart_cleaned, "heart_cleaned.csv", row.names = FALSE, na = "")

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
