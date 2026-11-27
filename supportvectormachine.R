# install.packages(c("e1071","caTools","caret"))
library(caTools)
library(e1071)
library(caret)

bank_data <- read.csv("Bank_data.csv")
head(bank_data)
tail(bank_data)
dim(bank_data)
View(bank_data)


# q2 a) Remove the unnecessary X column
if ("X" %in% names(bank_data)) {
  bank_data$X <- NULL
}

names(bank_data)

# q2 b) 	Encode y: “no” =0 and “yes” =1 and make it factor

bank_data$y <- ifelse(
  tolower(as.character(bank_data$y)) == "yes",
  1,
  0
)
bank_data$y <- factor(
  bank_data$y,
  levels = c(0, 1)
)
table(bank_data$y)
str(bank_data$y)


#q2 c)	Check missing values

colSums(is.na(bank_data))
sum(is.na(bank_data))
bank_data <- na.omit(bank_data)

sum(is.na(bank_data))

#q3 train/split
set.seed(0)
split <- sample.split(
  bank_data$y,
  SplitRatio = 0.80
)

# Create training dataset
train_data <- subset(
  bank_data,
  split == TRUE
)

# Create testing dataset
test_data <- subset(
  bank_data,
  split == FALSE
)


dim(train_data)

dim(test_data)

cat("Training rows:", nrow(train_data), "\n")
cat("Testing rows:", nrow(test_data), "\n")

#Q4: Scale the data

predictors <- c(
  "interest_rate",
  "credit",
  "march",
  "may",
  "previous",
  "duration"
)

train_mean <- sapply(
  train_data[predictors],
  mean
)

train_sd <- sapply(
  train_data[predictors],
  sd
)

train_sd[is.na(train_sd) | train_sd == 0] <- 1
train_scaled <- as.data.frame(
  scale(
    train_data[predictors],
    center = train_mean,
    scale = train_sd
  )
)

test_scaled <- as.data.frame(
  scale(
    test_data[predictors],
    center = train_mean,
    scale = train_sd
  )
)
train_scaled$y <- train_data$y
test_scaled$y <- test_data$y

head(train_scaled)
head(test_scaled)


#q5 Build the model
set.seed(0)
svm_model <- svm(
  y ~ .,
  data = train_scaled,
  kernel = "linear",
  cost = 1,
  scale = FALSE
)
print(svm_model)
summary(svm_model)

#q6 Evaluate on the test set

svm_predictions <- predict(
  svm_model,
  newdata = test_scaled
)

print(svm_predictions)
print(test_scaled$y)
conf_matrix <- confusionMatrix(
  data = factor(svm_predictions, levels = c("0", "1")),
  reference = factor(test_scaled$y, levels = c("0", "1")),
  positive = "1"
)

print(conf_matrix)

accuracy <- conf_matrix$overall["Accuracy"]
recall <- conf_matrix$byClass["Sensitivity"]
f1 <- conf_matrix$byClass["F1"]
cat("Accuracy:", accuracy, "\n")
cat("Recall:", recall, "\n")
cat("F1-score:", f1, "\n")

#q7 Final test with new data

new_data <- read.csv("Bank_data_testing.csv")

head(new_data)
dim(new_data)
if ("X" %in% names(new_data)) {
  new_data$X <- NULL
}

encode_y <- function(x) {

  values <- tolower(trimws(as.character(x)))

  result <- ifelse(
    values %in% c("yes", "1"), 1,
    ifelse(values %in% c("no", "0"), 0, NA)
  )

  return(factor(result, levels = c(0, 1)))
}

if ("y" %in% names(new_data)) {
  new_data$y <- encode_y(new_data$y)
}

colSums(is.na(new_data))
new_data <- na.omit(new_data)

new_predictors <- new_data[predictors]
new_scaled <- as.data.frame(
  scale(
    new_predictors,
    center = train_mean,
    scale = train_sd
  )
)

if ("y" %in% names(new_data)) {
  new_scaled$y <- new_data$y
}

head(new_scaled)


new_predictions <- predict(
  svm_model,
  newdata = new_scaled[predictors]
)

print(new_predictions)

if ("y" %in% names(new_scaled)) {
  new_conf_matrix <- confusionMatrix(
    data = factor(new_predictions, levels = c("0", "1")),
    reference = factor(new_scaled$y, levels = c("0", "1")),
    positive = "1"
  )
  print(new_conf_matrix)
  new_accuracy <- new_conf_matrix$overall["Accuracy"]

  new_recall <- new_conf_matrix$byClass["Sensitivity"]
  new_f1 <- new_conf_matrix$byClass["F1"]

  cat("New Data Accuracy:", new_accuracy, "\n")
  cat("New Data Recall:", new_recall, "\n")
  cat("New Data F1-score:", new_f1, "\n")

} else {
  cat("The new dataset has no y column.")
  cat(" Predictions were generated, but evaluation is not possible.")
}




#q8 Accouracy without a package

correct_predictions <- sum(
  new_predictions == new_scaled$y
)

total_predictions <- length(new_scaled$y)
base_accuracy <- correct_predictions / total_predictions
cat("Accuracy without package:", base_accuracy, "\n")
cat(
  "Accuracy percentage:",
  round(base_accuracy * 100, 2),
  "%\n"
)