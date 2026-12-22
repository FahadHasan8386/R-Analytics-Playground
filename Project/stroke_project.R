library(e1071)
library(neuralnet)

setwd("E:/Repository/R-Analytics-Playground/Project")

getwd()

data <- read.csv("healthcare-dataset-stroke-data.csv", na.strings = "N/A")

head(data)
dim(data)
str(data)
summary(data)

colSums(is.na(data))
sum(duplicated(data))
table(data$gender)
table(data$smoking_status)
table(data$stroke)

data$id <- NULL
data <- data[data$gender != "Other", ]

set.seed(123)
train_rows <- sample(1:nrow(data), 0.7 * nrow(data))
bmi_median <- median(data$bmi[train_rows], na.rm = TRUE)
bmi_median
data$bmi[is.na(data$bmi)] <- bmi_median

data$stroke <- ifelse(data$stroke == 1, "Yes", "No")
data$hypertension <- ifelse(data$hypertension == 1, "Yes", "No")
data$heart_disease <- ifelse(data$heart_disease == 1, "Yes", "No")

dim(data)
colSums(is.na(data))
write.csv(data, "stroke_data_cleaned.csv", row.names = FALSE)

data$gender <- as.factor(data$gender)
data$hypertension <- as.factor(data$hypertension)
data$heart_disease <- as.factor(data$heart_disease)
data$ever_married <- as.factor(data$ever_married)
data$work_type <- as.factor(data$work_type)
data$Residence_type <- as.factor(data$Residence_type)
data$smoking_status <- as.factor(data$smoking_status)
data$stroke <- as.factor(data$stroke)

str(data)
summary(data)

mean(data$age)
median(data$age)
sd(data$age)
aggregate(cbind(age, avg_glucose_level, bmi) ~ stroke, data = data, FUN = mean)
cor(data[, c("age", "avg_glucose_level", "bmi")])

barplot(table(data$stroke), main = "Stroke Cases", xlab = "Stroke", ylab = "Number of People", col = c("skyblue", "tomato"))

hist(data$age, main = "Age of People", xlab = "Age", col = "skyblue")
hist(data$avg_glucose_level, main = "Average Glucose Level", xlab = "Glucose Level", col = "skyblue")
hist(data$bmi, main = "Body Mass Index", xlab = "BMI", col = "skyblue")

boxplot(age ~ stroke, data = data, main = "Age and Stroke", xlab = "Stroke", ylab = "Age", col = c("skyblue", "tomato"))
boxplot(avg_glucose_level ~ stroke, data = data, main = "Glucose and Stroke", xlab = "Stroke", ylab = "Glucose Level", col = c("skyblue", "tomato"))
boxplot(bmi ~ stroke, data = data, main = "BMI and Stroke", xlab = "Stroke", ylab = "BMI", col = c("skyblue", "tomato"))

hypertension_rate <- prop.table(table(data$hypertension, data$stroke), 1) * 100
heart_rate <- prop.table(table(data$heart_disease, data$stroke), 1) * 100
smoking_rate <- prop.table(table(data$smoking_status, data$stroke), 1) * 100

hypertension_rate
heart_rate
smoking_rate

barplot(hypertension_rate[, "Yes"], main = "Stroke Rate by Hypertension", xlab = "Hypertension", ylab = "Stroke Rate (%)", col = "tomato")
barplot(heart_rate[, "Yes"], main = "Stroke Rate by Heart Disease", xlab = "Heart Disease", ylab = "Stroke Rate (%)", col = "tomato")
barplot(smoking_rate[, "Yes"], main = "Stroke Rate by Smoking", xlab = "Smoking Status", ylab = "Stroke Rate (%)", col = "tomato")

train <- data[train_rows, ]
test <- data[-train_rows, ]

table(train$stroke)
table(test$stroke)

age_min <- min(train$age)
age_max <- max(train$age)
glucose_min <- min(train$avg_glucose_level)
glucose_max <- max(train$avg_glucose_level)
bmi_min <- min(train$bmi)
bmi_max <- max(train$bmi)

train$age <- (train$age - age_min) / (age_max - age_min)
test$age <- (test$age - age_min) / (age_max - age_min)
train$avg_glucose_level <- (train$avg_glucose_level - glucose_min) / (glucose_max - glucose_min)
test$avg_glucose_level <- (test$avg_glucose_level - glucose_min) / (glucose_max - glucose_min)
train$bmi <- (train$bmi - bmi_min) / (bmi_max - bmi_min)
test$bmi <- (test$bmi - bmi_min) / (bmi_max - bmi_min)

train_no <- train[train$stroke == "No", ]
train_yes <- train[train$stroke == "Yes", ]
extra_rows <- sample(1:nrow(train_yes), nrow(train_no), replace = TRUE)
train_yes_more <- train_yes[extra_rows, ]
train_balanced <- rbind(train_no, train_yes_more)

table(train_balanced$stroke)

check_model <- function(actual, predicted) {
  result <- table(Actual = actual, Predicted = predicted)
  print(result)
  TP <- result["Yes", "Yes"]
  TN <- result["No", "No"]
  FP <- result["No", "Yes"]
  FN <- result["Yes", "No"]
  accuracy <- (TP + TN) / (TP + TN + FP + FN)
  precision <- TP / (TP + FP)
  recall <- TP / (TP + FN)
  specificity <- TN / (TN + FP)
  f1 <- 2 * precision * recall / (precision + recall)
  scores <- c(Accuracy = accuracy, Precision = precision, Recall = recall, Specificity = specificity, F1 = f1)
  return(round(scores, 3))
}

log_model <- glm(stroke ~ ., data = train_balanced, family = binomial)
summary(log_model)
log_prob <- predict(log_model, test, type = "response")
log_pred <- ifelse(log_prob > 0.5, "Yes", "No")
log_pred <- factor(log_pred, levels = c("No", "Yes"))
log_scores <- check_model(test$stroke, log_pred)
log_scores

nb_model <- naiveBayes(stroke ~ ., data = train_balanced, laplace = 1)
nb_model
nb_pred <- predict(nb_model, test)
nb_scores <- check_model(test$stroke, nb_pred)
nb_scores

train_x <- model.matrix(stroke ~ ., data = train_balanced)[, -1]
test_x <- model.matrix(stroke ~ ., data = test)[, -1]
colnames(train_x) <- make.names(colnames(train_x))
colnames(test_x) <- make.names(colnames(test_x))
train_nn <- data.frame(train_x)
test_nn <- data.frame(test_x)
train_nn$stroke <- ifelse(train_balanced$stroke == "Yes", 1, 0)

set.seed(123)
nn_model <- neuralnet(stroke ~ ., data = train_nn, hidden = 3, linear.output = FALSE, threshold = 0.5, stepmax = 100000)
plot(nn_model, rep = "best")
nn_prob <- predict(nn_model, test_nn)
nn_pred <- ifelse(nn_prob[, 1] > 0.5, "Yes", "No")
nn_pred <- factor(nn_pred, levels = c("No", "Yes"))
nn_scores <- check_model(test$stroke, nn_pred)
nn_scores

all_scores <- rbind(log_scores, nb_scores, nn_scores)
rownames(all_scores) <- c("Logistic Regression", "Naive Bayes", "Neural Network")
all_scores

barplot(all_scores, beside = TRUE, main = "Model Comparison", ylab = "Score", ylim = c(0, 1), col = c("skyblue", "orange", "tomato"), legend.text = TRUE, args.legend = list(x = "top", horiz = TRUE, bty = "n", cex = 0.8))
