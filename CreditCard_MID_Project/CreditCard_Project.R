getwd()

credit_data <- read.csv("CreditCard.csv")

credit_data$rownames <- NULL

dim(credit_data)

head(credit_data)

str(credit_data)

summary(credit_data)

colSums(is.na(credit_data))

set.seed(123)

n <- nrow(credit_data)

credit_data$income[sample(1:n, 50)] <- NA
credit_data$age[sample(1:n, 40)]    <- NA
credit_data$owner[sample(1:n, 40)]  <- NA

colSums(is.na(credit_data))

which(is.na(credit_data$income))

discard_data <- na.omit(credit_data)

nrow(credit_data)
nrow(discard_data)

credit_data$income[is.na(credit_data$income)] <- mean(credit_data$income, na.rm = TRUE)
credit_data$age[is.na(credit_data$age)]       <- mean(credit_data$age, na.rm = TRUE)

get_mode <- function(x) {
  values <- unique(x[!is.na(x)])
  counts <- tabulate(match(x, values))
  return(values[which.max(counts)])
}

credit_data$owner[is.na(credit_data$owner)] <- get_mode(credit_data$owner)

colSums(is.na(credit_data))

credit_data$income[sample(1:n, 15)]  <- 999
credit_data$reports[sample(1:n, 10)] <- 99

credit_data$owner[sample(1:n, 15)]   <- "yse"
credit_data$owner[sample(1:n, 10)]   <- "NO "
credit_data$selfemp[sample(1:n, 12)] <- "N0"
credit_data$selfemp[sample(1:n, 8)]  <- "Yes"

table(credit_data$owner)
table(credit_data$selfemp)

summary(credit_data$income)
max(credit_data$reports)

boxplot(credit_data$income, main = "Income with Noise", col = "tomato")

credit_data$owner   <- trimws(tolower(credit_data$owner))
credit_data$selfemp <- trimws(tolower(credit_data$selfemp))

credit_data$owner[credit_data$owner == "yse"]     <- "yes"
credit_data$selfemp[credit_data$selfemp == "n0"]  <- "no"

table(credit_data$owner)
table(credit_data$selfemp)

income_median <- median(credit_data$income[credit_data$income <= 50])
credit_data$income[credit_data$income > 50] <- income_median

reports_median <- median(credit_data$reports[credit_data$reports <= 30])
credit_data$reports[credit_data$reports > 30] <- reports_median

summary(credit_data$income)
max(credit_data$reports)

credit_data$months[sample(1:n, 10)]    <- -12
credit_data$dependents[sample(1:n, 8)] <- -1

sum(credit_data$age < 18)
credit_data$age[credit_data$age < 18]

sum(credit_data$months < 0)
sum(credit_data$dependents < 0)

age_median <- median(credit_data$age[credit_data$age >= 18])
credit_data$age[credit_data$age < 18] <- age_median

months_median <- median(credit_data$months[credit_data$months >= 0])
credit_data$months[credit_data$months < 0] <- months_median

dependents_median <- median(credit_data$dependents[credit_data$dependents >= 0])
credit_data$dependents[credit_data$dependents < 0] <- dependents_median

sum(credit_data$age < 18)
sum(credit_data$months < 0)
sum(credit_data$dependents < 0)

credit_data$card    <- factor(credit_data$card,    levels = c("no", "yes"))
credit_data$owner   <- factor(credit_data$owner,   levels = c("no", "yes"))
credit_data$selfemp <- factor(credit_data$selfemp, levels = c("no", "yes"))
str(credit_data)

normalize <- function(x) {
  return((x - min(x)) / (max(x) - min(x)))
}

credit_data$income_norm <- normalize(credit_data$income)
credit_data$age_norm    <- normalize(credit_data$age)
credit_data$months_norm <- normalize(credit_data$months)

summary(credit_data$income_norm)
summary(credit_data$age_norm)
summary(credit_data$months_norm)

credit_data$expenditure_log <- log(credit_data$expenditure + 1)

hist(credit_data$expenditure, main = "Expenditure (Before Log)",
     xlab = "Expenditure", col = "lightblue")
hist(credit_data$expenditure_log, main = "Expenditure (After Log)",
     xlab = "log(Expenditure + 1)", col = "lightgreen")

boxplot(credit_data$income, main = "Income Boxplot",  col = "orange")
boxplot(credit_data$age,    main = "Age Boxplot",     col = "orange")
boxplot(credit_data$months, main = "Months Boxplot",  col = "orange")
boxplot(credit_data$active, main = "Active Accounts Boxplot", col = "orange")

count_outliers <- function(x) {
  q1  <- quantile(x, 0.25)
  q3  <- quantile(x, 0.75)
  iqr <- q3 - q1
  lower <- q1 - 1.5 * iqr
  upper <- q3 + 1.5 * iqr
  return(sum(x < lower | x > upper))
}

cap_outliers <- function(x) {
  q1  <- quantile(x, 0.25)
  q3  <- quantile(x, 0.75)
  iqr <- q3 - q1
  lower <- q1 - 1.5 * iqr
  upper <- q3 + 1.5 * iqr
  x[x < lower] <- lower
  x[x > upper] <- upper
  return(x)
}

outlier_columns <- c("income", "age", "months", "active")

for (col in outlier_columns) {
  print(paste(col, "- outliers before:", count_outliers(credit_data[[col]])))
  credit_data[[col]] <- cap_outliers(credit_data[[col]])
  print(paste(col, "- outliers after:", count_outliers(credit_data[[col]])))
}

credit_data$income_norm <- normalize(credit_data$income)
credit_data$age_norm    <- normalize(credit_data$age)
credit_data$months_norm <- normalize(credit_data$months)

boxplot(credit_data$income, main = "Income Boxplot (After Capping)", col = "lightgreen")

colSums(is.na(credit_data))
str(credit_data)
summary(credit_data)

mean(credit_data$income)
median(credit_data$income)
get_mode(credit_data$income)
range(credit_data$income)
sd(credit_data$income)
var(credit_data$income)
IQR(credit_data$income)

library(dplyr)

credit_data %>% summarise_if(is.numeric, sd)

sample_n(credit_data, 3)

credit_data %>%
  group_by(card) %>%
  summarise(count        = n(),
            mean_income  = mean(income),
            mean_age     = mean(age),
            mean_reports = mean(reports),
            mean_active  = mean(active))

hist(credit_data$income, main = "Income Distribution",
     xlab = "Income (in $10,000)", col = "skyblue")
hist(credit_data$age, main = "Age Distribution",
     xlab = "Age (years)", col = "skyblue")

barplot(table(credit_data$card), main = "Card Accepted (Class Distribution)",
        col = c("tomato", "seagreen"), xlab = "Card", ylab = "Count")
barplot(table(credit_data$owner), main = "Home Owner Count",
        col = c("gray", "gold"), xlab = "Owns Home", ylab = "Count")

boxplot(income ~ card, data = credit_data,
        main = "Income by Card Status", xlab = "Card", ylab = "Income",
        col = c("tomato", "seagreen"))

plot(credit_data$income, credit_data$expenditure,
     main = "Income vs Expenditure", xlab = "Income", ylab = "Expenditure",
     col = ifelse(credit_data$card == "yes", "seagreen", "tomato"), pch = 19)

pairs(credit_data[, c("income", "age", "months", "active")],
      main = "Scatter Matrix",
      col = ifelse(credit_data$card == "yes", "seagreen", "tomato"))

set.seed(123)

train_rows <- sample(1:nrow(credit_data), 0.8 * nrow(credit_data))

train_data <- credit_data[train_rows, ]
test_data  <- credit_data[-train_rows, ]

nrow(train_data)
nrow(test_data)

prop.table(table(train_data$card))
prop.table(table(test_data$card))

train_data$expenditure     <- NULL
train_data$share           <- NULL
train_data$expenditure_log <- NULL
test_data$expenditure      <- NULL
test_data$share            <- NULL
test_data$expenditure_log  <- NULL

card_number <- ifelse(train_data$card == "yes", 1, 0)

numeric_features <- c("reports", "age", "income", "dependents",
                      "months", "majorcards", "active")

correlations <- cor(train_data[, numeric_features], card_number)
correlations

chisq.test(table(train_data$owner, train_data$card))
chisq.test(table(train_data$selfemp, train_data$card))

card_model <- glm(card ~ reports + age + income + owner + selfemp +
                    dependents + months + majorcards + active,
                  data = train_data, family = "binomial")
summary(card_model)

p_values <- summary(card_model)$coefficients[, 4]
p_values
selected_features <- names(p_values[p_values < 0.05])
selected_features <- selected_features[selected_features != "(Intercept)"]
selected_features

write.csv(credit_data, "CreditCard_updated.csv", row.names = FALSE)

final_model <- glm(card ~ reports + income + owner + dependents +
                     majorcards + active,
                   data = train_data, family = "binomial")

test_probability <- predict(final_model, test_data, type = "response")

test_prediction <- ifelse(test_probability > 0.5, "yes", "no")
test_prediction <- factor(test_prediction, levels = c("no", "yes"))

confusion_matrix <- table(Predicted = test_prediction, Actual = test_data$card)
confusion_matrix

accuracy <- sum(diag(confusion_matrix)) / sum(confusion_matrix)
accuracy

baseline_accuracy <- max(prop.table(table(test_data$card)))
baseline_accuracy
