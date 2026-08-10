library(ISLR2)
library(MASS)
library(e1071)

data("Default")

set.seed(123)

train_index <- sample(
  1:nrow(Default),
  size = 0.8 * nrow(Default)
)

train_data <- Default[train_index, ]
test_data <- Default[-train_index, ]

log_model <- glm(
  default ~ balance + student,
  data = train_data,
  family = binomial
)

log_prob <- predict(log_model, test_data, type = "response")
log_pred <- ifelse(log_prob > 0.5, "Yes", "No")
log_pred <- factor(log_pred, levels = c("No", "Yes"))

lda_model <- lda(
  default ~ balance + student,
  data = train_data
)

lda_pred <- predict(lda_model, test_data)$class

nb_model <- naiveBayes(
  default ~ balance + student,
  data = train_data
)

nb_pred <- predict(nb_model, test_data)

log_cm <- table(
  Predicted = log_pred,
  Actual = test_data$default
)

lda_cm <- table(
  Predicted = lda_pred,
  Actual = test_data$default
)

nb_cm <- table(
  Predicted = nb_pred,
  Actual = test_data$default
)

log_cm
lda_cm
nb_cm

get_metrics <- function(cm) {
  
  TN <- cm["No", "No"]
  FN <- cm["No", "Yes"]
  FP <- cm["Yes", "No"]
  TP <- cm["Yes", "Yes"]
  
  power <- TP / (TP + FN)
  type1 <- FP / (FP + TN)
  type2 <- FN / (TP + FN)
  
  c(
    Power = power,
    Type_I_Error = type1,
    Type_II_Error = type2
  )
}

log_metrics <- get_metrics(log_cm)
lda_metrics <- get_metrics(lda_cm)
nb_metrics <- get_metrics(nb_cm)

results <- rbind(
  Logistic_Regression = log_metrics,
  LDA = lda_metrics,
  Naive_Bayes = nb_metrics
)

results