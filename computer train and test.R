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

log_train_prob <- predict(log_model, train_data, type = "response")
log_test_prob <- predict(log_model, test_data, type = "response")

log_train_pred <- ifelse(log_train_prob > 0.5, "Yes", "No")
log_test_pred <- ifelse(log_test_prob > 0.5, "Yes", "No")

log_train_error <- mean(log_train_pred != train_data$default)
log_test_error <- mean(log_test_pred != test_data$default)

lda_model <- lda(
  default ~ balance + student,
  data = train_data
)

lda_train_pred <- predict(lda_model, train_data)$class
lda_test_pred <- predict(lda_model, test_data)$class

lda_train_error <- mean(lda_train_pred != train_data$default)
lda_test_error <- mean(lda_test_pred != test_data$default)

nb_model <- naiveBayes(
  default ~ balance + student,
  data = train_data
)

nb_train_pred <- predict(nb_model, train_data)
nb_test_pred <- predict(nb_model, test_data)

nb_train_error <- mean(nb_train_pred != train_data$default)
nb_test_error <- mean(nb_test_pred != test_data$default)

log_train_error
log_test_error

lda_train_error
lda_test_error

nb_train_error
nb_test_error
