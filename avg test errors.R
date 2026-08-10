library(ISLR2)
library(MASS)
library(e1071)

data("Default")

set.seed(123)

log_errors <- numeric(100)
lda_errors <- numeric(100)
nb_errors <- numeric(100)

for (i in 1:100) {
  
  test_index <- sample(1:nrow(Default), size = 0.2 * nrow(Default))
  
  train_data <- Default[-test_index, ]
  test_data <- Default[test_index, ]
  
  log_model <- glm(
    default ~ balance + student,
    data = train_data,
    family = binomial
  )
  
  log_prob <- predict(log_model, test_data, type = "response")
  log_pred <- ifelse(log_prob > 0.5, "Yes", "No")
  log_errors[i] <- mean(log_pred != test_data$default)
  
  lda_model <- lda(
    default ~ balance + student,
    data = train_data
  )
  
  lda_pred <- predict(lda_model, test_data)$class
  lda_errors[i] <- mean(lda_pred != test_data$default)
  
  nb_model <- naiveBayes(
    default ~ balance + student,
    data = train_data
  )
  
  nb_pred <- predict(nb_model, test_data)
  nb_errors[i] <- mean(nb_pred != test_data$default)
}

mean(log_errors)
mean(lda_errors)
mean(nb_errors)

