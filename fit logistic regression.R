library(ISLR2)
data("Default")

logistic_model <- glm(
  default ~ balance + student,
  data = Default,
  family = binomial
)

summary(logistic_model)
