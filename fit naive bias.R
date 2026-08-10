library(ISLR2)
library(e1071)
data("Default")

nb_model <- naiveBayes(
  default ~ balance + student,
  data = Default
)

nb_model
