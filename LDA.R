library(ISLR2)
library(MASS)
data("Default")

lda_model <- lda(
  default ~ balance + student,
  data = Default
)

lda_model
