library(ISLR2)
data("Default")

Default$default_num <- ifelse(Default$default == "Yes", 1, 0)

pairs(
  Default[, c("balance", "income", "default_num")],
  main = "Scatterplot Matrix of Default Variables"
)
