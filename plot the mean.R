library(ISLR2)
data("Default")

mean_balance <- tapply(Default$balance, Default$default, mean)

barplot(
  mean_balance,
  xlab = "Default Status",
  ylab = "Mean Credit Card Balance",
  main = "Mean Balance by Default Status"
)

mean_balance

