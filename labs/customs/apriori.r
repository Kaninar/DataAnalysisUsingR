if (!requireNamespace("arules", quietly = TRUE)) install.packages("arules")

library(arules)

data <- read.csv("data.csv")

rules <- apriori(data, parameter = list(supp = 0.01, conf = 0.2))
rules <- rules[1:100]
inspect(rules)
summary(rules)
