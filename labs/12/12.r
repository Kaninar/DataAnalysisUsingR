# Загрузить набор данны , содержащийся в файле wine.data по
# следующей ссылке: https://archive.ics.uci.edu/ml/machine-
# learning-databases/wine/
# Используя метод k-NN, определить к какому классу
# относится вино.

wine <- read.csv("./labs/12/wine/wine.data", sep = ",", header = TRUE)
n <- dim(wine)[1]

trainSize <- round(n * 0.9)
set.seed(754)
mixed <- wine[order(runif(n)), ]

trainData <- mixed[1:trainSize, ]
testData <- mixed[(trainSize + 1):n, ]
round(prop.table(table(wine[1])) * 100, digits = 1)

round(prop.table(table(trainData[1])) * 100, digits = 1)
trainLabels <- trainData[, 1]
testLabels <- testData[, 1]

trainData <- trainData[-1]
testData <- testData[-1]


library("class")
prediction <- knn(
    train = trainData,
    test = testData,
    cl = trainLabels,
    k = round(sqrt(trainSize))
)

prediction

library("gmodels")
CrossTable(
    x = testLabels, y = prediction,
    prop.chisq = FALSE
)
