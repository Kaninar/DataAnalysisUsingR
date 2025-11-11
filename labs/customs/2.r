if (!requireNamespace("caret", quietly = TRUE)) install.packages("caret")
if (!requireNamespace("gbm", quietly = TRUE)) install.packages("gbm")
if (!requireNamespace("ggplot2", quietly = TRUE)) install.packages("ggplot2")
if (!requireNamespace("tm", quietly = TRUE)) install.packages("tm")
if (!requireNamespace("SnowballC", quietly = TRUE)) install.packages("SnowballC")
# Load the packages

if (!requireNamespace("textstem", quietly = TRUE)) install.packages("textstem")
if (!requireNamespace("caret", quietly = TRUE)) install.packages("caret")
if (!requireNamespace("ROSE", quietly = TRUE)) install.packages("ROSE")
library(caret)
library(gbm)
library(kernlab)
library(textstem)
library(tm)
library(stats)
install.packages("adabag")
install.packages("caret")
install.packages("e1071")
install.packages("rpart")
install.packages("ggplot2")
install.packages("lattice")
install.packages("foreach")
install.packages("doParallel")
install.packages("iterators")

library(adabag) # для AdaBoost
library(caret) # для разбиения и оценки
library(e1071)

# setwd("./labs/customs")
df <- read.csv("Titanic-Dataset.csv")
df <- df[, c("Survived", "Pclass", "Sex", "Age", "SibSp", "Parch")]
df <- na.omit(df)
df$Survived <- ifelse(df$Survived == 1, "survived", "died")


df$Sex <- as.numeric(factor(df$Sex, levels = c("male", "female"))) - 1
n <- dim(df)[1]
trainSize <- round(n * 0.8)
set.seed(1)
mixed <- df[order(runif(n)), ]
round(prop.table(table(mixed$Survived)) * 100, digits = 1)
trainData <- mixed[1:trainSize, ]

library(ROSE)
set.seed(183)
trainData <- ovun.sample(Survived ~ ., data = trainData, method = "both", p = 0.5)$data
round(prop.table(table(trainData$Survived)) * 100, digits = 1)
testData <- mixed[(trainSize + 1):n, ]
# Строим модель AdaBoost
ada_model <- boosting(
    Survived ~ ., # формула (целевой столбец "type")
    data = trainData,
    boos = TRUE, # включаем адаптивное обновление весов
    mfinal = 50 # количество слабых классификаторов
)
# Предсказания
pred <- predict.boosting(ada_model, newdata = testData)
# Оценка качества
conf_mat <- confusionMatrix(as.factor(pred$class), as.factor(testData$Survived))
print(conf_mat)
