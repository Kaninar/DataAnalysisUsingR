# взял с https://www.geeksforgeeks.org/nlp/stemming-with-r-text-analysis/
# Install packages if not already installed
if (!requireNamespace("tm", quietly = TRUE)) install.packages("tm")
if (!requireNamespace("SnowballC", quietly = TRUE)) install.packages("SnowballC")
# Load the packages

if (!requireNamespace("textstem", quietly = TRUE)) install.packages("textstem")
if (!requireNamespace("caret", quietly = TRUE)) install.packages("caret")
if (!requireNamespace("ROSE", quietly = TRUE)) install.packages("ROSE")
# if (!requireNamespace("rminer", quietly = TRUE)) install.packages("rminer")
# library(rminer)
library(textstem)
library(tm)
library(SnowballC)
library(caret)
library(stringr)
library(e1071)
library(rpart)
library(randomForest)
library(ROSE)

df <- read.csv("Reviews10k.csv")


text <- df$Text

corpus <- Corpus(VectorSource(text))
corpus <- tm_map(corpus, content_transformer(tolower)) # Convert to lowercase
corpus <- tm_map(corpus, removePunctuation) # Remove punctuation
corpus <- tm_map(corpus, removeNumbers) # Remove numbers
corpus <- tm_map(corpus, removeWords, stopwords("english")) # Remove common English stopwords
corpus <- tm_map(corpus, stripWhitespace)
corpus <- tm_map(corpus, stemDocument) # todo поменять местами
df$Text <- lemmatize_words(sapply(corpus, as.character))

dtmDataFrame <- DocumentTermMatrix(Corpus(VectorSource(df$Text)))
dtmDataFrame <- removeSparseTerms(dtmDataFrame, 0.95)
dtmDataFrame <- as.data.frame(as.matrix(dtmDataFrame))

dtmDataFrame$Label <- ifelse(df$Score >= 5, "positive", "negative")
dtmDataFrame$Label <- as.factor(dtmDataFrame$Label)


n <- dim(dtmDataFrame)[1]


trainSize <- round(n * 0.8)
set.seed(1)
mixed <- dtmDataFrame[order(runif(n)), ]
round(prop.table(table(mixed$Label)) * 100, digits = 1)
trainData <- mixed[1:trainSize, ]
library(ROSE)
set.seed(183)
trainData <- ovun.sample(Label ~ ., data = trainData, method = "both", p = 0.5)$data
round(prop.table(table(trainData$Label)) * 100, digits = 1)
testData <- mixed[(trainSize + 1):n, ]

#-----------------------------------NB

# nbModel <- naiveBayes(Label ~ ., data = trainData)
# nbPredictions <- predict(nbModel, testData)
# nbCM <- confusionMatrix(nbPredictions, testData$Label)

# nbResults <- data.frame(
#     F1 = nbCM$byClass["F1"],
#     Accuracy = nbCM$overall["Accuracy"],
#     Precision = nbCM$byClass["Precision"],
#     Recall = nbCM$byClass["Recall"]
# )
#-----------------------------------LR

# logitModel <- glm(Label ~ ., data = trainData, family = binomial)
# logitPred <- predict(logitModel, testData, type = "response")
# logitPredictions <- ifelse(logitPred > 0.5, "positive", "negative")
# logitPredictions <- factor(logitPredictions, levels = levels(testData$Label))
# logitCM <- confusionMatrix(logitPredictions, testData$Label)

# logitResults <- data.frame(
#     F1 = logitCM$byClass["F1"],
#     Accuracy = logitCM$overall["Accuracy"],
#     Precision = logitCM$byClass["Precision"],
#     Recall = logitCM$byClass["Recall"]
# )
#-----------------------------------SVM

# svmModel <- svm(Label ~ ., data = trainData, kernel = "linear", probability = TRUE)
# svmPredictions <- predict(svmModel, testData)
# svmCM <- confusionMatrix(svmPredictions, testData$Label)
# svmResults <- data.frame(
#     F1 = svmCM$byClass["F1"],
#     Accuracy = svmCM$overall["Accuracy"],
#     Precision = svmCM$byClass["Precision"],
#     Recall = svmCM$byClass["Recall"]
# )
#-----------------------------------DT

# dtModel <- rpart(Label ~ ., data = trainData, method = "class")
# dtPredictions <- predict(dtModel, testData, type = "class")
# dtCM <- confusionMatrix(dtPredictions, testData$Label)
# dtResults <- data.frame(
#     F1 = dtCM$byClass["F1"],
#     Accuracy = dtCM$overall["Accuracy"],
#     Precision = dtCM$byClass["Precision"],
#     Recall = dtCM$byClass["Recall"]
# )
#-----------------------------------RF

# rfModel <- randomForest(Label ~ ., data = trainData, ntree = 100, importance = TRUE)
# rfPredictions <- predict(rfModel, testData)
# rfCM <- confusionMatrix(rfPredictions, testData$Label)
# rfResults <- data.frame(
#     F1 = rfCM$byClass["F1"],
#     Accuracy = rfCM$overall["Accuracy"],
#     Precision = rfCM$byClass["Precision"],
#     Recall = rfCM$byClass["Recall"]
# )
#-----------------------------------KM
# kmInput <- trainData
# kmInput$Label <- NULL
# kmModel <- kmeans(kmInput, centers = 2, nstart = 10)
# kmeansPred <- as.factor(ifelse(kmModel$cluster == 1, "positive", "negative"))
# kmCM <- confusionMatrix(kmeansPred, trainData$Label)
# kmResults <- data.frame(
#     F1 = kmCM$byClass["F1"],
#     Accuracy = kmCM$overall["Accuracy"],
#     Precision = kmCM$byClass["Precision"],
#     Recall = kmCM$byClass["Recall"]
# )
#-----------------------------------Results
# resultDF <- rbind(
#     cbind(Model = "NaiveBayes", nbResults),
#     cbind(Model = "LogisticRegression", logitResults),
#     cbind(Model = "SVM", svmResults),
#     cbind(Model = "DesisionTree", dtResults),
#     cbind(Model = "RandomForest", rfResults),
#     cbind(Model = "KMeans", kmResults)
# )
# resultDF
# взял со SOF
# y <- testData$Label
# predictions <- rbind(cbind("nb", nbCM), cbind("logit", logitCM), cbind("dt",dtCM, rfCM)))
# predictions
# # comparison_df <- data.frame(
#     # Model = c("Naive_Bayes", "Logistic_Regression", "Decision_Tree", "Random_Forest"),
#     Time_ms = c(nbCM$Time_ms, logitCM$Time_ms, dtCM$Time_ms, rfCM$Time_ms), # ваши переменные со временем
#     Accuracy = c(nbCM$Accuracy, logitCM$Accuracy, dtCM$Accuracy, rfCM$Accuracy), # точность
#     Precision = c(nbCM$Precision, logitCM$Precision, dtCM$Precision, rfCM$Precision),
#     Recall = c(nbCM$Recall, logitCM$Recall, dtCM$Recall, rfCM$Recall),
#     F1_Score = c(nbCM$F1_Score, logitCM$F1_Score, dtCM$F1_Score, rfCM$F1_Score)
# )
# comparison_df <- do.call(rbind, predictions)
# # ---------- СРАВНЕНИЕ МОДЕЛЕЙ ----------
# print(comparison_df)

# # ---------- РЕЙТИНГ МОДЕЛЕЙ ПО ТОЧНОСТИ ----------
# accuracy_ranking <- comparison_df[order(-comparison_df$Accuracy), ]
# print(accuracy_ranking)

# # ---------- РЕЙТИНГ МОДЕЛЕЙ ПО СКОРОСТИ ----------
# speed_ranking <- comparison_df[order(comparison_df$Time_ms), ]
# print(speed_ranking)

# # ---------- РЕЙТИНГ МОДЕЛЕЙ ПО F1-SCORE ----------
# f1_ranking <- comparison_df[order(-comparison_df$F1_Score), ]
# print(f1_ranking)
# predictionsDF <- data.frame(
#     Actual = testData$Label,
#     Naive_Bayes = as.character(predictions_list$Naive_Bayes),
#     Logistic_Regression = as.character(predictions_list$Logistic_Regression),
#     Decision_Tree = as.character(predictions_list$Decision_Tree),
#     Random_Forest = as.character(predictions_list$Random_Forest),
#     KMeans = as.character(predictions_list$KMeans),
#     SVM = as.character(predictions_list$SVM),
#     stringsAsFactors = FALSE
# )

# predictionsDF$All_Match <- apply(predictionsDF[, -1], 1, function(x) length(unique(x)) == 1)

# cat("---------- ПРЕДСКАЗАНИЯ МОДЕЛЕЙ КЛАССИФИКАЦИИ ----------\n\n")
# cat("Первые 15 предсказаний:\n")
# print(head(predictionsDF, 15))
# cat("\n")

# cat("---------- СТАТИСТИКА СОВПАДЕНИЙ МОДЕЛЕЙ ----------\n")
# cat("Всего тестовых примеров:", nrow(predictionsDF), "\n")
# cat(
#     "Примеров, где все модели согласны:", sum(predictionsDF$All_Match),
#     sprintf("(%.1f%%)", mean(predictionsDF$All_Match) * 100), "\n"
# )
# cat(
#     "Примеров с разногласиями моделей:", sum(!predictionsDF$All_Match),
#     sprintf("(%.1f%%)", mean(!predictionsDF$All_Match) * 100), "\n\n"
# )

# cat("---------- РАСПРЕДЕЛЕНИЕ ПРЕДСКАЗАНИЙ ПО КЛАССАМ ----------\n")
# for (model in c("Naive_Bayes", "Logistic_Regression", "Decision_Tree", "Random_Forest")) {
#     cat(sprintf("%-20s: ", model))
#     tab <- table(predictionsDF[[model]])
#     for (i in 1:length(tab)) {
#         cat(names(tab)[i], "=", tab[i], sprintf("(%.1f%%)", prop.table(tab)[i] * 100))
#         if (i < length(tab)) cat(", ")
#     }
#     cat("\n")
# }
# cat("\n")
# predictions <- as.list(c(nbCM, logitCM, dtCM, rfCM))
# predictionsDF <- do.call(cbind, predictions)
# rownames(predictionsDF) <- NULL

# predictionsDF

# library(ROCR)
# pred <- prediction(predictions, y)

# RP.perf <- performance(pred, "prec", "rec")
# plot(RP.perf)

# ROC.perf <- performance(pred, "tpr", "fpr")
# plot(ROC.perf)

# auc.tmp <- performance(pred, "auc")
# auc <- as.numeric(auc.tmp@y.values)
