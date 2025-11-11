library(neuralnet)
test_data <- as.data.frame(runif(600, min = -4, max = 4))
net_results <- compute(net_cos, test_data)
comparison <- cbind(test_data, cospi(test_data), as.data.frame(net_results$net.result))
colnames(comparison) <- c("Input", "Expected Output", "Neural Net Output")

MSE <- sum((net_results$net.result - cospi(test_data))^2) / nrow(test_data)
cat("Среднеквадратичная ошибка модели:", round(MSE, 6), "\n")

test_data$Cosine <- net_results$net.result
colnames(test_data) <- c("Angle in Radians", "Cosine")
plot(test_data,
    main = "Аппроксимация функции cos(πx) с помощью нейронной сети",
    xlab = "Аргумент x",
    ylab = "Значение cos(πx)",
    col = "blue", pch = 20
)
