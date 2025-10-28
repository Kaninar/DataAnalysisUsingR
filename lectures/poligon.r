# find_q <- function() {
#     m <- 8.1
#     w <- 4.2
#     x <- 10
#     y <- 4
#     n <- 13

#     a <- tan(n / m)^2
#     b <- x^2 + y
#     c <- (exp(3 * m) + log(w))^(1 / 4)
#     q <- (c - a) / b

#     return(q)
# }

# find_area <- function() {
#     a <- 1
#     b <- 2
#     al <- 3

#     area <- ((a - b) / 2) * tan(al) * (a - b) + a * b

#     return(area)
# }

# find_yab <- function(x, p) {
#     a <- exp(x^(1 / 2))
#     b <- sin(p^3) + 3 * x^2
#     y <- (4 * a^3) / (b^2)

#     return(y)
# }

# find_q()
# find_area()
# find_yab(as.double(readline()), as.double(readline()))

# cat


# data <- read.csv("./NO2_35.csv")
# data <- data$R3
# # hist(data, header = TRUE)
# shapiro.test(data)
# mean(data)
# sd(data)


# data <- read.csv("./NO2_35.csv", header = TRUE)
# data <- data$R6

# # hist(data, header = TRUE)


# library(DescTools)

# data <- read.csv("C:/Users/user/Downloads/Telegram Desktop/NO2_2.csv")
# R3 <- data[-c(101:200), ]
# R8 <- data[-c(1:100), ]
# R3_val <- R3$Value
# R8_val <- R8$Value
# hist(R3_val)
# hist(R8_val)
# shapiro.test(R3_val)
# shapiro.test(R8_val)
# var.test(Value ~ Sensor, data)
# t <- t.test(Value ~ Sensor, data)
# wilcox.test(Value ~ Sensor, data)
# data$v <- ifelse(data$Value > 14.500, "R8", "R3")
# tab <- table(data$Sensor, data$v)
# tab
# chisq.test(tab)

gaus <- function(A, b, eps) {
    n <- nrow(A)
    x <- rep(0, n)

    converge <- FALSE
    while (!converge) {
        x_new <- c(x)

        for (i in 1:n) {
            s1 <- 0
            s2 <- 0
            for (j in 1:i)
            {
                s1 <- s1 + A[i][j] * x_new[j]
            }
            for (j in (i + 1):n)
            {
                s2 <- s2 + A[i][j] * x[j]
            }

            x_new[i] <- (b[i] - s1 - s2) / A[i, i]
        }
        v <- sqrt(sum((x_new - x)^2))
        v
        if (v < 0.1) {
            # converge <- TRUE
        }
        x <- x_new
    }

    return(x)
}

A <- matrix(c(
    1.0, -0.3, -0.2, -0.1, -0.4,
    -0.2, 1.0, -0.1, -0.3, -0.4,
    -0.3, -0.2, 1.0, -0.3, -0.2,
    -0.1, -0.3, -0.4, 1.0, -0.2,
    -0.4, -0.2, -0.1, -0.2, 1.0
), nrow = 5, byrow = TRUE)

b <- c(100, 200, -50, 150, 0)

gaus(A, b, 0.1)
