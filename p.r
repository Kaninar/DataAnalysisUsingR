f <- function(x, l, k, j, m) { # добавить параметры

    return(((exp(x) - exp(-x)) / 2)^j - cos(pi * x^m)^k)
}

is_op <- function(a, b) {
    return((a^b) < 0)
}
l = runif(1, 1, 4)
k <- runif(1, 1, 4)
j <- runif(1, 1, 4)
m <- runif(1, 1, 4)

v <- seq(0, 1, by = 0.01)
plot(v, f(v, l, k, j, m))
x0 <- 0.5

epsilon <- 0.001
max_iter <- 1000

min <- min(v)
max <- max(v)
iter <- 0
while ((max - min) / 2 > epsilon && iter < max_iter) {
    target <- (min + max) / 2

    if (f(target, l, k, j, m) == 0) {
        # points(target, f(target), col = "red", pch = "*")
        return(target)
    }

    if (f(min, l, k, j, m) * f(target, l, k, j, m) < 0) {
        max <- target
    } else {
        min <- target
    }

    iter <- iter + 1
}

root <- (min + max) / 2
points(root, f(root, l, k, j, m), col = "red", pch = "*")
