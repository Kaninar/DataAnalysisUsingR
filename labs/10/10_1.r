# 1. Построить график функции:𝑦 = 3√𝑥2 + 4.
f <- function(x) {
    3 * (x * x + 4)^(1 / 3)
}

curve(f,
    from = -10, to = 10, cex = 3, pch = 21, type = "l",
    col = "red", lwd = 5, ylab = expression(values^2),
    main = "Function"
)
