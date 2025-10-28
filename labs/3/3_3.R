find_y <- function(b, m, n, x) {
    si <- abs(b * m)
    xq <- x^2

    if (si > xq) {
        return(sin(b * m + cos(n * x)))
    } else if (si < xq) {
        return(cos(b * m - sin(x)))
    } else {
        return(sqrt(exp(abs(cos(x))) + sqrt(abs(b * m * x))))
    }
}

x <- 3
find_y(-1.6, 0.9, -1.4, x)
find_y(4.5, -2, 2.2, x)
find_y(-4.5, 0.5, -1.4, x)
