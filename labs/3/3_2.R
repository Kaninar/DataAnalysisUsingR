find_Z <- function(a, b, y, x) {
    if (x == 4) {
        return(y * y + 0.3 * a)
    } else if (x %in% c(5, 2)) {
        return(a + exp(y * b))
    } else if (x %in% 6:8) {
        return(y * y + y - b)
    }
    return(NA)
}

for (num in 1:10) {
    print(find_Z(5, 1.2, 0.6, num))
}
