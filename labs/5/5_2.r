k <- scan(what = integer(), n = 1, encoding = "UTF-8")
Z <- 1
for (j in -4:k) {
    sum <- 0
    for (i in j:(k + 5)) {
        sum <- sum + (((i + 5)^0.2) / (i - 11) - k^(5 * i))
    }
    Z <- Z * (k^(j + 2)) / (j - 3)
}

Z
