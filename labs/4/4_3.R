A <- matrix(c(1, 2, 3, -1, 0, 0), nrow = 3, byrow = FALSE)
B <- matrix(c(1, 1, 2, 0), nrow = 2, byrow = TRUE)

A %*% B

B %*% t(A)
