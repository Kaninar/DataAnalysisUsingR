mat <- matrix(round(runif(n = 80, min = 0, max = 7), 0), nrow = 8)


# mat[c(1, 5, 6), ]
# for (r in 1:8) {
#     selected
# }
for (row in seq_len(nrow(mat))) {
    if (sum(c(mat[row, ]) == 7) == 2) print(mat[row, ])
}
